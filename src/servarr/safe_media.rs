//! In-process inventory and strict decoding for the Servarr guard.

use anyhow::{bail, Context, Result};
use rsmpeg::avcodec::{AVCodec, AVCodecContext};
use rsmpeg::avformat::AVFormatContextInput;
use rsmpeg::avutil::AVDictionary;
use rsmpeg::error::RsmpegError;
use rsmpeg::ffi;
use serde_json::{json, Map, Value};
use std::ffi::{CStr, CString};
use std::os::unix::ffi::OsStrExt;
use std::path::Path;
use std::process::{Command, Stdio};
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

// Inspection runs in a dedicated child process, so its process-wide callback
// observes decoder errors without collecting unrelated application errors.
static LOG_LOCK: Mutex<()> = Mutex::new(());
static ERROR_LOGS: AtomicUsize = AtomicUsize::new(0);
static DISCARDED_HDR_WARNINGS: AtomicUsize = AtomicUsize::new(0);

// These are the literal format strings emitted by the FFmpeg 8 MOV demuxer
// when it discards duplicate or unsupported container HDR metadata.
fn discarded_hdr_warning(format: &CStr) -> bool {
    matches!(
        format.to_bytes(),
        b"Ignoring duplicate Mastering Display Metadata\n"
            | b"Ignoring duplicate Mastering Display Color Volume\n"
            | b"Ignoring duplicate COLL\n"
            | b"Ignoring duplicate CLLI/COLL\n"
            | b"Unsupported Mastering Display Metadata box version %d\n"
            | b"Unsupported Content Light Level box version %d\n"
    )
}

// On x86_64 C va_list is an array that decays to a pointer in callbacks.
#[cfg(target_arch = "x86_64")]
type LogArgs = *mut ffi::__va_list_tag;
#[cfg(not(target_arch = "x86_64"))]
type LogArgs = ffi::va_list;

unsafe extern "C" fn guard_log(
    context: *mut libc::c_void,
    level: libc::c_int,
    format: *const libc::c_char,
    args: LogArgs,
) {
    let severity = if level >= 0 { level & 0xff } else { level };
    if severity <= ffi::AV_LOG_ERROR as i32 {
        ERROR_LOGS.fetch_add(1, Ordering::Relaxed);
    } else if severity == ffi::AV_LOG_WARNING as i32
        && !format.is_null()
        && discarded_hdr_warning(CStr::from_ptr(format))
    {
        DISCARDED_HDR_WARNINGS.fetch_add(1, Ordering::Relaxed);
    }
    ffi::av_log_default_callback(context, level, format, args);
}

struct RestoreLogging(i32);
impl Drop for RestoreLogging {
    fn drop(&mut self) {
        unsafe {
            ffi::av_log_set_callback(Some(ffi::av_log_default_callback));
            ffi::av_log_set_level(self.0);
        }
    }
}

fn checked<T>(f: impl FnOnce() -> Result<T>) -> Result<T> {
    let _lock = LOG_LOCK
        .lock()
        .map_err(|_| anyhow::anyhow!("FFmpeg log lock poisoned"))?;
    ERROR_LOGS.store(0, Ordering::Relaxed);
    DISCARDED_HDR_WARNINGS.store(0, Ordering::Relaxed);
    let previous = unsafe { ffi::av_log_get_level() };
    let _restore = RestoreLogging(previous);
    unsafe {
        ffi::av_log_set_callback(Some(guard_log));
        ffi::av_log_set_level(previous.max(ffi::AV_LOG_WARNING as i32));
    }
    let result = f();
    if ERROR_LOGS.load(Ordering::Relaxed) != 0 {
        bail!("FFmpeg reported an error during strict media inspection");
    }
    if DISCARDED_HDR_WARNINGS.load(Ordering::Relaxed) != 0 {
        bail!("FFmpeg discarded duplicate or unsupported container HDR metadata");
    }
    result
}

fn open(path: &Path) -> Result<AVFormatContextInput> {
    let path = CString::new(path.as_os_str().as_bytes()).context("media path contains NUL")?;
    let mut options = Some(AVDictionary::new(
        cstr::cstr!("protocol_whitelist"),
        cstr::cstr!("file"),
        0,
    ));
    let input = AVFormatContextInput::builder()
        .url(&path)
        .options(&mut options)
        .open()?;
    if options.is_some() {
        bail!("FFmpeg did not accept the local-file protocol restriction");
    }
    Ok(input)
}

unsafe fn tags(dict: *const ffi::AVDictionary) -> Result<Option<Value>> {
    let mut entries = Map::new();
    let mut previous = std::ptr::null();
    loop {
        let entry = ffi::av_dict_get(
            dict,
            cstr::cstr!("").as_ptr(),
            previous,
            ffi::AV_DICT_IGNORE_SUFFIX as i32,
        );
        if entry.is_null() {
            break;
        }
        let key = CStr::from_ptr((*entry).key)
            .to_str()
            .context("non-UTF-8 media tag key")?
            .to_owned();
        let value = CStr::from_ptr((*entry).value)
            .to_str()
            .context("non-UTF-8 media tag value")?
            .to_owned();
        if entries.insert(key, Value::String(value)).is_some() {
            bail!("duplicate media tag");
        }
        previous = entry;
    }
    Ok((!entries.is_empty()).then_some(Value::Object(entries)))
}

fn time(value: i64, base: ffi::AVRational) -> Result<Option<String>> {
    if value == i64::MIN {
        return Ok(None);
    }
    if base.num <= 0 || base.den <= 0 {
        bail!("invalid media time base");
    }
    let seconds = value as f64 * f64::from(base.num) / f64::from(base.den);
    if !seconds.is_finite() {
        bail!("invalid media time");
    }
    Ok(Some(format!("{seconds:.6}")))
}

fn insert_time(
    object: &mut Map<String, Value>,
    key: &str,
    value: i64,
    base: ffi::AVRational,
) -> Result<()> {
    if let Some(value) = time(value, base)? {
        object.insert(key.to_owned(), value.into());
    }
    Ok(())
}

fn rational(value: ffi::AVRational) -> Result<Value> {
    if value.den <= 0 || value.num < 0 {
        bail!("invalid mastering display rational");
    }
    Ok(json!([value.num, value.den]))
}

fn mov_hdr_warning_version_supported(version: u32) -> bool {
    // libavformat 62.3.100 (FFmpeg 8.0) and 62.12.102 (FFmpeg 8.1.2).
    matches!(version, 0x3e0364 | 0x3e0c66)
}

pub(super) fn side_data(cp: &ffi::AVCodecParameters) -> Result<Option<Value>> {
    let count =
        usize::try_from(cp.nb_coded_side_data).context("negative stream side-data count")?;
    if count == 0 {
        return Ok(None);
    }
    if count > 3 || cp.coded_side_data.is_null() || cp.codec_type != ffi::AVMEDIA_TYPE_VIDEO {
        bail!("unsupported or invalid stream side data");
    }
    let mut seen = std::collections::BTreeSet::new();
    let mut result = Vec::with_capacity(count);
    for index in 0..count {
        // FFmpeg owns this array for the lifetime of the codec parameters.
        let entry = unsafe { &*cp.coded_side_data.add(index) };
        if entry.data.is_null() || !seen.insert(entry.type_) {
            bail!("missing or duplicate stream side data");
        }
        let value = match entry.type_ {
            ffi::AV_PKT_DATA_DISPLAYMATRIX => {
                if entry.size != 9 * std::mem::size_of::<i32>() {
                    bail!("invalid display matrix size");
                }
                let mut matrix = Vec::with_capacity(9);
                for offset in 0..9 {
                    // FFmpeg provides native-endian int32 elements; do not assume alignment.
                    let value =
                        unsafe { entry.data.add(offset * 4).cast::<i32>().read_unaligned() };
                    matrix.push(value);
                }
                json!({"type": "display_matrix", "matrix": matrix})
            }
            ffi::AV_PKT_DATA_MASTERING_DISPLAY_METADATA => {
                if entry.size != std::mem::size_of::<ffi::AVMasteringDisplayMetadata>() {
                    bail!("unsupported mastering display metadata size");
                }
                let p = entry.data.cast::<ffi::AVMasteringDisplayMetadata>();
                let primaries = unsafe { std::ptr::addr_of!((*p).has_primaries).read_unaligned() };
                let luminance = unsafe { std::ptr::addr_of!((*p).has_luminance).read_unaligned() };
                if !matches!(primaries, 0 | 1)
                    || !matches!(luminance, 0 | 1)
                    || (primaries == 0 && luminance == 0)
                {
                    bail!("ambiguous mastering display metadata flags");
                }
                let mut object = Map::new();
                object.insert("type".into(), "mastering_display".into());
                if primaries == 1 {
                    let mut values = Vec::with_capacity(3);
                    for row in 0..3 {
                        let mut pair = Vec::with_capacity(2);
                        for column in 0..2 {
                            let value = unsafe {
                                std::ptr::addr_of!((*p).display_primaries[row][column])
                                    .read_unaligned()
                            };
                            pair.push(rational(value)?);
                        }
                        values.push(Value::Array(pair));
                    }
                    object.insert("primaries".into(), Value::Array(values));
                    let x = unsafe { std::ptr::addr_of!((*p).white_point[0]).read_unaligned() };
                    let y = unsafe { std::ptr::addr_of!((*p).white_point[1]).read_unaligned() };
                    object.insert(
                        "white_point".into(),
                        Value::Array(vec![rational(x)?, rational(y)?]),
                    );
                }
                if luminance == 1 {
                    let min = unsafe { std::ptr::addr_of!((*p).min_luminance).read_unaligned() };
                    let max = unsafe { std::ptr::addr_of!((*p).max_luminance).read_unaligned() };
                    object.insert("min_luminance".into(), rational(min)?);
                    object.insert("max_luminance".into(), rational(max)?);
                }
                Value::Object(object)
            }
            ffi::AV_PKT_DATA_CONTENT_LIGHT_LEVEL => {
                if entry.size != std::mem::size_of::<ffi::AVContentLightMetadata>() {
                    bail!("unsupported content light metadata size");
                }
                let p = entry.data.cast::<ffi::AVContentLightMetadata>();
                let max = unsafe { std::ptr::addr_of!((*p).MaxCLL).read_unaligned() };
                let average = unsafe { std::ptr::addr_of!((*p).MaxFALL).read_unaligned() };
                json!({"type": "content_light", "max_content": max, "max_average": average})
            }
            other => bail!("unsupported stream side data type {other}"),
        };
        result.push(value);
    }
    Ok(Some(Value::Array(result)))
}

fn probe_in_process(path: &Path) -> Result<Value> {
    checked(|| {
        let input = open(path)?;
        let raw = unsafe { &*input.as_ptr() };
        let input_format = input.iformat();
        let format_name = input_format
            .name()
            .to_str()
            .context("invalid container name")?;
        if format_name.split(',').any(|name| name == "mov")
            && !mov_hdr_warning_version_supported(unsafe { ffi::avformat_version() })
        {
            bail!("unsupported libavformat version for MOV HDR warning detection");
        }
        let mut format = Map::new();
        format.insert("format_name".into(), format_name.into());
        format.insert("nb_streams".into(), raw.nb_streams.into());
        let microseconds = ffi::AVRational {
            num: 1,
            den: ffi::AV_TIME_BASE as i32,
        };
        insert_time(&mut format, "start_time", raw.start_time, microseconds)?;
        insert_time(&mut format, "duration", raw.duration, microseconds)?;
        if let Some(tags) = unsafe { tags(raw.metadata)? } {
            format.insert("tags".into(), tags);
        }
        let mut streams = Vec::new();
        for stream in input.streams() {
            let raw = unsafe { &*stream.as_ptr() };
            let cp = stream.codecpar();
            let cp = unsafe { &*cp.as_ptr() };
            let coded_side_data = side_data(cp)?;
            if cp.codec_id == ffi::AV_CODEC_ID_NONE
                || unsafe { ffi::avcodec_descriptor_get(cp.codec_id) }.is_null()
            {
                bail!("unknown media stream codec");
            }
            let kind_ptr = unsafe { ffi::av_get_media_type_string(cp.codec_type) };
            if kind_ptr.is_null() {
                bail!("unknown media stream type");
            }
            let kind = unsafe { CStr::from_ptr(kind_ptr) }.to_str()?;
            let codec = unsafe { CStr::from_ptr(ffi::avcodec_get_name(cp.codec_id)) }.to_str()?;
            let mut item = Map::new();
            item.insert("codec_type".into(), kind.into());
            item.insert("codec_name".into(), codec.into());
            let mut disposition = Map::new();
            for (key, flag) in [
                ("default", ffi::AV_DISPOSITION_DEFAULT),
                ("forced", ffi::AV_DISPOSITION_FORCED),
                ("attached_pic", ffi::AV_DISPOSITION_ATTACHED_PIC),
            ] {
                disposition.insert(
                    key.into(),
                    i64::from((raw.disposition & flag as i32) != 0).into(),
                );
            }
            disposition.insert("all_flags".into(), raw.disposition.into());
            item.insert("disposition".into(), Value::Object(disposition));
            if let Some(data) = coded_side_data {
                item.insert("side_data_list".into(), data);
            }
            if cp.codec_type == ffi::AVMEDIA_TYPE_AUDIO {
                item.insert("channels".into(), cp.ch_layout.nb_channels.into());
                if cp.ch_layout.order != ffi::AV_CHANNEL_ORDER_UNSPEC {
                    let mut buf = [0 as libc::c_char; 256];
                    let n = unsafe {
                        ffi::av_channel_layout_describe(&cp.ch_layout, buf.as_mut_ptr(), buf.len())
                    };
                    if n < 0 || n as usize >= buf.len() {
                        bail!("invalid audio channel layout");
                    }
                    item.insert(
                        "channel_layout".into(),
                        unsafe { CStr::from_ptr(buf.as_ptr()) }.to_str()?.into(),
                    );
                }
            }
            if cp.codec_type == ffi::AVMEDIA_TYPE_VIDEO {
                let sar = unsafe {
                    ffi::av_guess_sample_aspect_ratio(
                        input.as_ptr().cast_mut(),
                        stream.as_ptr().cast_mut(),
                        std::ptr::null_mut(),
                    )
                };
                if sar.num > 0 && sar.den > 0 {
                    item.insert(
                        "sample_aspect_ratio".into(),
                        format!("{}:{}", sar.num, sar.den).into(),
                    );
                }
                for (key, value, unspecified) in [
                    (
                        "color_range",
                        cp.color_range as i32,
                        ffi::AVCOL_RANGE_UNSPECIFIED as i32,
                    ),
                    (
                        "color_space",
                        cp.color_space as i32,
                        ffi::AVCOL_SPC_UNSPECIFIED as i32,
                    ),
                    (
                        "color_transfer",
                        cp.color_trc as i32,
                        ffi::AVCOL_TRC_UNSPECIFIED as i32,
                    ),
                    (
                        "color_primaries",
                        cp.color_primaries as i32,
                        ffi::AVCOL_PRI_UNSPECIFIED as i32,
                    ),
                    (
                        "chroma_location",
                        cp.chroma_location as i32,
                        ffi::AVCHROMA_LOC_UNSPECIFIED as i32,
                    ),
                    (
                        "field_order",
                        cp.field_order as i32,
                        ffi::AV_FIELD_UNKNOWN as i32,
                    ),
                ] {
                    if value != unspecified {
                        item.insert(key.into(), value.to_string().into());
                    }
                }
            }
            insert_time(&mut item, "start_time", raw.start_time, raw.time_base)?;
            insert_time(&mut item, "duration", raw.duration, raw.time_base)?;
            if let Some(tags) = unsafe { tags(raw.metadata)? } {
                item.insert("tags".into(), tags);
            }
            streams.push(Value::Object(item));
        }
        let mut chapters = Vec::new();
        if raw.nb_chapters != 0 && raw.chapters.is_null() {
            bail!("missing chapter array");
        }
        for index in 0..raw.nb_chapters as usize {
            let chapter = unsafe { *raw.chapters.add(index) };
            if chapter.is_null() {
                bail!("missing chapter");
            }
            let chapter = unsafe { &*chapter };
            let mut item = Map::new();
            insert_time(&mut item, "start_time", chapter.start, chapter.time_base)?;
            insert_time(&mut item, "end_time", chapter.end, chapter.time_base)?;
            if let Some(tags) = unsafe { tags(chapter.metadata)? } {
                item.insert("tags".into(), tags);
            }
            chapters.push(Value::Object(item));
        }
        Ok(json!({"format": format, "streams": streams, "chapters": chapters}))
    })
}

struct Decoder {
    context: AVCodecContext,
    frames: usize,
}

fn drain(decoder: &mut Decoder) -> Result<(bool, bool)> {
    let mut progressed = false;
    loop {
        match decoder.context.receive_frame() {
            Ok(frame) => {
                if frame.flags & ffi::AV_FRAME_FLAG_CORRUPT as i32 != 0
                    || frame.decode_error_flags != 0
                {
                    bail!("decoder produced a corrupt frame");
                }
                decoder.frames += 1;
                progressed = true;
            }
            Err(RsmpegError::DecoderDrainError) => return Ok((progressed, false)),
            Err(RsmpegError::DecoderFlushedError) => return Ok((progressed, true)),
            Err(e) if crate::ffmpeg_utils::is_eagain_error(&e) => return Ok((progressed, false)),
            Err(e) => return Err(e).context("receiving decoded frame"),
        }
    }
}

fn decode_in_process(path: &Path) -> Result<()> {
    checked(|| {
        let mut input = open(path)?;
        let mut decoders: Vec<Option<Decoder>> = Vec::new();
        for stream in input.streams() {
            let cp = stream.codecpar();
            if cp.codec_type != ffi::AVMEDIA_TYPE_VIDEO && cp.codec_type != ffi::AVMEDIA_TYPE_AUDIO
            {
                decoders.push(None);
                continue;
            }
            let codec = AVCodec::find_decoder(cp.codec_id).context("decoder unavailable")?;
            let mut context = AVCodecContext::new(&codec);
            context.apply_codecpar(&cp)?;
            context.set_time_base(stream.time_base);
            crate::transcoder::helpers::ensure_decoder_pkt_time_base(
                &mut context,
                stream.time_base,
            );
            unsafe {
                (*context.as_mut_ptr()).thread_count = 1;
                (*context.as_mut_ptr()).err_recognition |= ffi::AV_EF_EXPLODE as i32;
            }
            context.open(None)?;
            decoders.push(Some(Decoder { context, frames: 0 }));
        }
        if decoders.iter().all(Option::is_none) {
            bail!("no audio or video streams to decode");
        }
        while let Some(packet) = input.read_packet()? {
            let index =
                usize::try_from(packet.stream_index).context("negative packet stream index")?;
            let decoder = decoders
                .get_mut(index)
                .context("packet references unknown stream")?;
            let Some(decoder) = decoder else {
                continue;
            };
            if packet.flags & ffi::AV_PKT_FLAG_CORRUPT as i32 != 0 {
                bail!("corrupt packet");
            }
            loop {
                match decoder.context.send_packet(Some(&packet)) {
                    Ok(()) => break,
                    Err(e) if crate::ffmpeg_utils::is_eagain_error(&e) => {
                        let (progress, eof) = drain(decoder)?;
                        if !progress || eof {
                            bail!("decoder made no progress accepting packet");
                        }
                    }
                    Err(e) => return Err(e).context("sending packet to decoder"),
                }
            }
            if drain(decoder)?.1 {
                bail!("decoder ended before all packets were read");
            }
        }
        for decoder in decoders.iter_mut().flatten() {
            loop {
                match decoder.context.send_packet(None) {
                    Ok(()) => break,
                    Err(e) if crate::ffmpeg_utils::is_eagain_error(&e) => {
                        let (progress, eof) = drain(decoder)?;
                        if !progress || eof {
                            bail!("decoder made no progress flushing");
                        }
                    }
                    Err(e) => return Err(e).context("flushing decoder"),
                }
            }
            if !drain(decoder)?.1 {
                bail!("decoder did not reach end of stream after flushing");
            }
            if decoder.frames == 0 {
                bail!("audio or video stream produced no frames");
            }
        }
        Ok(())
    })
    .context("strict full video/audio decode failed")
}

const INTERNAL_MODE: &str = "--dpn-internal-media-inspect";
#[cfg(test)]
const TEST_HELPER: &str = "servarr::safe_replacement::media::tests::inspection_child";
#[cfg(test)]
const TEST_MARKER: &str = "DPN_INSPECTION_RESULT=";

fn inspect_in_process(operation: &str, path: &Path) -> Result<Value> {
    match operation {
        "probe" => probe_in_process(path),
        "decode" => {
            decode_in_process(path)?;
            Ok(Value::Null)
        }
        _ => bail!("invalid internal media inspection operation"),
    }
}

fn encoded_result(operation: &str, path: &Path) -> Result<String> {
    let result: std::result::Result<Value, String> =
        inspect_in_process(operation, path).map_err(|e| format!("{e:#}"));
    Ok(serde_json::to_string(&result)?)
}

pub(crate) fn run_internal(args: impl Iterator<Item = std::ffi::OsString>) -> Result<bool> {
    let mut args = args;
    if args.next().as_deref() != Some(std::ffi::OsStr::new(INTERNAL_MODE)) {
        return Ok(false);
    }
    let operation = args.next().context("missing inspection operation")?;
    let path = args.next().context("missing inspection path")?;
    if args.next().is_some() {
        bail!("unexpected internal inspection argument");
    }
    let operation = operation.to_str().context("invalid inspection operation")?;
    println!("{}", encoded_result(operation, Path::new(&path))?);
    Ok(true)
}

fn child_command(operation: &str, path: &Path) -> Result<Command> {
    let mut command = Command::new(std::env::current_exe().context("locating DPN executable")?);
    #[cfg(not(test))]
    command.arg(INTERNAL_MODE).arg(operation).arg(path);
    #[cfg(test)]
    command
        .args(["--exact", TEST_HELPER, "--nocapture"])
        .env("DPN_TEST_INSPECT_OPERATION", operation)
        .env("DPN_TEST_INSPECT_PATH", path);
    Ok(command)
}

fn inspect(operation: &str, path: &Path) -> Result<Value> {
    let output = child_command(operation, path)?
        .stderr(Stdio::inherit())
        .output()
        .context("starting isolated media inspection")?;
    if !output.status.success() {
        bail!("isolated media inspection failed: {}", output.status);
    }
    let stdout = std::str::from_utf8(&output.stdout).context("invalid inspection response")?;
    #[cfg(test)]
    let stdout = stdout
        .split_once(TEST_MARKER)
        .context("missing inspection response")?
        .1
        .lines()
        .next()
        .context("empty inspection response")?;
    let result: std::result::Result<Value, String> =
        serde_json::from_str(stdout).context("invalid inspection response")?;
    result.map_err(anyhow::Error::msg)
}

pub(super) fn probe(path: &Path) -> Result<Value> {
    inspect("probe", path)
}

pub(super) fn decode_video_and_audio(path: &Path) -> Result<()> {
    if inspect("decode", path)? != Value::Null {
        bail!("invalid decode response");
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use rsmpeg::avcodec::AVCodecParameters;

    fn parameters() -> AVCodecParameters {
        let mut cp = AVCodecParameters::new();
        unsafe {
            (*cp.as_mut_ptr()).codec_type = ffi::AVMEDIA_TYPE_VIDEO;
        }
        cp
    }

    fn add(cp: &mut AVCodecParameters, kind: ffi::AVPacketSideDataType, size: usize) -> *mut u8 {
        let cp = unsafe { &mut *cp.as_mut_ptr() };
        let entry = unsafe {
            ffi::av_packet_side_data_new(
                &mut cp.coded_side_data,
                &mut cp.nb_coded_side_data,
                kind,
                size,
                0,
            )
        };
        assert!(!entry.is_null());
        let data = unsafe { (*entry).data };
        unsafe {
            data.write_bytes(0, size);
        }
        data
    }

    #[test]
    fn mov_warning_detection_requires_an_audited_libavformat_version() {
        assert!(mov_hdr_warning_version_supported(0x3e0364));
        assert!(mov_hdr_warning_version_supported(0x3e0c66));
        assert!(!mov_hdr_warning_version_supported(0x3e0c67));
        assert!(!mov_hdr_warning_version_supported(0x3f0064));
    }

    #[test]
    fn invalid_unknown_and_duplicate_side_data_fail_closed() {
        let mut cp = parameters();
        add(&mut cp, ffi::AV_PKT_DATA_STEREO3D, 16);
        assert!(
            format!("{:#}", side_data(unsafe { &*cp.as_ptr() }).unwrap_err())
                .contains("unsupported stream side data type")
        );

        let mut cp = parameters();
        add(&mut cp, ffi::AV_PKT_DATA_DISPLAYMATRIX, 35);
        assert!(
            format!("{:#}", side_data(unsafe { &*cp.as_ptr() }).unwrap_err())
                .contains("display matrix size")
        );

        let mut cp = parameters();
        add(
            &mut cp,
            ffi::AV_PKT_DATA_CONTENT_LIGHT_LEVEL,
            std::mem::size_of::<ffi::AVContentLightMetadata>() + 1,
        );
        assert!(
            format!("{:#}", side_data(unsafe { &*cp.as_ptr() }).unwrap_err())
                .contains("content light metadata size")
        );

        let mut cp = parameters();
        add(
            &mut cp,
            ffi::AV_PKT_DATA_MASTERING_DISPLAY_METADATA,
            std::mem::size_of::<ffi::AVMasteringDisplayMetadata>() - 1,
        );
        assert!(
            format!("{:#}", side_data(unsafe { &*cp.as_ptr() }).unwrap_err())
                .contains("mastering display metadata size")
        );

        let mut cp = parameters();
        add(&mut cp, ffi::AV_PKT_DATA_DISPLAYMATRIX, 36);
        unsafe {
            (*cp.as_mut_ptr()).codec_type = ffi::AVMEDIA_TYPE_AUDIO;
        }
        assert!(side_data(unsafe { &*cp.as_ptr() }).is_err());

        let mut cp = parameters();
        add(&mut cp, ffi::AV_PKT_DATA_DISPLAYMATRIX, 36);
        add(
            &mut cp,
            ffi::AV_PKT_DATA_CONTENT_LIGHT_LEVEL,
            std::mem::size_of::<ffi::AVContentLightMetadata>(),
        );
        unsafe {
            (*(*cp.as_mut_ptr()).coded_side_data.add(1)).type_ = ffi::AV_PKT_DATA_DISPLAYMATRIX;
        }
        assert!(
            format!("{:#}", side_data(unsafe { &*cp.as_ptr() }).unwrap_err()).contains("duplicate")
        );

        let mut cp = parameters();
        let p = add(
            &mut cp,
            ffi::AV_PKT_DATA_MASTERING_DISPLAY_METADATA,
            std::mem::size_of::<ffi::AVMasteringDisplayMetadata>(),
        )
        .cast::<ffi::AVMasteringDisplayMetadata>();
        unsafe {
            std::ptr::addr_of_mut!((*p).has_primaries).write_unaligned(2);
        }
        assert!(
            format!("{:#}", side_data(unsafe { &*cp.as_ptr() }).unwrap_err()).contains("flags")
        );
        unsafe {
            std::ptr::addr_of_mut!((*p).has_primaries).write_unaligned(1);
        }
        assert!(
            format!("{:#}", side_data(unsafe { &*cp.as_ptr() }).unwrap_err()).contains("rational")
        );
    }

    #[test]
    fn every_supported_side_data_field_affects_the_inventory() {
        let mut cp = parameters();
        let matrix = add(&mut cp, ffi::AV_PKT_DATA_DISPLAYMATRIX, 36);
        let original = side_data(unsafe { &*cp.as_ptr() }).unwrap();
        for index in 0..9 {
            let p = unsafe { matrix.add(index * 4).cast::<i32>() };
            unsafe {
                p.write_unaligned(1);
            }
            assert_ne!(
                side_data(unsafe { &*cp.as_ptr() }).unwrap(),
                original,
                "matrix element {index}"
            );
            unsafe {
                p.write_unaligned(0);
            }
        }

        let mut cp = parameters();
        let p = add(
            &mut cp,
            ffi::AV_PKT_DATA_MASTERING_DISPLAY_METADATA,
            std::mem::size_of::<ffi::AVMasteringDisplayMetadata>(),
        )
        .cast::<ffi::AVMasteringDisplayMetadata>();
        let q = ffi::AVRational { num: 1, den: 2 };
        unsafe {
            p.write_unaligned(ffi::AVMasteringDisplayMetadata {
                display_primaries: [[q; 2]; 3],
                white_point: [q; 2],
                min_luminance: q,
                max_luminance: q,
                has_primaries: 1,
                has_luminance: 1,
            });
        }
        let original = side_data(unsafe { &*cp.as_ptr() }).unwrap();
        let mut rationals = Vec::new();
        for row in 0..3 {
            for col in 0..2 {
                rationals.push(unsafe { std::ptr::addr_of_mut!((*p).display_primaries[row][col]) });
            }
        }
        for index in 0..2 {
            rationals.push(unsafe { std::ptr::addr_of_mut!((*p).white_point[index]) });
        }
        rationals.push(unsafe { std::ptr::addr_of_mut!((*p).min_luminance) });
        rationals.push(unsafe { std::ptr::addr_of_mut!((*p).max_luminance) });
        for (index, r) in rationals.into_iter().enumerate() {
            unsafe {
                r.write_unaligned(ffi::AVRational { num: 2, den: 2 });
            }
            assert_ne!(
                side_data(unsafe { &*cp.as_ptr() }).unwrap(),
                original,
                "mastering rational {index}"
            );
            unsafe {
                r.write_unaligned(ffi::AVRational { num: 2, den: 4 });
            }
            assert_ne!(
                side_data(unsafe { &*cp.as_ptr() }).unwrap(),
                original,
                "equivalent but differently encoded rational {index}"
            );
            unsafe {
                r.write_unaligned(q);
            }
        }
        unsafe {
            std::ptr::addr_of_mut!((*p).has_primaries).write_unaligned(0);
        }
        assert_ne!(side_data(unsafe { &*cp.as_ptr() }).unwrap(), original);
        unsafe {
            std::ptr::addr_of_mut!((*p).has_primaries).write_unaligned(1);
        }
        unsafe {
            std::ptr::addr_of_mut!((*p).has_luminance).write_unaligned(0);
        }
        assert_ne!(side_data(unsafe { &*cp.as_ptr() }).unwrap(), original);

        let mut cp = parameters();
        let p = add(
            &mut cp,
            ffi::AV_PKT_DATA_CONTENT_LIGHT_LEVEL,
            std::mem::size_of::<ffi::AVContentLightMetadata>(),
        )
        .cast::<ffi::AVContentLightMetadata>();
        unsafe {
            p.write_unaligned(ffi::AVContentLightMetadata {
                MaxCLL: 1000,
                MaxFALL: 400,
            });
        }
        let original = side_data(unsafe { &*cp.as_ptr() }).unwrap();
        unsafe {
            std::ptr::addr_of_mut!((*p).MaxCLL).write_unaligned(1001);
        }
        assert_ne!(side_data(unsafe { &*cp.as_ptr() }).unwrap(), original);
        unsafe {
            std::ptr::addr_of_mut!((*p).MaxCLL).write_unaligned(1000);
        }
        unsafe {
            std::ptr::addr_of_mut!((*p).MaxFALL).write_unaligned(401);
        }
        assert_ne!(side_data(unsafe { &*cp.as_ptr() }).unwrap(), original);
    }

    #[test]
    fn inspection_child() {
        let Some(operation) = std::env::var_os("DPN_TEST_INSPECT_OPERATION") else {
            return;
        };
        let path = std::env::var_os("DPN_TEST_INSPECT_PATH").unwrap();
        let operation = operation.to_str().unwrap();
        if operation == "test-crash" {
            std::process::exit(42);
        }
        if operation == "test-invalid" {
            println!("{TEST_MARKER}not-json");
            return;
        }
        let response = if operation == "test-warnings" {
            unsafe { ffi::av_log_set_level(ffi::AV_LOG_QUIET) };
            let warnings = [
                cstr::cstr!("Ignoring duplicate Mastering Display Metadata\n"),
                cstr::cstr!("Ignoring duplicate Mastering Display Color Volume\n"),
                cstr::cstr!("Ignoring duplicate COLL\n"),
                cstr::cstr!("Ignoring duplicate CLLI/COLL\n"),
                cstr::cstr!("Unsupported Mastering Display Metadata box version %d\n"),
                cstr::cstr!("Unsupported Content Light Level box version %d\n"),
            ];
            for warning in warnings {
                let result = checked(|| {
                    unsafe {
                        ffi::av_log(
                            std::ptr::null_mut(),
                            ffi::AV_LOG_WARNING as i32,
                            warning.as_ptr(),
                            1,
                        );
                    }
                    Ok(())
                });
                assert!(format!("{:#}", result.unwrap_err())
                    .contains("discarded duplicate or unsupported container HDR metadata"));
                assert_eq!(unsafe { ffi::av_log_get_level() }, ffi::AV_LOG_QUIET);
            }
            let benign = checked(|| {
                unsafe {
                    ffi::av_log(
                        std::ptr::null_mut(),
                        ffi::AV_LOG_WARNING as i32,
                        cstr::cstr!("synthetic ordinary warning\n").as_ptr(),
                    );
                }
                Ok(Value::Null)
            });
            serde_json::to_string(&benign.map_err(|e| format!("{e:#}"))).unwrap()
        } else if operation == "test-error" {
            let previous = unsafe { ffi::av_log_get_level() };
            let result = checked(|| {
                unsafe {
                    ffi::av_log(
                        std::ptr::null_mut(),
                        ffi::AV_LOG_ERROR as i32 | (1 << 8),
                        cstr::cstr!("synthetic guard error\n").as_ptr(),
                    );
                }
                Ok(())
            });
            assert_eq!(unsafe { ffi::av_log_get_level() }, previous);
            serde_json::to_string(&result.map(|_| Value::Null).map_err(|e| format!("{e:#}")))
                .unwrap()
        } else if operation == "test-wait" {
            let dir = Path::new(&path);
            let result = checked(|| {
                std::fs::write(dir.join("ready"), b"ready")?;
                let start = std::time::Instant::now();
                while !dir.join("release").exists() {
                    if start.elapsed() > std::time::Duration::from_secs(15) {
                        bail!("timed out waiting for test release");
                    }
                    std::thread::sleep(std::time::Duration::from_millis(5));
                }
                Ok(Value::Null)
            });
            serde_json::to_string(&result.map_err(|e| format!("{e:#}"))).unwrap()
        } else {
            encoded_result(operation, Path::new(&path)).unwrap()
        };
        println!("{TEST_MARKER}{response}");
    }

    #[test]
    fn isolated_error_callback_ignores_other_process_and_detects_own_errors() {
        let dir = tempfile::tempdir().unwrap();
        let mut child = child_command("test-wait", dir.path())
            .unwrap()
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let start = std::time::Instant::now();
        while !dir.path().join("ready").exists() {
            if start.elapsed() > std::time::Duration::from_secs(15) {
                let _ = child.kill();
                let _ = child.wait();
                panic!("inspection child did not become ready");
            }
            std::thread::sleep(std::time::Duration::from_millis(5));
        }
        unsafe {
            ffi::av_log(
                std::ptr::null_mut(),
                ffi::AV_LOG_ERROR as i32,
                cstr::cstr!("synthetic unrelated error\n").as_ptr(),
            );
        }
        std::fs::write(dir.path().join("release"), b"release").unwrap();
        let output = child.wait_with_output().unwrap();
        assert!(output.status.success());
        let stdout = std::str::from_utf8(&output.stdout).unwrap();
        assert!(
            stdout.contains(&format!("{TEST_MARKER}{{\"Ok\":null}}")),
            "{stdout}"
        );
        assert_eq!(inspect("test-warnings", dir.path()).unwrap(), Value::Null);
        let error = inspect("test-error", dir.path()).unwrap_err();
        assert!(format!("{error:#}").contains("reported an error"));
        let error = inspect("test-crash", dir.path()).unwrap_err();
        assert!(format!("{error:#}").contains("isolated media inspection failed"));
        let error = inspect("test-invalid", dir.path()).unwrap_err();
        assert!(format!("{error:#}").contains("invalid inspection response"));
    }
}
