//! In-process inventory and strict decoding for the Servarr guard.

use anyhow::{bail, Context, Result};
use rsmpeg::avcodec::{AVCodec, AVCodecContext};
use rsmpeg::avformat::AVFormatContextInput;
use rsmpeg::avutil::AVDictionary;
use rsmpeg::error::RsmpegError;
use rsmpeg::ffi;
use serde_json::{json, Map, Value};
use sha2::{Digest, Sha256};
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
    open_with_packet_timing(path, false)
}

fn open_with_packet_timing(path: &Path, raw_timing: bool) -> Result<AVFormatContextInput> {
    let path = CString::new(path.as_os_str().as_bytes()).context("media path contains NUL")?;
    let mut options = AVDictionary::new(cstr::cstr!("protocol_whitelist"), cstr::cstr!("file"), 0);
    if raw_timing {
        options = options.set(cstr::cstr!("fflags"), cstr::cstr!("+nofillin+noparse"), 0);
    }
    let mut options = Some(options);
    let input = AVFormatContextInput::builder()
        .url(&path)
        .options(&mut options)
        .open()?;
    if options.is_some() {
        bail!("FFmpeg did not accept the local-file protocol restriction or packet timing flags");
    }
    if raw_timing {
        let flags = unsafe { (*input.as_ptr()).flags };
        let required = (ffi::AVFMT_FLAG_NOFILLIN | ffi::AVFMT_FLAG_NOPARSE) as i32;
        if flags & required != required || flags & ffi::AVFMT_FLAG_GENPTS as i32 != 0 {
            bail!("FFmpeg did not preserve raw packet timing flags");
        }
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
            if cp.codec_type == ffi::AVMEDIA_TYPE_VIDEO && raw.start_time != ffi::AV_NOPTS_VALUE {
                if raw.time_base.num <= 0 || raw.time_base.den <= 0 {
                    bail!("invalid video start time base");
                }
                item.insert(
                    "start_time_exact".into(),
                    json!([raw.start_time, raw.time_base.num, raw.time_base.den]),
                );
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

struct VideoTiming {
    hash: Sha256,
    base: ffi::AVRational,
    packets: Vec<(i64, i64, i32)>,
}

const MAX_VIDEO_PACKETS: usize = 2_000_000;

fn normalized_time(ticks: i64, base: ffi::AVRational) -> Result<(i128, i128)> {
    if ticks == ffi::AV_NOPTS_VALUE || base.num <= 0 || base.den <= 0 {
        bail!("invalid video packet timestamp or time base");
    }
    let numerator = i128::from(ticks) * i128::from(base.num);
    let denominator = i128::from(base.den);
    let (mut a, mut b) = (numerator.abs(), denominator);
    while b != 0 {
        (a, b) = (b, a % b);
    }
    Ok((numerator / a, denominator / a))
}

impl VideoTiming {
    fn new(base: ffi::AVRational) -> Result<Self> {
        normalized_time(0, base)?;
        let mut hash = Sha256::new();
        hash.update(b"DPN video packet timing v1\0");
        Ok(Self {
            hash,
            base,
            packets: Vec::new(),
        })
    }

    fn add(&mut self, pts: i64, duration: i64, flags: i32, side_data_elems: i32) -> Result<()> {
        if pts == ffi::AV_NOPTS_VALUE || duration <= 0 {
            bail!("video packet presentation timing is unavailable or ambiguous");
        }
        if flags & (ffi::AV_PKT_FLAG_CORRUPT | ffi::AV_PKT_FLAG_DISCARD) as i32 != 0
            || side_data_elems != 0
        {
            bail!("unsupported or corrupt video packet timing metadata");
        }
        if self.packets.len() >= MAX_VIDEO_PACKETS {
            bail!("video packet count exceeds strict timing limit");
        }
        self.packets
            .try_reserve(1)
            .context("allocating video timing evidence")?;
        self.packets.push((pts, duration, flags));
        Ok(())
    }

    fn finish(mut self) -> Result<Value> {
        // Re-encoding can change packet decode order and keyframe locations.
        self.packets.sort_unstable_by_key(|packet| packet.0);
        let minimum = self
            .packets
            .first()
            .context("video stream has no comparable packets")?
            .0;
        let (num, den) = normalized_time(minimum, self.base)?;
        let count = self.packets.len();
        let mut durations = Vec::new();
        durations
            .try_reserve_exact(self.packets.len())
            .context("allocating video durations")?;
        let mut previous = None;
        for (pts, duration, flags) in self.packets {
            if previous == Some(pts) {
                bail!("duplicate video packet presentation timestamp is ambiguous");
            }
            previous = Some(pts);
            self.hash
                .update((flags & !(ffi::AV_PKT_FLAG_KEY as i32)).to_le_bytes());
            let (num, den) = normalized_time(pts, self.base)?;
            self.hash.update(num.to_le_bytes());
            self.hash.update(den.to_le_bytes());
            durations.push(duration);
        }
        Ok(
            json!({"count": count, "sha256": format!("{:x}", self.hash.finalize()),
            "minimum_pts": [num.to_string(), den.to_string()],
            "time_base": [self.base.num, self.base.den], "durations": durations}),
        )
    }
}

struct PayloadHash {
    hash: Sha256,
    count: u64,
    is_audio: bool,
}

fn hash_bytes(hash: &mut Sha256, data: *const u8, size: usize) -> Result<()> {
    if size > isize::MAX as usize || (size != 0 && data.is_null()) {
        bail!("invalid audio/subtitle payload buffer");
    }
    hash.update((size as u64).to_le_bytes());
    if size != 0 {
        hash.update(unsafe { std::slice::from_raw_parts(data, size) });
    }
    Ok(())
}

fn hash_packet_side_data(
    hash: &mut Sha256,
    side_data: *const ffi::AVPacketSideData,
    side_data_elems: i32,
    is_audio: bool,
) -> Result<()> {
    let count = usize::try_from(side_data_elems).context("invalid packet side-data count")?;
    if count > 1 || (count != 0 && side_data.is_null()) {
        bail!("unsupported audio/subtitle packet side data");
    }
    hash.update((count as u64).to_le_bytes());
    if count == 1 {
        let side = unsafe { &*side_data };
        if !is_audio || side.type_ != ffi::AV_PKT_DATA_SKIP_SAMPLES || side.size != 10 {
            bail!("unsupported audio/subtitle packet side data");
        }
        hash.update((side.type_ as i64).to_le_bytes());
        hash_bytes(hash, side.data, side.size)?;
    }
    Ok(())
}

fn payloads_in_process(path: &Path) -> Result<Value> {
    checked(|| {
        let mut input = open_with_packet_timing(path, true)?;
        let mut hashes = Vec::new();
        let mut video_timings = Vec::new();
        for stream in input.streams() {
            let stream_raw = unsafe { &*stream.as_ptr() };
            let cp = stream.codecpar();
            let cp = unsafe { &*cp.as_ptr() };
            if cp.codec_type == ffi::AVMEDIA_TYPE_VIDEO {
                video_timings.push(Some(VideoTiming::new(stream.time_base)?));
                hashes.push(None);
                continue;
            }
            video_timings.push(None);
            if cp.codec_type != ffi::AVMEDIA_TYPE_AUDIO
                && cp.codec_type != ffi::AVMEDIA_TYPE_SUBTITLE
            {
                hashes.push(None);
                continue;
            }
            let base = stream.time_base;
            if base.num <= 0 || base.den <= 0 {
                bail!("invalid audio/subtitle packet time base");
            }
            let mut hash = Sha256::new();
            if cp.codec_type == ffi::AVMEDIA_TYPE_AUDIO {
                hashes.push(Some(PayloadHash { hash, count: 0, is_audio: true }));
                continue;
            }
            hash.update(b"DPN subtitle packets v1\0");
            for value in [
                cp.codec_type as i64,
                cp.codec_id as i64,
                cp.codec_tag as i64,
                cp.format as i64,
                cp.bit_rate,
                cp.bits_per_coded_sample as i64,
                cp.bits_per_raw_sample as i64,
                cp.profile as i64,
                cp.level as i64,
                cp.width as i64,
                cp.height as i64,
                cp.sample_aspect_ratio.num as i64,
                cp.sample_aspect_ratio.den as i64,
                cp.framerate.num as i64,
                cp.framerate.den as i64,
                cp.field_order as i64,
                cp.color_range as i64,
                cp.color_primaries as i64,
                cp.color_trc as i64,
                cp.color_space as i64,
                cp.chroma_location as i64,
                cp.video_delay as i64,
                cp.sample_rate as i64,
                cp.block_align as i64,
                cp.frame_size as i64,
                cp.initial_padding as i64,
                cp.trailing_padding as i64,
                cp.seek_preroll as i64,
                cp.ch_layout.order as i64,
                cp.ch_layout.nb_channels as i64,
                base.num as i64,
                base.den as i64,
                stream_raw.start_time,
                stream_raw.duration,
                stream_raw.nb_frames,
            ] {
                hash.update(value.to_le_bytes());
            }
            let extra_size =
                usize::try_from(cp.extradata_size).context("invalid codec extradata size")?;
            hash_bytes(&mut hash, cp.extradata, extra_size)?;
            hashes.push(Some(PayloadHash {
                hash,
                count: 0,
                is_audio: cp.codec_type == ffi::AVMEDIA_TYPE_AUDIO,
            }));
        }
        let mut video_packet_count = 0usize;
        while let Some(packet) = input.read_packet()? {
            let index =
                usize::try_from(packet.stream_index).context("invalid packet stream index")?;
            if let Some(video) = video_timings
                .get_mut(index)
                .context("packet references unknown stream")?
            {
                if packet.size <= 0 || packet.data.is_null() {
                    bail!("empty video packet cannot establish presentation timing");
                }
                if video_packet_count >= MAX_VIDEO_PACKETS {
                    bail!("total video packet count exceeds strict timing limit");
                }
                video_packet_count += 1;
                video.add(packet.pts, packet.duration, packet.flags, packet.side_data_elems)?;
                continue;
            }
            let Some(hash) = hashes
                .get_mut(index)
                .context("packet references unknown stream")?
            else {
                continue;
            };
            if packet.pts == ffi::AV_NOPTS_VALUE || packet.duration < 0 {
                bail!("audio/subtitle packet timing is unavailable for stream {index}: pts {}, duration {}", packet.pts, packet.duration);
            }
            if packet.flags & ffi::AV_PKT_FLAG_CORRUPT as i32 != 0 {
                bail!("corrupt audio/subtitle packet");
            }
            let size =
                usize::try_from(packet.size).context("invalid audio/subtitle packet size")?;
            if size == 0 || packet.data.is_null() {
                bail!("empty audio/subtitle packet");
            }
            if !hash.is_audio {
                for value in [packet.pts, packet.dts, packet.duration, packet.flags as i64,
                    packet.time_base.num as i64, packet.time_base.den as i64] {
                    hash.hash.update(value.to_le_bytes());
                }
                hash_bytes(&mut hash.hash, packet.data, size)?;
            }
            hash_packet_side_data(&mut hash.hash, packet.side_data, packet.side_data_elems, hash.is_audio)?;
            hash.count = hash.count.checked_add(1).context("packet count overflow")?;
        }
        let mut result = Vec::with_capacity(hashes.len());
        for hash in hashes {
            if let Some(hash) = hash {
                if hash.count == 0 {
                    bail!("audio/subtitle stream has no comparable packets");
                }
                if hash.is_audio {
                    // Audio content is intentionally not compared under the decoded-property policy.
                    result.push(Value::Null);
                } else {
                    result.push(
                        json!({"count": hash.count, "sha256": format!("{:x}", hash.hash.finalize())}),
                    );
                }
            } else {
                result.push(Value::Null);
            }
        }
        let mut videos = Vec::with_capacity(video_timings.len());
        for video in video_timings {
            videos.push(match video { Some(video) => video.finish()?, None => Value::Null });
        }
        Ok(json!({"audio_subtitle": result, "video_timing": videos}))
    })
    .context("inspecting audio/subtitle payloads and video packet timing")
}

struct AudioProperties {
    channels: i32,
    sample_rate: i32,
    samples: u64,
    time_base: ffi::AVRational,
    start_ns: Option<i128>,
    last_pts_ns: Option<i128>,
    end_ns: Option<i128>,
}

impl AudioProperties {
    fn add_timing(&mut self, pts: i64, samples: i32, rate: i32) -> Result<()> {
        let base = self.time_base;
        if pts == ffi::AV_NOPTS_VALUE || base.num <= 0 || base.den <= 0 {
            bail!("decoded audio presentation timing is unavailable");
        }
        // A coarser clock cannot demonstrate continuity to the tolerance below.
        let tick_ns = (i128::from(base.num) * 1_000_000_000 + i128::from(base.den) - 1)
            / i128::from(base.den);
        if tick_ns > 5_000_000 {
            bail!("decoded audio time base is too coarse");
        }
        let pts_ns = i128::from(pts) * i128::from(base.num) * 1_000_000_000 / i128::from(base.den);
        if let (Some(previous_pts), Some(previous_end)) = (self.last_pts_ns, self.end_ns) {
            let tolerance = 2_000_000_i128.max(tick_ns * 2);
            let expected = self.start_ns.context("missing decoded audio start")?
                + i128::from(self.samples) * 1_000_000_000 / i128::from(rate);
            if pts_ns <= previous_pts
                || (pts_ns - previous_end).abs() > tolerance
                || (pts_ns - expected).abs() > tolerance
            {
                bail!("decoded audio presentation timeline has a gap, overlap, drift or reordered frame");
            }
        }
        self.start_ns.get_or_insert(pts_ns);
        self.last_pts_ns = Some(pts_ns);
        self.end_ns = Some(pts_ns + i128::from(samples) * 1_000_000_000 / i128::from(rate));
        Ok(())
    }
}

struct DecodedVideoTiming {
    base: ffi::AVRational,
    last_pts: Option<i64>,
    hash: Sha256,
}

impl DecodedVideoTiming {
    fn add(&mut self, pts: i64) -> Result<()> {
        if pts == ffi::AV_NOPTS_VALUE || self.last_pts.is_some_and(|last| pts <= last) {
            bail!("decoded video presentation timestamps are unavailable or ambiguous");
        }
        let (num, den) = normalized_time(pts, self.base)?;
        self.hash.update(num.to_le_bytes());
        self.hash.update(den.to_le_bytes());
        self.last_pts = Some(pts);
        Ok(())
    }
}

struct Decoder {
    context: AVCodecContext,
    frames: usize,
    audio: Option<AudioProperties>,
    video: Option<DecodedVideoTiming>,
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
                if let Some(video) = &mut decoder.video {
                    video.add(frame.pts)?;
                }
                if let Some(audio) = &mut decoder.audio {
                    if frame.ch_layout.nb_channels <= 0
                        || frame.sample_rate <= 0
                        || frame.nb_samples <= 0
                    {
                        bail!("decoded audio properties are unavailable");
                    }
                    if audio.samples == 0 {
                        audio.channels = frame.ch_layout.nb_channels;
                        audio.sample_rate = frame.sample_rate;
                    } else if audio.channels != frame.ch_layout.nb_channels
                        || audio.sample_rate != frame.sample_rate
                    {
                        bail!("decoded audio properties changed within a stream");
                    }
                    audio.add_timing(frame.pts, frame.nb_samples, frame.sample_rate)?;
                    audio.samples = audio
                        .samples
                        .checked_add(frame.nb_samples as u64)
                        .context("decoded audio sample count overflow")?;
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

fn decode_in_process(path: &Path, audio_only: bool) -> Result<Value> {
    checked(|| {
        let mut input = open_with_packet_timing(path, true)?;
        let mut decoders: Vec<Option<Decoder>> = Vec::new();
        for stream in input.streams() {
            let cp = stream.codecpar();
            if cp.codec_type != ffi::AVMEDIA_TYPE_AUDIO
                && (audio_only || cp.codec_type != ffi::AVMEDIA_TYPE_VIDEO)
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
            let audio = (cp.codec_type == ffi::AVMEDIA_TYPE_AUDIO).then_some(AudioProperties {
                channels: 0, sample_rate: 0, samples: 0, time_base: stream.time_base,
                start_ns: None, last_pts_ns: None, end_ns: None,
            });
            let video = (cp.codec_type == ffi::AVMEDIA_TYPE_VIDEO).then(|| DecodedVideoTiming {
                base: stream.time_base, last_pts: None, hash: Sha256::new(),
            });
            decoders.push(Some(Decoder { context, frames: 0, audio, video }));
        }
        if !audio_only && decoders.iter().all(Option::is_none) {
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
        let result: Vec<Value> = decoders.into_iter().map(|decoder| Ok(match decoder { Some(decoder) => match decoder.audio {
            Some(audio) => json!({"channels": audio.channels, "sample_rate": audio.sample_rate, "samples": audio.samples,
                "start_ns": audio.start_ns.context("missing decoded audio start")?.to_string(),
                "end_ns": audio.end_ns.context("missing decoded audio end")?.to_string()}),
            None => match decoder.video {
                Some(video) => json!({"video_frames": decoder.frames, "video_pts_sha256": format!("{:x}", video.hash.finalize())}),
                None => Value::Null,
            },
        }, None => Value::Null })).collect::<Result<_>>()?;
        Ok(Value::Array(result))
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
        "payloads" => payloads_in_process(path),
        "decode" => {
            decode_in_process(path, false)?;
            Ok(Value::Null)
        }
        "audio_evidence" => decode_in_process(path, true),
        "source_evidence" => decode_in_process(path, false),
        "candidate_evidence" => decode_in_process(path, false),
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

pub(super) fn media_payloads(path: &Path) -> Result<Value> {
    inspect("payloads", path)
}

#[cfg(test)]
pub(super) fn audio_subtitle_payloads(path: &Path) -> Result<Value> {
    Ok(media_payloads(path)?
        .get("audio_subtitle")
        .context("missing audio/subtitle payloads")?
        .clone())
}

pub(super) fn source_decode_properties(path: &Path) -> Result<Value> {
    inspect("source_evidence", path)
}

pub(super) fn candidate_decode_properties(path: &Path) -> Result<Value> {
    inspect("candidate_evidence", path)
}

#[cfg(test)]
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
    fn audio_timeline_rejects_missing_reordered_and_drifting_timestamps() {
        let make = || AudioProperties {
            channels: 1,
            sample_rate: 48000,
            samples: 0,
            time_base: ffi::AVRational { num: 1, den: 1000 },
            start_ns: None,
            last_pts_ns: None,
            end_ns: None,
        };
        assert!(make().add_timing(ffi::AV_NOPTS_VALUE, 480, 48000).is_err());
        let mut coarse = make();
        coarse.time_base = ffi::AVRational { num: 1, den: 100 };
        assert!(coarse.add_timing(0, 480, 48000).is_err());
        let mut timeline = make();
        timeline.add_timing(0, 480, 48000).unwrap();
        timeline.samples += 480;
        assert!(timeline.add_timing(0, 480, 48000).is_err());
        assert!(timeline.add_timing(510, 480, 48000).is_err());
        timeline.add_timing(11, 480, 48000).unwrap();
        timeline.samples += 480;
        timeline.add_timing(22, 480, 48000).unwrap();
        timeline.samples += 480;
        assert!(timeline.add_timing(33, 480, 48000).is_err());
    }

    #[test]
    fn decoded_video_timestamps_must_be_present_ordered_and_exact() {
        let mut first = DecodedVideoTiming {
            base: ffi::AVRational { num: 1, den: 1000 },
            last_pts: None,
            hash: Sha256::new(),
        };
        assert!(first.add(ffi::AV_NOPTS_VALUE).is_err());
        first.add(0).unwrap();
        assert!(first.add(0).is_err());
        first.add(42).unwrap();
        assert!(first.add(41).is_err());
        let mut equivalent = DecodedVideoTiming {
            base: ffi::AVRational { num: 1, den: 16000 },
            last_pts: None,
            hash: Sha256::new(),
        };
        equivalent.add(0).unwrap();
        equivalent.add(672).unwrap();
        assert_eq!(first.hash.finalize(), equivalent.hash.finalize());
    }

    #[test]
    fn video_packets_are_compared_in_presentation_order_with_durations_attached() {
        let base = ffi::AVRational { num: 1, den: 1000 };
        let mut source = VideoTiming::new(base).unwrap();
        source.add(0, 41, ffi::AV_PKT_FLAG_KEY as i32, 0).unwrap();
        source.add(83, 43, 0, 0).unwrap();
        source.add(42, 42, 0, 0).unwrap();
        let mut reordered = VideoTiming::new(base).unwrap();
        reordered.add(0, 41, 0, 0).unwrap();
        reordered
            .add(42, 42, ffi::AV_PKT_FLAG_KEY as i32, 0)
            .unwrap();
        reordered.add(83, 43, 0, 0).unwrap();
        let source = source.finish().unwrap();
        let reordered = reordered.finish().unwrap();
        assert_eq!(source["sha256"], reordered["sha256"]);
        assert_eq!(source["durations"], serde_json::json!([41, 42, 43]));
        assert_eq!(source["durations"], reordered["durations"]);
        let mut shifted_tail = VideoTiming::new(base).unwrap();
        shifted_tail.add(0, 41, 0, 0).unwrap();
        shifted_tail.add(42, 42, 0, 0).unwrap();
        shifted_tail.add(84, 43, 0, 0).unwrap();
        assert_ne!(source["sha256"], shifted_tail.finish().unwrap()["sha256"]);
    }

    #[test]
    fn video_packet_times_are_normalized_complete_and_fail_closed() {
        let ms = ffi::AVRational { num: 1, den: 1000 };
        let clock = ffi::AVRational { num: 1, den: 90000 };
        assert_eq!(normalized_time(0, ms).unwrap(), (0, 1));
        assert_eq!(normalized_time(-500, ms).unwrap(), (-1, 2));
        assert!(normalized_time(ffi::AV_NOPTS_VALUE, ms).is_err());
        assert!(VideoTiming::new(ffi::AVRational { num: 0, den: 1 }).is_err());
        assert!(VideoTiming::new(ms).unwrap().finish().is_err());
        let mut first = VideoTiming::new(ms).unwrap();
        first.add(6000, 100, 0, 0).unwrap();
        first.add(6200, 100, 0, 0).unwrap();
        let first = first.finish().unwrap();
        assert_eq!(first["minimum_pts"], json!(["6", "1"]));
        let mut equivalent = VideoTiming::new(clock).unwrap();
        equivalent.add(540000, 9000, 0, 0).unwrap();
        equivalent.add(558000, 9000, 0, 0).unwrap();
        let equivalent = equivalent.finish().unwrap();
        assert_eq!(first["sha256"], equivalent["sha256"]);
        assert_eq!(first["minimum_pts"], equivalent["minimum_pts"]);
        let mut later_shifted = VideoTiming::new(ms).unwrap();
        later_shifted.add(6000, 100, 0, 0).unwrap();
        later_shifted.add(6300, 100, 0, 0).unwrap();
        let later_shifted = later_shifted.finish().unwrap();
        assert_eq!(first["minimum_pts"], later_shifted["minimum_pts"]);
        assert_ne!(first["sha256"], later_shifted["sha256"]);
        let mut different_flags = VideoTiming::new(ms).unwrap();
        different_flags
            .add(6000, 100, ffi::AV_PKT_FLAG_KEY as i32, 0)
            .unwrap();
        different_flags.add(6200, 100, 0, 0).unwrap();
        assert_eq!(first["sha256"], different_flags.finish().unwrap()["sha256"]);
        let mut other_flags = VideoTiming::new(ms).unwrap();
        other_flags
            .add(6000, 100, ffi::AV_PKT_FLAG_DISPOSABLE as i32, 0)
            .unwrap();
        other_flags.add(6200, 100, 0, 0).unwrap();
        assert_ne!(first["sha256"], other_flags.finish().unwrap()["sha256"]);
        let mut invalid = VideoTiming::new(ms).unwrap();
        assert!(invalid.add(ffi::AV_NOPTS_VALUE, 100, 0, 0).is_err());
        assert!(invalid.add(100, 0, 0, 0).is_err());
        assert!(invalid
            .add(100, 100, ffi::AV_PKT_FLAG_CORRUPT as i32, 0)
            .is_err());
        assert!(invalid
            .add(100, 100, ffi::AV_PKT_FLAG_DISCARD as i32, 0)
            .is_err());
        assert!(invalid.add(100, 100, 0, 1).is_err());
        assert!(invalid.add(100, 100, 0, -1).is_err());
        invalid.add(100, 100, 0, 0).unwrap();
        invalid.add(100, 100, 0, 0).unwrap();
        assert!(invalid.finish().is_err());
    }

    #[test]
    fn packet_side_data_is_exact_and_unknown_types_are_held() {
        let mut bytes = [0u8; 10];
        let mut side = ffi::AVPacketSideData {
            data: bytes.as_mut_ptr(),
            size: bytes.len(),
            type_: ffi::AV_PKT_DATA_SKIP_SAMPLES,
        };
        let mut first = Sha256::new();
        hash_packet_side_data(&mut first, &side, 1, true).unwrap();
        let mut changed = [1u8, 0, 0, 0, 0, 0, 0, 0, 0, 0];
        side.data = changed.as_mut_ptr();
        let mut second = Sha256::new();
        hash_packet_side_data(&mut second, &side, 1, true).unwrap();
        assert_ne!(first.finalize(), second.finalize());
        assert!(hash_packet_side_data(&mut Sha256::new(), &side, 1, false).is_err());
        assert!(hash_packet_side_data(&mut Sha256::new(), &side, 2, true).is_err());
        assert!(hash_packet_side_data(&mut Sha256::new(), std::ptr::null(), 1, true).is_err());
        side.size = 9;
        assert!(hash_packet_side_data(&mut Sha256::new(), &side, 1, true).is_err());
        side.size = 10;
        side.type_ = ffi::AV_PKT_DATA_STEREO3D;
        assert!(hash_packet_side_data(&mut Sha256::new(), &side, 1, true).is_err());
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
