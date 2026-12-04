//! Linux-only, opt-in Servarr replacement guard.

use anyhow::{bail, Context, Result};
use fs2::FileExt;
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::collections::BTreeSet;
use std::ffi::{CStr, CString};
use std::fs::{self, File, OpenOptions};
use std::io::{Read, Seek, SeekFrom, Write};
use std::os::fd::{AsRawFd, FromRawFd, RawFd};
use std::os::unix::ffi::OsStrExt;
use std::os::unix::fs::{MetadataExt, OpenOptionsExt};
use std::path::{Component, Path, PathBuf};
#[cfg(test)]
use std::process::Command;
use std::time::{SystemTime, UNIX_EPOCH};

use super::safe_metadata::FileMetadata;
use super::ReplacePlan;

#[derive(Debug, PartialEq, Eq)]
struct Identity {
    dev: u64,
    ino: u64,
    size: u64,
    mtime: i64,
    mtime_ns: i64,
    ctime: i64,
    ctime_ns: i64,
}

fn identity(metadata: &fs::Metadata) -> Identity {
    Identity {
        dev: metadata.dev(),
        ino: metadata.ino(),
        size: metadata.len(),
        mtime: metadata.mtime(),
        mtime_ns: metadata.mtime_nsec(),
        ctime: metadata.ctime(),
        ctime_ns: metadata.ctime_nsec(),
    }
}

fn digest(file: &mut File) -> Result<[u8; 32]> {
    file.seek(SeekFrom::Start(0))?;
    let mut hash = Sha256::new();
    let mut buf = [0u8; 128 * 1024];
    loop {
        let n = file.read(&mut buf)?;
        if n == 0 {
            break;
        }
        hash.update(&buf[..n]);
    }
    Ok(hash.finalize().into())
}

fn open_dir_without_symlinks(path: &Path) -> Result<File> {
    if !path.is_absolute() {
        bail!("guarded paths must be absolute");
    }
    let mut dir = File::open("/")?;
    for component in path.components() {
        match component {
            Component::RootDir => {}
            Component::Normal(name) => {
                let name = CString::new(name.as_bytes())?;
                let fd = unsafe {
                    libc::openat(
                        dir.as_raw_fd(),
                        name.as_ptr(),
                        libc::O_RDONLY | libc::O_DIRECTORY | libc::O_NOFOLLOW | libc::O_CLOEXEC,
                    )
                };
                if fd < 0 {
                    return Err(std::io::Error::last_os_error())
                        .with_context(|| format!("opening directory {:?} without symlinks", path));
                }
                dir = unsafe { File::from_raw_fd(fd) };
            }
            _ => bail!("guarded paths must not contain traversal components"),
        }
    }
    Ok(dir)
}

fn check_filesystem(file: &File) -> Result<()> {
    let mut stat = std::mem::MaybeUninit::<libc::statfs>::uninit();
    if unsafe { libc::fstatfs(file.as_raw_fd(), stat.as_mut_ptr()) } != 0 {
        return Err(std::io::Error::last_os_error()).context("checking filesystem");
    }
    let magic = unsafe { stat.assume_init().f_type } as u64;
    // Only local filesystems with known file and directory fsync semantics.
    if !matches!(magic, 0xef53 | 0x58465342 | 0x9123683e) {
        bail!("unsupported filesystem for guarded replacement (type {magic:#x})");
    }
    Ok(())
}

fn rename_noreplace(from_dir: RawFd, from: &CStr, to_dir: RawFd, to: &CStr) -> std::io::Result<()> {
    // musl does not necessarily provide the renameat2 libc symbol. Use the
    // Linux syscall directly and fail rather than falling back to an overwrite.
    let result = unsafe {
        libc::syscall(
            libc::SYS_renameat2,
            from_dir as libc::c_long,
            from.as_ptr(),
            to_dir as libc::c_long,
            to.as_ptr(),
            libc::RENAME_NOREPLACE as libc::c_long,
        )
    };
    if result == 0 {
        Ok(())
    } else {
        Err(std::io::Error::last_os_error())
    }
}

fn absent(path: &Path) -> Result<()> {
    match fs::symlink_metadata(path) {
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(()),
        Err(e) => Err(e).with_context(|| format!("checking collision at {:?}", path)),
        Ok(_) => bail!("guarded replacement path already exists: {:?}", path),
    }
}

#[path = "safe_media.rs"]
mod media;
pub(crate) use media::run_internal as run_internal_media_inspection;
#[cfg(test)]
use media::{audio_subtitle_payloads, decode_video_and_audio};
use media::{candidate_decode_properties, media_payloads, probe, source_decode_properties};

fn tag<'a>(stream: &'a Value, key: &str) -> Option<&'a str> {
    stream
        .get("tags")?
        .as_object()?
        .iter()
        .find(|(k, _)| k.eq_ignore_ascii_case(key))
        .and_then(|(_, v)| v.as_str())
}

fn stream_key(stream: &Value, mp4_candidate: bool, allow_audio_name: bool) -> Result<String> {
    let kind = stream
        .get("codec_type")
        .and_then(Value::as_str)
        .context("unknown stream type")?;
    let codec = stream
        .get("codec_name")
        .and_then(Value::as_str)
        .context("unknown stream codec")?;
    if codec == "unknown" {
        bail!("unknown stream codec");
    }
    let disposition = stream
        .get("disposition")
        .and_then(Value::as_object)
        .context("missing stream dispositions")?;
    let mut flags = Vec::new();
    for name in ["default", "forced", "attached_pic"] {
        flags.push(
            disposition
                .get(name)
                .and_then(Value::as_i64)
                .context("missing stream disposition")?,
        );
    }
    if flags[2] != 0 {
        bail!("attached pictures are unsupported in strict mode");
    }
    let channels = if kind == "audio" {
        let n = stream
            .get("channels")
            .and_then(Value::as_u64)
            .context("unknown audio channel count")?;
        if n == 0 {
            bail!("unknown audio channel count");
        }
        Some((n, stream.get("channel_layout").and_then(Value::as_str)))
    } else {
        None
    };
    match kind {
        "video" | "audio" => {}
        "subtitle" => {
            if !matches!(
                codec,
                "subrip" | "srt" | "ass" | "ssa" | "mov_text" | "webvtt" | "text"
            ) {
                bail!("unsupported or bitmap subtitle codec in strict mode: {codec}");
            }
        }
        _ => bail!("unsupported {kind} stream in strict mode"),
    }
    let title = tag(stream, "title");
    let name = tag(stream, "name");
    if mp4_candidate && kind == "audio" {
        if let (Some(title), Some(name)) = (title, name) {
            if title != name {
                bail!("conflicting MP4 audio title and name");
            }
        }
    }
    let title = if allow_audio_name && kind == "audio" {
        title.or_else(|| name.filter(|name| !name.is_empty()))
    } else {
        title
    };
    Ok(format!(
        "{:?}",
        (kind, tag(stream, "language"), title, disposition, channels)
    ))
}

fn seconds(value: &str) -> Result<f64> {
    let result: f64 = value.parse().context("invalid time")?;
    if !result.is_finite() {
        bail!("non-finite time");
    }
    Ok(result)
}

fn stream_time(stream: &Value, field: &str, matroska: bool) -> Result<f64> {
    if let Some(value) = stream.get(field).and_then(Value::as_str) {
        let parsed = seconds(value)?;
        if field == "duration" && parsed <= 0.0 {
            bail!("stream duration is not positive");
        }
        return Ok(parsed);
    }
    if field == "duration" && matroska {
        let value = tag(stream, "duration")
            .context("stream duration and Matroska DURATION tag are unavailable")?;
        let start = stream_time(stream, "start_time", matroska)?;
        if start.abs() > 0.1 {
            bail!("Matroska DURATION is ambiguous for a stream with a non-zero start");
        }
        let mut parts = value.split(':');
        let hours = parts.next().context("invalid Matroska DURATION")?;
        let minutes = parts.next().context("invalid Matroska DURATION")?;
        let sec = parts.next().context("invalid Matroska DURATION")?;
        if parts.next().is_some()
            || hours.is_empty()
            || minutes.len() != 2
            || !hours.bytes().all(|b| b.is_ascii_digit())
            || !minutes.bytes().all(|b| b.is_ascii_digit())
        {
            bail!("invalid Matroska DURATION");
        }
        let (whole, fraction) = sec.split_once('.').unwrap_or((sec, ""));
        if whole.len() != 2
            || !whole.bytes().all(|b| b.is_ascii_digit())
            || (!fraction.is_empty()
                && (fraction.len() > 9 || !fraction.bytes().all(|b| b.is_ascii_digit())))
            || (sec.contains('.') && fraction.is_empty())
        {
            bail!("invalid Matroska DURATION");
        }
        let hours: u32 = hours.parse()?;
        let minutes: u8 = minutes.parse()?;
        let sec = seconds(sec)?;
        if minutes >= 60 || !(0.0..60.0).contains(&sec) {
            bail!("invalid Matroska DURATION");
        }
        let duration = f64::from(hours) * 3600.0 + f64::from(minutes) * 60.0 + sec;
        if duration <= 0.0 {
            bail!("Matroska DURATION is not positive");
        }
        return Ok(duration);
    }
    bail!("stream {field} is unavailable")
}

fn normalized_tags(
    tags: Option<&Value>,
    ignore_duration: bool,
) -> Result<std::collections::BTreeMap<String, String>> {
    let mut result = std::collections::BTreeMap::new();
    if let Some(tags) = tags {
        for (key, value) in tags.as_object().context("invalid media tags")? {
            if key.eq_ignore_ascii_case("encoder")
                || (ignore_duration && key.eq_ignore_ascii_case("duration"))
            {
                continue;
            }
            let value = value.as_str().context("invalid media tag value")?;
            if result
                .insert(key.to_ascii_lowercase(), value.to_owned())
                .is_some()
            {
                bail!("ambiguous media metadata");
            }
        }
    }
    Ok(result)
}

fn verify_source_name_visibility(inventory: &Value, version: u32) -> Result<()> {
    let format = inventory
        .get("format")
        .and_then(|value| value.get("format_name"))
        .and_then(Value::as_str)
        .context("source container format is unavailable")?;
    // The MOV demuxer identifies MOV, MP4 and related containers by this same list.
    // Only 62.12.102 has been audited to expose track-level name atoms.
    if format.split(',').any(|name| name == "mov") && version != 0x3e0c66 {
        bail!("strict MOV/MP4 source name preservation requires audited libavformat 62.12.102");
    }
    Ok(())
}

fn is_mkvmerge_derived_statistic(
    key: &str,
    tags: &std::collections::BTreeMap<String, String>,
    stream: &Value,
) -> bool {
    let (base, suffix) = key
        .strip_suffix("-eng")
        .map_or((key, ""), |base| (base, "-eng"));
    if !matches!(
        base,
        "bps"
            | "duration"
            | "number_of_frames"
            | "number_of_bytes"
            | "_statistics_tags"
            | "_statistics_writing_app"
            | "_statistics_writing_date_utc"
    ) {
        return false;
    }
    let get = |name: &str| tags.get(&format!("{name}{suffix}")).map(String::as_str);
    if get("_statistics_tags") != Some("BPS DURATION NUMBER_OF_FRAMES NUMBER_OF_BYTES")
        || !get("_statistics_writing_app").is_some_and(|app| app.starts_with("mkvmerge "))
        || !get("_statistics_writing_date_utc").is_some_and(|date| !date.is_empty())
        || !["bps", "number_of_frames", "number_of_bytes"]
            .iter()
            .all(|name| {
                get(name).is_some_and(|value| {
                    !value.is_empty() && value.bytes().all(|b| b.is_ascii_digit())
                })
            })
    {
        return false;
    }
    // The unqualified DURATION is independently checked as stream timing.
    // A language-qualified duplicate can be omitted only if it agrees with it.
    base != "duration" || (suffix == "-eng" && get("duration") == tag(stream, "DURATION"))
}

fn compare_format(source: &Value, candidate: &Value) -> Result<()> {
    let source = source
        .get("format")
        .and_then(Value::as_object)
        .context("missing source container inventory")?;
    let candidate = candidate
        .get("format")
        .and_then(Value::as_object)
        .context("missing candidate container inventory")?;
    for format in [source, candidate] {
        if format
            .get("format_name")
            .and_then(Value::as_str)
            .is_none_or(str::is_empty)
        {
            bail!("container format is unavailable");
        }
    }
    for field in ["start_time", "duration"] {
        let src = source
            .get(field)
            .and_then(Value::as_str)
            .with_context(|| format!("missing source container {field}"))?;
        let dst = candidate
            .get(field)
            .and_then(Value::as_str)
            .with_context(|| format!("missing candidate container {field}"))?;
        let src = seconds(src)?;
        let dst = seconds(dst)?;
        if field == "duration" && (src <= 0.0 || dst <= 0.0) {
            bail!("container duration is not positive");
        }
        if (src - dst).abs() > 0.100_001 {
            bail!("container {field} changed");
        }
    }
    let expected = normalized_tags(source.get("tags"), false)?;
    let actual = normalized_tags(candidate.get("tags"), false)?;
    for (key, value) in expected {
        if actual.get(&key) != Some(&value) {
            bail!("container metadata {key:?} was not preserved");
        }
    }
    Ok(())
}

fn exact_video_start(stream: &Value) -> Result<(i128, i128)> {
    let values = stream
        .get("start_time_exact")
        .and_then(Value::as_array)
        .context("video start time is unavailable")?;
    if values.len() != 3 {
        bail!("invalid video start time");
    }
    let ticks = values[0]
        .as_i64()
        .context("invalid video start timestamp")?;
    let num = values[1]
        .as_i64()
        .context("invalid video start time base")?;
    let den = values[2]
        .as_i64()
        .context("invalid video start time base")?;
    if ticks == i64::MIN
        || !(1..=i32::MAX as i64).contains(&num)
        || !(1..=i32::MAX as i64).contains(&den)
    {
        bail!("invalid or ambiguous video start time");
    }
    Ok((i128::from(ticks) * i128::from(num), i128::from(den)))
}

fn compare_decoded_audio(
    source: &Value,
    candidate: &Value,
    source_inventory: &Value,
    candidate_inventory: &Value,
) -> Result<()> {
    let source = source
        .as_array()
        .context("missing source decoded audio evidence")?;
    let candidate = candidate
        .as_array()
        .context("missing candidate decoded audio evidence")?;
    let source_streams = source_inventory["streams"]
        .as_array()
        .context("missing source streams")?;
    let candidate_streams = candidate_inventory["streams"]
        .as_array()
        .context("missing candidate streams")?;
    if source.len() != source_streams.len()
        || candidate.len() != candidate_streams.len()
        || source.len() != candidate.len()
    {
        bail!("decoded audio stream inventory is incomplete");
    }
    for index in 0..source.len() {
        if source_streams[index]["codec_type"].as_str() != Some("audio") {
            if source_streams[index]["codec_type"].as_str() != Some("video")
                && (!source[index].is_null() || !candidate[index].is_null())
            {
                bail!("unexpected decoded audio stream");
            }
            continue;
        }
        if candidate_streams[index]["codec_type"].as_str() != Some("audio") {
            bail!("decoded audio stream position changed");
        }
        let values = |value: &Value, stream: &Value| -> Result<(i128, i128)> {
            let channels = value["channels"]
                .as_u64()
                .filter(|&n| n > 0)
                .context("missing decoded audio channels")?;
            let rate = value["sample_rate"]
                .as_u64()
                .filter(|&n| n > 0 && n <= i32::MAX as u64)
                .context("missing decoded audio sample rate")?;
            let samples = value["samples"]
                .as_u64()
                .filter(|&n| n > 0)
                .context("missing decoded audio samples")?;
            if stream["channels"].as_u64() != Some(channels) {
                bail!("decoded audio channel count disagrees with stream metadata");
            }
            Ok((i128::from(samples), i128::from(rate)))
        };
        let (source_samples, source_rate) = values(&source[index], &source_streams[index])?;
        let (candidate_samples, candidate_rate) =
            values(&candidate[index], &candidate_streams[index])?;
        if source[index]["channels"] != candidate[index]["channels"] {
            bail!("decoded audio channel count changed");
        }
        for key in ["start_ns", "end_ns"] {
            let timestamp = |value: &Value| -> Result<i128> {
                value[key]
                    .as_str()
                    .context("missing decoded audio timeline")?
                    .parse()
                    .context("invalid decoded audio timeline")
            };
            let original = timestamp(&source[index])?;
            let converted = timestamp(&candidate[index])?;
            let tolerance = if key == "start_ns" {
                20_000_000
            } else {
                30_000_000
            };
            if (original - converted).abs() > tolerance {
                bail!("decoded audio presentation timeline changed ({key}: {original} ns vs {converted} ns)");
            }
        }
        let delta = (source_samples * candidate_rate - candidate_samples * source_rate).abs();
        if delta * 10 > source_rate * candidate_rate {
            bail!("decoded audio duration changed by more than 100 ms");
        }
    }
    Ok(())
}

fn compare_video_timing(
    source: &Value,
    candidate: &Value,
    source_decode: &Value,
    candidate_decode: &Value,
) -> Result<()> {
    let source = source.as_array().context("missing source video timing")?;
    let candidate = candidate
        .as_array()
        .context("missing candidate video timing")?;
    let source_decode = source_decode
        .as_array()
        .context("missing source decoded frames")?;
    let candidate_decode = candidate_decode
        .as_array()
        .context("missing candidate decoded frames")?;
    if source.len() != candidate.len()
        || source.len() != source_decode.len()
        || source.len() != candidate_decode.len()
    {
        bail!("video packet presentation timing changed: incomplete evidence");
    }
    for index in 0..source.len() {
        let before = &source[index];
        let after = &candidate[index];
        if before.is_null() && after.is_null() {
            continue;
        }
        let count = before["count"]
            .as_u64()
            .filter(|&n| n > 0)
            .context("missing source video packet count")?;
        if after["count"].as_u64() != Some(count)
            || source_decode[index]["video_frames"].as_u64() != Some(count)
            || candidate_decode[index]["video_frames"].as_u64() != Some(count)
            || source_decode[index]["video_pts_sha256"].as_str().is_none()
            || source_decode[index]["video_pts_sha256"]
                != candidate_decode[index]["video_pts_sha256"]
            || before["sha256"].as_str().is_none()
            || before["sha256"] != after["sha256"]
            || before["minimum_pts"] != after["minimum_pts"]
        {
            bail!(
                "video packet presentation timing changed: frame count, timestamps or flags differ"
            );
        }
        fn parse(value: &Value, count: u64) -> Result<(i128, i128, &Vec<Value>)> {
            let base = value["time_base"]
                .as_array()
                .filter(|a| a.len() == 2)
                .context("missing video time base")?;
            let num = base[0]
                .as_i64()
                .filter(|&n| n > 0 && n <= i32::MAX as i64)
                .context("invalid video time base")?;
            let den = base[1]
                .as_i64()
                .filter(|&n| n > 0 && n <= i32::MAX as i64)
                .context("invalid video time base")?;
            if i128::from(num) * 200 > i128::from(den) {
                bail!("video time base too coarse");
            }
            let durations = value["durations"]
                .as_array()
                .context("missing video duration evidence")?;
            if durations.len() as u64 != count {
                bail!("incomplete video duration evidence");
            }
            Ok((i128::from(num), i128::from(den), durations))
        }
        let (sn, sd, original) = parse(before, count)?;
        let (cn, cd, converted) = parse(after, count)?;
        let tolerance = sn * cd + cn * sd;
        for (left, right) in original.iter().zip(converted) {
            let left = left
                .as_i64()
                .filter(|&n| n > 0)
                .context("invalid source video duration")?;
            let right = right
                .as_i64()
                .filter(|&n| n > 0)
                .context("invalid candidate video duration")?;
            let delta = (i128::from(left) * sn * cd - i128::from(right) * cn * sd).abs();
            if delta > tolerance {
                bail!("video packet presentation timing changed: duration exceeds time-base tolerance");
            }
        }
    }
    Ok(())
}

fn compare_inventory(source: &Value, candidate: &Value) -> Result<()> {
    compare_format(source, candidate)?;
    let candidate_format = candidate
        .get("format")
        .context("missing candidate format")?;
    let mp4_candidate = candidate_format
        .get("format_name")
        .and_then(Value::as_str)
        .is_some_and(|names| names.split(',').any(|name| name == "mp4"));
    // The demuxer also identifies QuickTime as "mov,mp4,...". Only use the
    // title/name equivalence for known MP4 brands, not arbitrary MOV files.
    let allow_audio_name = mp4_candidate
        && matches!(
            tag(candidate_format, "major_brand"),
            Some(
                "isom"
                    | "iso2"
                    | "iso3"
                    | "iso4"
                    | "iso5"
                    | "iso6"
                    | "mp41"
                    | "mp42"
                    | "avc1"
                    | "M4A "
                    | "M4V "
            )
        );
    let streams = |value: &Value,
                   is_candidate: bool,
                   source_keys: Option<&BTreeSet<String>>|
     -> Result<Vec<(String, usize, Value)>> {
        let streams = value
            .get("streams")
            .and_then(Value::as_array)
            .context("missing stream inventory")?;
        let reported = value
            .get("format")
            .and_then(|format| format.get("nb_streams"))
            .and_then(Value::as_u64)
            .context("missing container stream count")?;
        if reported != streams.len() as u64 {
            bail!("container stream inventory is incomplete");
        }
        if streams.is_empty() {
            bail!("empty stream inventory");
        }
        let mut keys = BTreeSet::new();
        let mut result = Vec::new();
        for (index, stream) in streams.iter().enumerate() {
            let ordinary_key = stream_key(stream, is_candidate && mp4_candidate, false)?;
            let alias_key = stream_key(
                stream,
                is_candidate && mp4_candidate,
                is_candidate && allow_audio_name,
            )?;
            let key = if let Some(source_keys) = source_keys {
                let ordinary_matches = source_keys.contains(&ordinary_key);
                let alias_matches = source_keys.contains(&alias_key);
                if ordinary_key != alias_key && ordinary_matches && alias_matches {
                    bail!("ambiguous MP4 audio name mapping");
                }
                if alias_matches {
                    alias_key
                } else {
                    ordinary_key
                }
            } else {
                ordinary_key
            };
            if !keys.insert(key.clone()) {
                bail!("ambiguous duplicate streams in strict mode");
            }
            result.push((key, index, stream.clone()));
        }
        result.sort_by(|a, b| a.0.cmp(&b.0));
        Ok(result)
    };
    let is_matroska = |inventory: &Value| {
        inventory
            .get("format")
            .and_then(|v| v.get("format_name"))
            .and_then(Value::as_str)
            .is_some_and(|names| names.split(',').any(|name| name == "matroska"))
    };
    let source_matroska = is_matroska(source);
    let output_matroska = is_matroska(candidate);
    let source_streams = streams(source, false, None)?;
    let source_keys = source_streams
        .iter()
        .map(|(key, _, _)| key.clone())
        .collect();
    let output_streams = streams(candidate, true, Some(&source_keys))?;
    if source_streams.len() != output_streams.len() {
        bail!("media stream count changed");
    }
    for ((source_key, source_index, source_stream), (output_key, output_index, output_stream)) in
        source_streams.iter().zip(&output_streams)
    {
        if source_key != output_key {
            bail!("media stream metadata, disposition or channel count changed: {source_key:?} vs {output_key:?}");
        }
        if source_stream.get("codec_type").and_then(Value::as_str) == Some("video") {
            let (source_num, source_den) = exact_video_start(source_stream)?;
            let (output_num, output_den) = exact_video_start(output_stream)?;
            // i64 ticks and positive i32 time bases keep both products within i128.
            if source_num * output_den != output_num * source_den {
                bail!("video start time changed");
            }
        }
        let expected_tags = normalized_tags(source_stream.get("tags"), true)?;
        let actual_tags = normalized_tags(output_stream.get("tags"), true)?;
        let title_alias = allow_audio_name
            && output_stream.get("codec_type").and_then(Value::as_str) == Some("audio")
            && !actual_tags.contains_key("title")
            && expected_tags
                .get("title")
                .is_some_and(|title| !title.is_empty() && actual_tags.get("name") == Some(title));
        if title_alias && source_index != output_index {
            bail!("MP4 audio title/name equivalence requires the same stream position");
        }
        if matches!(
            source_stream.get("codec_type").and_then(Value::as_str),
            Some("audio" | "subtitle")
        ) && source_index != output_index
        {
            bail!("audio/subtitle streams must retain their positions");
        }
        if title_alias && expected_tags.get("handler_name") != actual_tags.get("handler_name") {
            bail!("MP4 audio title/name equivalence requires unchanged handler metadata");
        }
        for (key, value) in &expected_tags {
            let derived = source_matroska
                && matches!(
                    source_stream.get("codec_type").and_then(Value::as_str),
                    Some("audio" | "video")
                )
                && is_mkvmerge_derived_statistic(key, &expected_tags, source_stream);
            if !derived && actual_tags.get(key) != Some(value) && !(key == "title" && title_alias) {
                bail!("media stream metadata {key:?} was not preserved");
            }
        }
        if source_stream.get("side_data_list") != output_stream.get("side_data_list") {
            bail!("media stream side data was not preserved exactly");
        }
        for field in [
            "sample_aspect_ratio",
            "color_range",
            "color_space",
            "color_transfer",
            "color_primaries",
            "chroma_location",
            "field_order",
        ] {
            if let Some(expected) = source_stream.get(field) {
                let unspecified = expected.is_null()
                    || expected
                        .as_str()
                        .is_some_and(|value| matches!(value, "unknown" | "unspecified" | "N/A"));
                if !unspecified && output_stream.get(field) != Some(expected) {
                    bail!("media stream property {field:?} was not preserved");
                }
            }
        }
        for field in ["start_time", "duration"] {
            let s = stream_time(source_stream, field, source_matroska)
                .with_context(|| format!("source stream {field} cannot be compared"))?;
            let o = stream_time(output_stream, field, output_matroska)
                .with_context(|| format!("candidate stream {field} cannot be compared"))?;
            if (s - o).abs() > 0.100_001 {
                bail!("media stream {field} changed from {s:.6} to {o:.6}");
            }
        }
    }
    let chapters = |value: &Value| -> Result<Vec<Value>> {
        let chapters = value
            .get("chapters")
            .and_then(Value::as_array)
            .context("missing chapter inventory")?;
        let mut result = Vec::new();
        for chapter in chapters {
            let start = chapter
                .get("start_time")
                .and_then(Value::as_str)
                .context("missing chapter start")?;
            let end = chapter
                .get("end_time")
                .and_then(Value::as_str)
                .context("missing chapter end")?;
            result.push(serde_json::json!([start, end, chapter.get("tags")]));
        }
        Ok(result)
    };
    if chapters(source)? != chapters(candidate)? {
        bail!("chapter inventory changed");
    }
    Ok(())
}

// A forked child can inherit this open file description until exec. Explicitly
// release its flock when guard work ends, rather than relying on the last close.
struct LockedFile(File);

impl LockedFile {
    fn try_exclusive(file: File) -> std::io::Result<Self> {
        FileExt::try_lock_exclusive(&file)?;
        Ok(Self(file))
    }
}

impl std::ops::Deref for LockedFile {
    type Target = File;

    fn deref(&self) -> &File {
        &self.0
    }
}

impl std::ops::DerefMut for LockedFile {
    fn deref_mut(&mut self) -> &mut File {
        &mut self.0
    }
}

impl Drop for LockedFile {
    fn drop(&mut self) {
        loop {
            match FileExt::unlock(&self.0) {
                Ok(()) => break,
                Err(error) if error.kind() == std::io::ErrorKind::Interrupted => continue,
                Err(error) => {
                    log::error!("Failed to release guarded file lock: {error}");
                    break;
                }
            }
        }
    }
}

pub(crate) struct Guard {
    source: LockedFile,
    source_dir: LockedFile,
    source_path: PathBuf,
    identity: Identity,
    hash: [u8; 32],
    inventory: Value,
    payloads: Value,
    source_decoded: Value,
    metadata: FileMetadata,
    rollback_uid: u32,
    staging: Option<File>,
}

impl Guard {
    pub(crate) fn start(plan: &ReplacePlan, backup_dir: &Path) -> Result<Self> {
        Self::start_under(plan, backup_dir, Path::new("/mnt/data4"))
    }

    #[cfg(test)]
    pub(crate) fn start_for_test(
        plan: &ReplacePlan,
        backup_dir: &Path,
        root: &Path,
    ) -> Result<Self> {
        Self::start_under(plan, backup_dir, root)
    }

    fn start_under(plan: &ReplacePlan, backup_dir: &Path, root: &Path) -> Result<Self> {
        if !backup_dir.starts_with(root) || backup_dir == root {
            bail!(
                "rollback directory must be a pre-created directory under {:?}",
                root
            );
        }
        if plan.input_path.starts_with(backup_dir)
            || backup_dir.starts_with(plan.input_path.parent().context("source has no parent")?)
        {
            bail!("rollback directory must be outside the source directory");
        }
        let backup_dir_fd = open_dir_without_symlinks(backup_dir)?;
        check_filesystem(&backup_dir_fd)?;
        let input_parent = plan.input_path.parent().context("source has no parent")?;
        let source_dir = open_dir_without_symlinks(input_parent)?;
        check_filesystem(&source_dir)?;
        if plan.final_output_path.parent() != Some(input_parent) {
            bail!("guard requires source and output to share a directory");
        }
        let source = OpenOptions::new()
            .read(true)
            .custom_flags(libc::O_NOFOLLOW | libc::O_CLOEXEC)
            .open(&plan.input_path)
            .context("opening guarded source")?;
        let mut source =
            LockedFile::try_exclusive(source).context("guarded source is locked by another job")?;
        check_filesystem(&source)?;
        let metadata = source.metadata()?;
        if !metadata.is_file() {
            bail!("guarded source must be a regular file");
        }
        let source_id = identity(&metadata);
        if identity(&fs::symlink_metadata(&plan.input_path)?) != source_id {
            bail!("guarded source changed while acquiring lock");
        }
        let source_dir = LockedFile::try_exclusive(source_dir)
            .context("guarded source directory is locked by another job")?;
        absent(&plan.temp_output_path)?;
        absent(&crate::staging::path_for(&plan.final_output_path, "conv").with_extension("mp4"))?;
        absent(&crate::staging::path_for(&plan.temp_output_path, "ocr"))?;
        absent(&plan.backup_path)?;
        if plan.final_output_path != plan.input_path {
            absent(&plan.final_output_path)?;
        }
        let source_metadata = FileMetadata::capture(&source)?;
        let initial_hash = digest(&mut source)?;
        let inventory = probe(&plan.input_path)?;
        verify_source_name_visibility(&inventory, unsafe { rsmpeg::ffi::avformat_version() })?;
        // Comparing an inventory with itself also rejects unsupported and ambiguous tracks.
        compare_inventory(&inventory, &inventory)?;
        let payloads = media_payloads(&plan.input_path)?;
        let source_decoded = source_decode_properties(&plan.input_path)?;
        if digest(&mut source)? != initial_hash
            || identity(&source.metadata()?) != source_id
            || identity(&fs::symlink_metadata(&plan.input_path)?) != source_id
        {
            bail!("original changed during media inspection");
        }
        let nonce = SystemTime::now().duration_since(UNIX_EPOCH)?.as_nanos();
        let name = CString::new(format!("dpn-{}-{nonce}.partial", std::process::id()))?;
        let verified_name = CString::new(format!("dpn-{}-{nonce}.rollback", std::process::id()))?;
        let meta_partial = CString::new(format!(
            "dpn-{}-{nonce}.metadata.partial",
            std::process::id()
        ))?;
        let meta_name = CString::new(format!("dpn-{}-{nonce}.metadata.json", std::process::id()))?;
        let fd = unsafe {
            libc::openat(
                backup_dir_fd.as_raw_fd(),
                name.as_ptr(),
                libc::O_CREAT | libc::O_EXCL | libc::O_NOFOLLOW | libc::O_RDWR | libc::O_CLOEXEC,
                0o600,
            )
        };
        if fd < 0 {
            return Err(std::io::Error::last_os_error()).context("creating retained rollback copy");
        }
        let mut backup = unsafe { File::from_raw_fd(fd) };
        source.seek(SeekFrom::Start(0))?;
        std::io::copy(&mut *source, &mut backup).context("copying original to rollback")?;
        backup.flush()?;
        backup.sync_all().context("syncing rollback data")?;
        let backup_hash = digest(&mut backup)?;
        let source_hash = digest(&mut source)?;
        if backup_hash != source_hash
            || source_hash != initial_hash
            || identity(&source.metadata()?) != source_id
            || identity(&fs::symlink_metadata(&plan.input_path)?) != source_id
        {
            bail!("original changed or rollback hash mismatch");
        }
        let rollback_uid = source_metadata
            .apply(&backup)
            .context("preserving rollback metadata")?;
        if rollback_uid != metadata.uid() {
            log::warn!("Retained rollback uses service UID {rollback_uid} instead of source UID {}; equal mode classes preserve ordinary mode-bit access, not ownership privileges.", metadata.uid());
        }
        backup.sync_all().context("syncing rollback metadata")?;
        let meta_fd = unsafe {
            libc::openat(
                backup_dir_fd.as_raw_fd(),
                meta_partial.as_ptr(),
                libc::O_CREAT | libc::O_EXCL | libc::O_NOFOLLOW | libc::O_WRONLY | libc::O_CLOEXEC,
                0o600,
            )
        };
        if meta_fd < 0 {
            return Err(std::io::Error::last_os_error()).context("creating rollback metadata");
        }
        let mut meta = unsafe { File::from_raw_fd(meta_fd) };
        serde_json::to_writer(
            &mut meta,
            &source_metadata.manifest(
                &source_hash,
                plan.input_path.as_os_str().as_bytes(),
                source_id.dev,
                source_id.ino,
                source_id.size,
                rollback_uid,
            ),
        )?;
        meta.sync_all()
            .context("syncing rollback metadata manifest")?;
        rename_noreplace(
            backup_dir_fd.as_raw_fd(),
            &meta_partial,
            backup_dir_fd.as_raw_fd(),
            &meta_name,
        )
        .context("publishing rollback metadata without overwrite")?;
        rename_noreplace(
            backup_dir_fd.as_raw_fd(),
            &name,
            backup_dir_fd.as_raw_fd(),
            &verified_name,
        )
        .context("publishing verified rollback without overwrite")?;
        backup_dir_fd
            .sync_all()
            .context("syncing rollback directory")?;
        let backup_path = backup_dir.join(std::ffi::OsStr::from_bytes(verified_name.as_bytes()));
        log::info!("Retained SHA-256 verified rollback: {:?}", backup_path);
        log::warn!("Structural and video/audio decode checks do not prove decoded content or subtitle equivalence; concurrent external writers are not excluded.");
        Ok(Self {
            source,
            source_dir,
            source_path: plan.input_path.clone(),
            identity: source_id,
            hash: source_hash,
            inventory,
            payloads,
            source_decoded,
            metadata: source_metadata,
            rollback_uid,
            staging: None,
        })
    }

    pub(crate) fn create_staging(&mut self, plan: &ReplacePlan) -> Result<CString> {
        if self.staging.is_some() {
            bail!("strict staging was already created");
        }
        if plan.temp_output_path.parent() != self.source_path.parent() {
            bail!("strict staging must share the source directory");
        }
        let name = CString::new(
            plan.temp_output_path
                .file_name()
                .context("staging has no filename")?
                .as_bytes(),
        )?;
        let fd = unsafe {
            libc::openat(
                self.source_dir.as_raw_fd(),
                name.as_ptr(),
                libc::O_CREAT | libc::O_EXCL | libc::O_NOFOLLOW | libc::O_RDWR | libc::O_CLOEXEC,
                0o600,
            )
        };
        if fd < 0 {
            return Err(std::io::Error::last_os_error()).with_context(|| {
                format!(
                    "exclusively creating strict staging {:?}",
                    plan.temp_output_path
                )
            });
        }
        let file = unsafe { File::from_raw_fd(fd) };
        let url = CString::new(format!("/proc/self/fd/{}", file.as_raw_fd()))?;
        self.staging = Some(file);
        Ok(url)
    }

    #[cfg(test)]
    fn finish_fixture(mut self, plan: &ReplacePlan) -> Result<PathBuf> {
        self.staging = Some(
            OpenOptions::new()
                .read(true)
                .custom_flags(libc::O_NOFOLLOW | libc::O_CLOEXEC)
                .open(&plan.temp_output_path)?,
        );
        self.finish(plan)
    }

    pub(crate) fn finish(self, plan: &ReplacePlan) -> Result<PathBuf> {
        self.finish_inner(plan).with_context(|| {
            format!(
                "strict replacement failed; staging file {:?} may remain; stop competing writers and inspect it manually before removal",
                plan.temp_output_path
            )
        })
    }

    fn finish_inner(mut self, plan: &ReplacePlan) -> Result<PathBuf> {
        let staging = self
            .staging
            .as_ref()
            .context("strict staging was not exclusively created")?;
        let pinned = staging.metadata()?;
        let mut candidate = OpenOptions::new()
            .read(true)
            .custom_flags(libc::O_NOFOLLOW | libc::O_CLOEXEC)
            .open(&plan.temp_output_path)?;
        let metadata = candidate.metadata()?;
        if metadata.dev() != pinned.dev() || metadata.ino() != pinned.ino() {
            bail!("strict staging identity changed before verification");
        }
        check_filesystem(&candidate)?;
        if !candidate.metadata()?.is_file() {
            bail!("candidate is not a regular file");
        }
        let candidate_id = identity(&candidate.metadata()?);
        let candidate_hash = digest(&mut candidate)?;
        let candidate_inventory = probe(&plan.temp_output_path)?;
        compare_inventory(&self.inventory, &candidate_inventory)?;
        let candidate_decoded = candidate_decode_properties(&plan.temp_output_path)?;
        compare_decoded_audio(
            &self.source_decoded,
            &candidate_decoded,
            &self.inventory,
            &candidate_inventory,
        )?;
        let candidate_payloads = media_payloads(&plan.temp_output_path)?;
        compare_video_timing(
            &self.payloads["video_timing"],
            &candidate_payloads["video_timing"],
            &self.source_decoded,
            &candidate_decoded,
        )?;
        let original_subtitles = self
            .payloads
            .get("audio_subtitle")
            .and_then(Value::as_array)
            .context("missing source media evidence")?;
        let candidate_subtitles = candidate_payloads
            .get("audio_subtitle")
            .and_then(Value::as_array)
            .context("missing candidate media evidence")?;
        if original_subtitles != candidate_subtitles {
            bail!("subtitle packet content, codec parameters or timing changed");
        }
        if identity(&candidate.metadata()?) != candidate_id
            || identity(&fs::symlink_metadata(&plan.temp_output_path)?) != candidate_id
            || digest(&mut candidate)? != candidate_hash
        {
            bail!("candidate changed during verification");
        }
        let candidate_uid = self
            .metadata
            .apply(&candidate)
            .context("preserving candidate filesystem metadata")?;
        if candidate_uid != self.rollback_uid {
            bail!("candidate owner differs from verified rollback owner");
        }
        let candidate_id = identity(&candidate.metadata()?);
        candidate.sync_all().context("syncing candidate")?;
        let source_dir = &self.source_dir;
        source_dir
            .sync_all()
            .context("checking source directory sync")?;
        if plan.final_output_path != plan.input_path {
            absent(&plan.final_output_path)?;
        }
        if identity(&self.source.metadata()?) != self.identity
            || identity(&fs::symlink_metadata(&self.source_path)?) != self.identity
            || digest(&mut self.source)? != self.hash
            || identity(&self.source.metadata()?) != self.identity
            || identity(&fs::symlink_metadata(&self.source_path)?) != self.identity
        {
            bail!("source changed before promotion");
        }
        if identity(&candidate.metadata()?) != candidate_id
            || identity(&fs::symlink_metadata(&plan.temp_output_path)?) != candidate_id
        {
            bail!("candidate changed before promotion");
        }
        if plan.final_output_path == plan.input_path {
            fs::rename(&plan.temp_output_path, &plan.final_output_path)
                .context("promoting guarded replacement")?;
        } else {
            let from = CString::new(plan.temp_output_path.as_os_str().as_bytes())?;
            let to = CString::new(plan.final_output_path.as_os_str().as_bytes())?;
            rename_noreplace(libc::AT_FDCWD, &from, libc::AT_FDCWD, &to)
                .context("promoting guarded replacement without overwrite")?;
            source_dir
                .sync_all()
                .context("syncing promoted replacement")?;
            fs::remove_file(&self.source_path).context("removing replaced original")?;
        }
        source_dir
            .sync_all()
            .context("syncing replacement directory")?;
        Ok(plan.final_output_path.clone())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::servarr::IntegrationKind;
    use tempfile::TempDir;

    fn fixture() -> Option<(TempDir, ReplacePlan, PathBuf)> {
        let base = Path::new(env!("CARGO_MANIFEST_DIR")).join("target");
        fs::create_dir_all(&base).unwrap();
        if check_filesystem(&File::open(&base).unwrap()).is_err() {
            eprintln!("skipping synthetic replacement test on unsupported filesystem");
            return None;
        }
        if Command::new("ffmpeg").arg("-version").output().is_err()
            || Command::new("ffprobe").arg("-version").output().is_err()
        {
            eprintln!("skipping synthetic replacement test: ffmpeg or ffprobe unavailable");
            return None;
        }
        let root = tempfile::Builder::new()
            .prefix("safe-replacement-test-")
            .tempdir_in(base)
            .unwrap();
        let source_dir = root.path().join("library");
        let rollback = root.path().join("rollback");
        fs::create_dir(&source_dir).unwrap();
        fs::create_dir(&rollback).unwrap();
        let input = source_dir.join(if unsafe { rsmpeg::ffi::avformat_version() } == 0x3e0364 {
            "source.mkv"
        } else {
            "source.mp4"
        });
        let output = source_dir.join("output.mp4");
        let temp = crate::staging::path_for(&output, "tmp");
        let backup = source_dir.join("source.mp4.direct-play-nice.bak");
        let status = Command::new("ffmpeg")
            .args([
                "-v",
                "error",
                "-f",
                "lavfi",
                "-i",
                "color=size=64x64:rate=10:duration=1",
                "-f",
                "lavfi",
                "-i",
                "sine=duration=1",
                "-c:v",
                "mpeg4",
                "-c:a",
                "aac",
                "-threads",
                "1",
            ])
            .arg(&input)
            .status()
            .expect("ffmpeg is required for synthetic guard tests");
        assert!(status.success());
        if let Err(err) = FileMetadata::capture(&File::open(&input).unwrap()) {
            eprintln!("skipping synthetic replacement test: metadata unavailable: {err}");
            return None;
        }
        let plan = ReplacePlan {
            kind: IntegrationKind::Sonarr,
            event_type: "Download".into(),
            display_name: None,
            is_upgrade: None,
            input_cstring: CString::new(input.as_os_str().as_bytes()).unwrap(),
            temp_output_cstring: CString::new(temp.as_os_str().as_bytes()).unwrap(),
            input_path: input,
            final_output_path: output,
            temp_output_path: temp,
            backup_path: backup,
        };
        Some((root, plan, rollback))
    }

    fn synthetic_audio_packets(path: &Path) -> Value {
        let output = Command::new("ffprobe")
            .args([
                "-v",
                "error",
                "-fflags",
                "+nofillin+noparse",
                "-select_streams",
                "a:0",
                "-show_packets",
                "-show_data_hash",
                "sha256",
                "-show_entries",
                "packet=pts,dts,duration,size,flags,data_hash",
                "-of",
                "json",
            ])
            .arg(path)
            .output()
            .unwrap();
        assert!(output.status.success());
        let result: Value = serde_json::from_slice(&output.stdout).unwrap();
        assert!(!result["packets"].as_array().unwrap().is_empty());
        result["packets"].clone()
    }

    fn inventory() -> Value {
        serde_json::json!({"streams": [
            {"codec_type": "video", "codec_name": "h264", "disposition": {"default": 1, "forced": 0, "attached_pic": 0}, "start_time": "0", "start_time_exact": [0, 1, 1000], "duration": "1"},
            {"codec_type": "audio", "codec_name": "aac", "channels": 2, "channel_layout": "stereo", "tags": {"language": "eng", "title": "Main"}, "disposition": {"default": 1, "forced": 0, "attached_pic": 0}, "start_time": "0", "duration": "1"},
            {"codec_type": "subtitle", "codec_name": "subrip", "tags": {"language": "eng", "title": "Signs"}, "disposition": {"default": 0, "forced": 1, "attached_pic": 0}, "start_time": "0", "duration": "1"}
        ], "chapters": [], "format": {"format_name": "matroska,webm", "nb_streams": 3, "start_time": "0", "duration": "1", "tags": {"title": "Film"}}})
    }

    #[test]
    fn rename_noreplace_preserves_existing_destination() {
        let root = tempfile::tempdir().unwrap();
        let dir = File::open(root.path()).unwrap();
        let from = CString::new("source").unwrap();
        let to = CString::new("destination").unwrap();
        fs::write(root.path().join("source"), b"source bytes").unwrap();
        fs::write(root.path().join("destination"), b"destination bytes").unwrap();
        let error = rename_noreplace(dir.as_raw_fd(), &from, dir.as_raw_fd(), &to).unwrap_err();
        assert_eq!(error.raw_os_error(), Some(libc::EEXIST));
        assert_eq!(
            fs::read(root.path().join("source")).unwrap(),
            b"source bytes"
        );
        assert_eq!(
            fs::read(root.path().join("destination")).unwrap(),
            b"destination bytes"
        );
        let absent = CString::new("absent").unwrap();
        rename_noreplace(dir.as_raw_fd(), &from, dir.as_raw_fd(), &absent).unwrap();
        assert!(!root.path().join("source").exists());
        assert_eq!(
            fs::read(root.path().join("absent")).unwrap(),
            b"source bytes"
        );
    }

    #[test]
    fn video_start_requires_exact_valid_rational_time() {
        let source = inventory();
        let mut changed = source.clone();
        changed["streams"][0]["start_time_exact"] = serde_json::json!([50, 1, 1000]);
        changed["streams"][0]["start_time"] = "0.050000".into();
        assert!(
            format!("{:#}", compare_inventory(&source, &changed).unwrap_err())
                .contains("video start time changed")
        );
        changed["streams"][0]["start_time_exact"] = serde_json::json!([1, 1, 10000000]);
        changed["streams"][0]["start_time"] = "0.000000".into();
        assert!(
            format!("{:#}", compare_inventory(&source, &changed).unwrap_err())
                .contains("video start time changed")
        );
        let mut fractional = source.clone();
        fractional["streams"][0]["start_time_exact"] = serde_json::json!([1, 1, 3]);
        fractional["streams"][0]["start_time"] = "0.333333".into();
        let mut equivalent = fractional.clone();
        equivalent["streams"][0]["start_time_exact"] = serde_json::json!([2, 1, 6]);
        assert!(compare_inventory(&fractional, &equivalent).is_ok());
        for invalid in [
            serde_json::json!(null),
            serde_json::json!([0, 0, 1]),
            serde_json::json!([0, 1, 0]),
            serde_json::json!([i64::MIN, 1, 1000]),
            serde_json::json!([0, i64::from(i32::MAX) + 1, 1]),
        ] {
            changed["streams"][0]["start_time_exact"] = invalid;
            assert!(compare_inventory(&source, &changed).is_err());
            assert!(compare_inventory(&changed, &changed).is_err());
        }
    }

    #[test]
    fn video_timing_allows_only_bounded_duration_quantization_and_identical_frames() {
        let source = serde_json::json!([{"count": 2, "sha256": "unchanged", "minimum_pts": ["0", "1"], "time_base": [1, 1000], "durations": [41, 41]}, null]);
        let mut candidate = serde_json::json!([{"count": 2, "sha256": "unchanged", "minimum_pts": ["0", "1"], "time_base": [1, 16000], "durations": [672, 656]}, null]);
        let source_decode =
            serde_json::json!([{"video_frames": 2, "video_pts_sha256": "same"}, null]);
        let mut candidate_decode = source_decode.clone();
        compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).unwrap();
        candidate[0]["durations"][0] = 689.into();
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
        candidate[0]["durations"][0] = 0.into();
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
        candidate[0]["durations"][0] = 672.into();
        candidate[0]["durations"][1] = 700.into();
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
        candidate[0]["durations"][1] = 656.into();
        candidate_decode[0]["video_frames"] = 1.into();
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
        candidate_decode[0]["video_frames"] = 3.into();
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
        candidate_decode[0]["video_frames"] = 2.into();
        candidate_decode[0]["video_pts_sha256"] = "shifted frame".into();
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
        candidate_decode[0]["video_pts_sha256"] = "same".into();
        candidate[0]["sha256"] = "shifted timestamp or changed flags".into();
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
        candidate[0]["sha256"] = "unchanged".into();
        candidate[0]["count"] = 1.into();
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
        candidate[0]["count"] = 2.into();
        candidate[0]["time_base"] = serde_json::json!([1, 100]);
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
        candidate[0]["time_base"] = serde_json::json!([1, 16000]);
        candidate[0]["durations"] = serde_json::json!([672]);
        assert!(
            compare_video_timing(&source, &candidate, &source_decode, &candidate_decode).is_err()
        );
    }

    #[test]
    fn decoded_audio_properties_require_matching_channels_and_duration() {
        let source = inventory();
        let input = serde_json::json!([null, {"channels": 2, "sample_rate": 48000, "samples": 96000, "start_ns": "0", "end_ns": "2000000000"}, null]);
        let mut output = serde_json::json!([null, {"channels": 2, "sample_rate": 44100, "samples": 88200, "start_ns": "0", "end_ns": "2000000000"}, null]);
        compare_decoded_audio(&input, &output, &source, &source).unwrap();
        output[1]["samples"] = 92610.into();
        compare_decoded_audio(&input, &output, &source, &source).unwrap();
        output[1]["samples"] = 92611.into();
        assert!(format!(
            "{:#}",
            compare_decoded_audio(&input, &output, &source, &source).unwrap_err()
        )
        .contains("duration changed"));
        output[1]["samples"] = 88200.into();
        output[1]["channels"] = 1.into();
        assert!(compare_decoded_audio(&input, &output, &source, &source).is_err());
        output[1] = Value::Null;
        assert!(compare_decoded_audio(&input, &output, &source, &source).is_err());
        let mut mismatched = source.clone();
        mismatched["streams"][1]["tags"]["language"] = "deu".into();
        assert!(compare_inventory(&source, &mismatched).is_err());
        let mut mismatched = source.clone();
        mismatched["streams"][1]["channels"] = 1.into();
        assert!(compare_inventory(&source, &mismatched).is_err());
        let mut mismatched = source.clone();
        mismatched["streams"].as_array_mut().unwrap().remove(1);
        mismatched["format"]["nb_streams"] = 2.into();
        assert!(compare_inventory(&source, &mismatched).is_err());
    }

    #[test]
    fn inventory_rejects_track_loss_duplicates_and_changed_dispositions() {
        let source = inventory();
        assert!(compare_inventory(&source, &source).is_ok());
        let mut changed_title = source.clone();
        changed_title["format"]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("title");
        assert!(compare_inventory(&source, &changed_title).is_err());
        let mut with_comment = source.clone();
        with_comment["streams"][1]["tags"]["comment"] = "descriptive metadata".into();
        assert!(compare_inventory(&with_comment, &source).is_err());
        let mut with_color = source.clone();
        with_color["streams"][0]["color_transfer"] = "smpte2084".into();
        assert!(compare_inventory(&with_color, &source).is_err());
        let mut tagged_duration = source.clone();
        tagged_duration["streams"][0]
            .as_object_mut()
            .unwrap()
            .remove("duration");
        tagged_duration["streams"][0]["tags"] =
            serde_json::json!({"DURATION": "00:00:01.000000000"});
        assert!(compare_inventory(&tagged_duration, &source).is_ok());
        tagged_duration["streams"][0]["tags"]["DURATION"] = "not a time".into();
        assert!(compare_inventory(&tagged_duration, &source).is_err());
        let mut missing = source.clone();
        missing["streams"].as_array_mut().unwrap().pop();
        missing["format"]["nb_streams"] = 2.into();
        assert!(compare_inventory(&source, &missing).is_err());
        let mut duplicate = source.clone();
        duplicate["streams"]
            .as_array_mut()
            .unwrap()
            .push(source["streams"][1].clone());
        duplicate["format"]["nb_streams"] = 4.into();
        assert!(compare_inventory(&duplicate, &duplicate).is_err());
        let mut disposition = source.clone();
        disposition["streams"][2]["disposition"]["forced"] = 0.into();
        assert!(compare_inventory(&source, &disposition).is_err());
        let mut reordered = source.clone();
        reordered["streams"].as_array_mut().unwrap().swap(1, 2);
        assert!(
            format!("{:#}", compare_inventory(&source, &reordered).unwrap_err())
                .contains("must retain their positions")
        );
        let mut chapters = source.clone();
        chapters["chapters"] = serde_json::json!([{ "start_time": "0", "end_time": "1", "tags": {"title": "Chapter"}}]);
        assert!(compare_inventory(&source, &chapters).is_err());
        let mut bitmap = source.clone();
        bitmap["streams"][2]["codec_name"] = "hdmv_pgs_subtitle".into();
        assert!(compare_inventory(&bitmap, &bitmap).is_err());
        let mut attachment = source.clone();
        attachment["streams"][2]["codec_type"] = "attachment".into();
        assert!(compare_inventory(&attachment, &attachment).is_err());
    }

    #[test]
    fn mov_source_name_reader_must_be_audited() {
        let mut source = inventory();
        assert!(verify_source_name_visibility(&source, 0x3e0364).is_ok());
        source["format"]["format_name"] = "mov,mp4,m4a,3gp,3g2,mj2".into();
        assert!(verify_source_name_visibility(&source, 0x3e0364).is_err());
        assert!(verify_source_name_visibility(&source, 0x3e0c66).is_ok());
        assert!(verify_source_name_visibility(&source, 0x3e0c67).is_err());
        source["format"]
            .as_object_mut()
            .unwrap()
            .remove("format_name");
        assert!(verify_source_name_visibility(&source, 0x3e0c66).is_err());
    }

    #[test]
    fn mkvmerge_statistics_are_narrowly_derived() {
        let mut source = inventory();
        let candidate = source.clone();
        for index in [0, 1] {
            if source["streams"][index].get("tags").is_none() {
                source["streams"][index]["tags"] = serde_json::json!({});
            }
            let tags = source["streams"][index]["tags"].as_object_mut().unwrap();
            tags.insert("DURATION".into(), "00:00:01.000000000".into());
            for suffix in ["", "-eng"] {
                for (key, value) in [
                    ("BPS", "4929727"),
                    ("NUMBER_OF_FRAMES", "35564"),
                    ("NUMBER_OF_BYTES", "914042301"),
                    (
                        "_STATISTICS_TAGS",
                        "BPS DURATION NUMBER_OF_FRAMES NUMBER_OF_BYTES",
                    ),
                    (
                        "_STATISTICS_WRITING_APP",
                        "mkvmerge v9.2.0 ('Photograph') 64bit",
                    ),
                    ("_STATISTICS_WRITING_DATE_UTC", "2018-04-17 22:19:11"),
                ] {
                    tags.insert(format!("{key}{suffix}"), value.into());
                }
            }
            tags.insert("DURATION-eng".into(), "00:00:01.000000000".into());
        }
        compare_inventory(&source, &candidate).unwrap();
        let mut changed = candidate.clone();
        changed["streams"][0]["tags"]["BPS"] = "1".into();
        compare_inventory(&source, &changed).unwrap();
        let mut unknown = source.clone();
        unknown["streams"][0]["tags"]["BPS-fra"] = "123".into();
        assert!(compare_inventory(&unknown, &candidate).is_err());
        let mut wrong_marker = source.clone();
        wrong_marker["streams"][0]["tags"]["_STATISTICS_TAGS"] = "BPS TITLE".into();
        assert!(compare_inventory(&wrong_marker, &candidate).is_err());
        let mut bad_duration = source.clone();
        bad_duration["streams"][0]["tags"]["DURATION-eng"] = "00:00:02.000000000".into();
        assert!(compare_inventory(&bad_duration, &candidate).is_err());
        let mut non_matroska = source.clone();
        non_matroska["format"]["format_name"] = "mov,mp4,m4a,3gp,3g2,mj2".into();
        assert!(compare_inventory(&non_matroska, &candidate).is_err());
        for key in ["title", "language", "name"] {
            let mut substantive = source.clone();
            substantive["streams"][1]["tags"][key] = "changed".into();
            assert!(
                compare_inventory(&substantive, &candidate).is_err(),
                "{key}"
            );
        }
        let mut flags = candidate.clone();
        flags["streams"][1]["disposition"]["forced"] = 1.into();
        assert!(compare_inventory(&source, &flags).is_err());
    }

    #[test]
    fn creation_time_and_audio_name_remain_required() {
        let mut source = inventory();
        source["format"]["tags"]["creation_time"] = "2018-04-17T22:19:11.000000Z".into();
        source["streams"][1]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("title");
        source["streams"][1]["tags"]["name"] = "VF".into();
        source["streams"][1]["tags"]["handler_name"] = "SoundHandler".into();
        let mut output = source.clone();
        output["format"]["format_name"] = "mov,mp4,m4a,3gp,3g2,mj2".into();
        output["format"]["tags"]["major_brand"] = "isom".into();
        compare_inventory(&source, &output).unwrap();
        let mut changed = output.clone();
        changed["format"]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("creation_time");
        assert!(
            format!("{:#}", compare_inventory(&source, &changed).unwrap_err())
                .contains("creation_time")
        );
        changed["format"]["tags"]["creation_time"] = "2018-04-17T22:19:12.000000Z".into();
        assert!(
            format!("{:#}", compare_inventory(&source, &changed).unwrap_err())
                .contains("creation_time")
        );
        let mut changed = output.clone();
        changed["streams"][1]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("name");
        assert!(
            format!("{:#}", compare_inventory(&source, &changed).unwrap_err()).contains("name")
        );
        changed["streams"][1]["tags"]["name"] = "Other".into();
        assert!(
            format!("{:#}", compare_inventory(&source, &changed).unwrap_err()).contains("name")
        );
        let mut changed = output.clone();
        changed["streams"][1]["disposition"]["forced"] = 1.into();
        assert!(compare_inventory(&source, &changed).is_err());
        let mut stats_source = source.clone();
        stats_source["streams"][0]["tags"]["BPS"] = "4929727".into();
        assert!(format!(
            "{:#}",
            compare_inventory(&stats_source, &output).unwrap_err()
        )
        .contains("bps"));
    }

    #[test]
    fn mp4_audio_name_matches_exact_title_only_with_other_metadata_intact() {
        let mut source = inventory();
        source["streams"][1]["tags"]["handler_name"] = "Main handler".into();
        source["streams"][1]["tags"]["comment"] = "descriptive comment".into();
        source["streams"][1]["tags"]["title"] = "Muzyka żółć".into();
        let mut candidate = source.clone();
        candidate["format"]["format_name"] = "mov,mp4,m4a,3gp,3g2,mj2".into();
        candidate["format"]["tags"]["major_brand"] = "isom".into();
        candidate["streams"][1]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("title");
        candidate["streams"][1]["tags"]["name"] = "Muzyka żółć".into();
        assert!(compare_inventory(&source, &candidate).is_ok());
        // An existing name without a title must still match itself normally.
        assert!(compare_inventory(&candidate, &candidate).is_ok());
        // A name that could match both an untitled and a titled source is ambiguous.
        let mut ambiguous = candidate.clone();
        let mut titled = ambiguous["streams"][1].clone();
        titled["tags"]["title"] = "Muzyka żółć".into();
        ambiguous["streams"].as_array_mut().unwrap().push(titled);
        ambiguous["format"]["nb_streams"] = 4.into();
        let error = compare_inventory(&ambiguous, &ambiguous).unwrap_err();
        assert!(format!("{error:#}").contains("ambiguous MP4 audio name mapping"));
        // Similar tracks cannot exchange their titles and still be called the same track.
        let mut two_sources = source.clone();
        let mut second_audio = two_sources["streams"][1].clone();
        second_audio["tags"]["title"] = "Commentary".into();
        two_sources["streams"]
            .as_array_mut()
            .unwrap()
            .push(second_audio);
        two_sources["format"]["nb_streams"] = 4.into();
        let mut swapped = two_sources.clone();
        swapped["format"]["format_name"] = "mov,mp4,m4a,3gp,3g2,mj2".into();
        swapped["format"]["tags"]["major_brand"] = "isom".into();
        swapped["streams"][1]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("title");
        swapped["streams"][1]["tags"]["name"] = "Commentary".into();
        swapped["streams"][3]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("title");
        swapped["streams"][3]["tags"]["name"] = "Muzyka żółć".into();
        let error = compare_inventory(&two_sources, &swapped).unwrap_err();
        assert!(format!("{error:#}").contains("same stream position"));
        let mut both_equal = candidate.clone();
        both_equal["streams"][1]["tags"]["title"] = "Muzyka żółć".into();
        assert!(compare_inventory(&source, &both_equal).is_ok());
        let mut absent_handler_source = source.clone();
        absent_handler_source["streams"][1]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("handler_name");
        assert!(compare_inventory(&absent_handler_source, &candidate).is_err());
        let mut absent_handler_candidate = candidate.clone();
        absent_handler_candidate["streams"][1]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("handler_name");
        assert!(compare_inventory(&absent_handler_source, &absent_handler_candidate).is_ok());
        let mut source_with_other_name = source.clone();
        source_with_other_name["streams"][1]["tags"]["name"] = "Original independent name".into();
        assert!(compare_inventory(&source_with_other_name, &candidate).is_err());
        let mut empty_source = source.clone();
        empty_source["streams"][1]["tags"]["title"] = "".into();
        let mut empty_candidate = candidate.clone();
        empty_candidate["streams"][1]["tags"]["name"] = "".into();
        assert!(compare_inventory(&empty_source, &empty_candidate).is_err());
        let mut changed = candidate.clone();
        changed["streams"][1]["tags"]["name"] = "Muzyka ZOLC".into();
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["streams"][1]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("name");
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["streams"][1]["tags"]["title"] = "Muzyka żółć".into();
        changed["streams"][1]["tags"]["name"] = "Different".into();
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["streams"][1]["tags"]["handler_name"] = "Other handler".into();
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["streams"][1]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("handler_name");
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["streams"][1]["tags"]["comment"] = "different comment".into();
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["streams"][1]["tags"]["name"] = "Muzyka z\u{307}o\u{301}łc\u{301}".into();
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["format"]["tags"]["major_brand"] = "qt  ".into();
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["format"]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("major_brand");
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["streams"][0]["tags"] = serde_json::json!({"name": "Video title"});
        let mut video_source = source.clone();
        video_source["streams"][0]["tags"] = serde_json::json!({"title": "Video title"});
        assert!(compare_inventory(&video_source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["streams"][2]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("title");
        changed["streams"][2]["tags"]["name"] = "Signs".into();
        assert!(compare_inventory(&source, &changed).is_err());
        let mut changed = candidate.clone();
        changed["streams"][1]["tags"]["TITLE"] = "Muzyka żółć".into();
        changed["streams"][1]["tags"]["title"] = "Muzyka żółć".into();
        assert!(compare_inventory(&source, &changed).is_err());
    }

    #[test]
    fn track_title_and_handler_are_not_interchangeable() {
        let mut source = inventory();
        source["streams"][1]["tags"]["handler_name"] = "Audio handler".into();
        assert!(compare_inventory(&source, &source).is_ok());
        let mut name_only = source.clone();
        name_only["streams"][1]["tags"]["name"] = "Main".into();
        name_only["streams"][1]["tags"]
            .as_object_mut()
            .unwrap()
            .remove("title");
        assert!(compare_inventory(&source, &name_only).is_err());
        let mut different_title = source.clone();
        different_title["streams"][1]["tags"]["title"] = "Other".into();
        assert!(compare_inventory(&source, &different_title).is_err());
        let mut different_handler = source.clone();
        different_handler["streams"][1]["tags"]["handler_name"] = "Other handler".into();
        assert!(compare_inventory(&source, &different_handler).is_err());
    }

    #[test]
    fn inherited_descriptors_do_not_extend_guard_locks() {
        struct ForkHolder {
            pid: libc::pid_t,
            release: Option<File>,
        }
        impl Drop for ForkHolder {
            fn drop(&mut self) {
                drop(self.release.take());
                let mut status = 0;
                while unsafe { libc::waitpid(self.pid, &mut status, 0) } < 0 {
                    if std::io::Error::last_os_error().kind() != std::io::ErrorKind::Interrupted {
                        break;
                    }
                }
            }
        }
        fn pipe() -> (File, File) {
            let mut fds = [-1; 2];
            assert_eq!(unsafe { libc::pipe2(fds.as_mut_ptr(), libc::O_CLOEXEC) }, 0);
            unsafe { (File::from_raw_fd(fds[0]), File::from_raw_fd(fds[1])) }
        }
        fn fork_holder() -> ForkHolder {
            let (mut ready_read, ready_write) = pipe();
            let (release_read, release_write) = pipe();
            let pid = unsafe { libc::fork() };
            assert!(pid >= 0, "fork failed: {}", std::io::Error::last_os_error());
            if pid == 0 {
                // Only async-signal-safe libc operations are allowed after fork.
                unsafe {
                    libc::close(ready_read.as_raw_fd());
                    libc::close(release_write.as_raw_fd());
                    let byte = [1u8];
                    if libc::write(ready_write.as_raw_fd(), byte.as_ptr().cast(), 1) != 1 {
                        libc::_exit(1);
                    }
                    let mut byte = [0u8];
                    libc::read(release_read.as_raw_fd(), byte.as_mut_ptr().cast(), 1);
                    libc::_exit(0);
                }
            }
            drop(ready_write);
            drop(release_read);
            let holder = ForkHolder {
                pid,
                release: Some(release_write),
            };
            let mut ready = [0u8];
            ready_read.read_exact(&mut ready).unwrap();
            assert_eq!(ready, [1]);
            holder
        }

        for mode in ["drop", "failed_finish", "successful_finish"] {
            let Some((root, mut plan, rollback)) = fixture() else {
                return;
            };
            if mode == "successful_finish" {
                plan.final_output_path = plan.input_path.clone();
            }
            let original = fs::read(&plan.input_path).unwrap();
            let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
            for fd in [guard.source.as_raw_fd(), guard.source_dir.as_raw_fd()] {
                assert_ne!(
                    unsafe { libc::fcntl(fd, libc::F_GETFD) } & libc::FD_CLOEXEC,
                    0
                );
            }
            let source_contender = File::open(&plan.input_path).unwrap();
            let dir_contender = File::open(plan.input_path.parent().unwrap()).unwrap();
            assert_eq!(
                FileExt::try_lock_exclusive(&source_contender)
                    .unwrap_err()
                    .kind(),
                std::io::ErrorKind::WouldBlock
            );
            assert_eq!(
                FileExt::try_lock_exclusive(&dir_contender)
                    .unwrap_err()
                    .kind(),
                std::io::ErrorKind::WouldBlock
            );
            let holder = fork_holder();
            assert_eq!(
                FileExt::try_lock_exclusive(&source_contender)
                    .unwrap_err()
                    .kind(),
                std::io::ErrorKind::WouldBlock
            );
            assert_eq!(
                FileExt::try_lock_exclusive(&dir_contender)
                    .unwrap_err()
                    .kind(),
                std::io::ErrorKind::WouldBlock
            );
            match mode {
                "drop" => drop(guard),
                "failed_finish" => {
                    fs::write(&plan.temp_output_path, b"invalid synthetic media").unwrap();
                    assert!(guard.finish_fixture(&plan).is_err());
                    assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                }
                "successful_finish" => {
                    fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
                    guard.finish_fixture(&plan).unwrap();
                    assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                }
                _ => unreachable!(),
            }
            let mut status = 0;
            assert_eq!(
                unsafe { libc::waitpid(holder.pid, &mut status, libc::WNOHANG) },
                0
            );
            FileExt::try_lock_exclusive(&source_contender)
                .expect("source lock must not survive guard");
            FileExt::try_lock_exclusive(&dir_contender)
                .expect("directory lock must not survive guard");
            FileExt::unlock(&source_contender).unwrap();
            FileExt::unlock(&dir_contender).unwrap();
            if mode != "successful_finish" {
                if mode == "failed_finish" {
                    fs::remove_file(&plan.temp_output_path).unwrap();
                }
                let next = Guard::start_under(&plan, &rollback, root.path())
                    .expect("a new guard must acquire both locks while the child remains alive");
                drop(next);
            }
            drop(holder);
        }
    }

    #[test]
    fn early_locked_file_drop_releases_lock_with_duplicated_descriptor() {
        let Some((root, plan, _)) = fixture() else {
            return;
        };
        for path in [
            plan.input_path.as_path(),
            root.path().join("library").as_path(),
        ] {
            let locked = LockedFile::try_exclusive(File::open(path).unwrap()).unwrap();
            let duplicate = locked.0.try_clone().unwrap();
            let contender = File::open(path).unwrap();
            assert_eq!(
                FileExt::try_lock_exclusive(&contender).unwrap_err().kind(),
                std::io::ErrorKind::WouldBlock
            );
            drop(locked);
            FileExt::try_lock_exclusive(&contender)
                .expect("early error must release inherited lock");
            FileExt::unlock(&contender).unwrap();
            drop(duplicate);
        }
    }

    #[test]
    fn synthesized_video_start_cannot_hide_packet_pts_changes() {
        for case in ["identical", "minimum_shift", "later_shift", "dropped_frame"] {
            let Some((root, mut plan, rollback)) = fixture() else {
                return;
            };
            let source = root.path().join("source.mkv");
            let candidate = root.path().join("candidate.mkv");
            let make = |output: &Path, filter: &str| {
                assert!(Command::new("ffmpeg")
                    .args([
                        "-v",
                        "error",
                        "-f",
                        "lavfi",
                        "-i",
                        "color=size=64x64:rate=10:duration=1",
                        "-f",
                        "lavfi",
                        "-i",
                        "sine=frequency=400:duration=15",
                        "-map",
                        "0:v",
                        "-map",
                        "1:a",
                        "-vf",
                        filter,
                        "-af",
                        "asetpts=PTS+1024/SR/TB",
                        "-fps_mode",
                        "passthrough",
                        "-c:v",
                        "mpeg4",
                        "-c:a",
                        "aac",
                        "-threads",
                        "1",
                    ])
                    .arg(output)
                    .status()
                    .unwrap()
                    .success());
            };
            make(&source, "setpts=PTS+6/TB");
            match case {
                "identical" => {
                    fs::copy(&source, &candidate).unwrap();
                }
                "minimum_shift" => make(&candidate, "setpts=PTS+12/TB"),
                "later_shift" => make(&candidate, r"setpts=PTS+6/TB+if(gte(N\,5)\,0.1/TB\,0)"),
                "dropped_frame" => make(&candidate, r"select=not(eq(n\,5)),setpts=PTS+6/TB"),
                _ => unreachable!(),
            }
            let src_inventory = probe(&source).unwrap();
            let dst_inventory = probe(&candidate).unwrap();
            assert_eq!(
                src_inventory["streams"][0]["start_time_exact"],
                dst_inventory["streams"][0]["start_time_exact"]
            );
            let (reported_num, reported_den) =
                exact_video_start(&src_inventory["streams"][0]).unwrap();
            assert_ne!(
                reported_num,
                6 * reported_den,
                "stream start must not expose the first video PTS"
            );
            compare_inventory(&src_inventory, &dst_inventory)
                .expect("stream inventory cannot detect packet PTS shift");
            let src = media_payloads(&source).unwrap();
            let dst = media_payloads(&candidate).unwrap();
            assert_eq!(src["audio_subtitle"], dst["audio_subtitle"]);
            assert_eq!(
                synthetic_audio_packets(&source),
                synthetic_audio_packets(&candidate)
            );
            assert_eq!(
                src["video_timing"][0]["minimum_pts"],
                serde_json::json!(["6", "1"])
            );
            if case == "minimum_shift" {
                assert_eq!(
                    dst["video_timing"][0]["minimum_pts"],
                    serde_json::json!(["12", "1"])
                );
            } else {
                assert_eq!(
                    dst["video_timing"][0]["minimum_pts"],
                    serde_json::json!(["6", "1"])
                );
            }
            if case == "dropped_frame" {
                assert_eq!(src["video_timing"][0]["count"], 10);
                assert_eq!(dst["video_timing"][0]["count"], 9);
            }
            if case == "identical" {
                assert_eq!(src["video_timing"], dst["video_timing"]);
            } else {
                assert_ne!(src["video_timing"], dst["video_timing"]);
            }
            decode_video_and_audio(&candidate).expect("candidate remains fully decodable");
            fs::copy(&source, &plan.input_path).unwrap();
            let original = fs::read(&plan.input_path).unwrap();
            plan.final_output_path = plan.input_path.with_file_name("output.mkv");
            plan.temp_output_path = crate::staging::path_for(&plan.final_output_path, "tmp");
            let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
            fs::copy(&candidate, &plan.temp_output_path).unwrap();
            if case == "identical" {
                guard
                    .finish_fixture(&plan)
                    .expect("identical packet timestamps");
                assert_eq!(fs::read(&plan.final_output_path).unwrap(), original);
                assert!(!plan.input_path.exists());
            } else {
                let error = guard.finish_fixture(&plan).unwrap_err();
                assert!(
                    format!("{error:#}").contains("video packet presentation timing changed"),
                    "{case}: {error:#}"
                );
                assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                assert!(!plan.final_output_path.exists());
                assert_eq!(
                    fs::read(&plan.temp_output_path).unwrap(),
                    fs::read(&candidate).unwrap()
                );
            }
            let retained = fs::read_dir(&rollback)
                .unwrap()
                .map(|entry| entry.unwrap().path())
                .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
                .unwrap();
            assert_eq!(fs::read(retained).unwrap(), original);
        }
    }

    #[test]
    fn video_start_shift_is_held_with_unchanged_audio_packets() {
        if unsafe { rsmpeg::ffi::avformat_version() } == 0x3e0364 {
            eprintln!("skipping MP4-specific timeline fixture: 8.0 holds all MOV sources");
            return;
        }
        fn find(data: &[u8], start: usize, end: usize, path: &[[u8; 4]]) -> Option<Vec<usize>> {
            let mut pos = start;
            while pos + 8 <= end {
                let size = u32::from_be_bytes(data[pos..pos + 4].try_into().unwrap()) as usize;
                assert!(size >= 8 && pos + size <= end);
                if data[pos + 4..pos + 8] == path[0] {
                    if path.len() == 1 {
                        return Some(vec![pos]);
                    }
                    if let Some(mut found) = find(data, pos + 8, pos + size, &path[1..]) {
                        found.insert(0, pos);
                        return Some(found);
                    }
                }
                pos += size;
            }
            None
        }
        for shifted in [false, true] {
            let Some((root, plan, rollback)) = fixture() else {
                return;
            };
            let source = &plan.input_path;
            let candidate = root.path().join("candidate.mp4");
            let original = fs::read(source).unwrap();
            let mut bytes = original.clone();
            if shifted {
                let ancestors = find(
                    &bytes,
                    0,
                    bytes.len(),
                    &[*b"moov", *b"trak", *b"edts", *b"elst"],
                )
                .unwrap();
                let mdat = find(&bytes, 0, bytes.len(), &[*b"mdat"]).unwrap()[0];
                assert!(mdat < ancestors[0], "fixture must put mdat before moov");
                let moov = ancestors[0];
                let moov_size =
                    u32::from_be_bytes(bytes[moov..moov + 4].try_into().unwrap()) as usize;
                let mvhd = find(&bytes, moov + 8, moov + moov_size, &[*b"mvhd"]).unwrap()[0];
                let elst = *ancestors.last().unwrap();
                assert_eq!(bytes[mvhd + 8], 0);
                assert_eq!(bytes[elst + 8], 0);
                assert_eq!(
                    u32::from_be_bytes(bytes[elst + 12..elst + 16].try_into().unwrap()),
                    1
                );
                let timescale = u32::from_be_bytes(bytes[mvhd + 20..mvhd + 24].try_into().unwrap());
                assert!(timescale > 0 && timescale % 20 == 0);
                bytes[elst + 12..elst + 16].copy_from_slice(&2u32.to_be_bytes());
                for offset in ancestors {
                    let size = u32::from_be_bytes(bytes[offset..offset + 4].try_into().unwrap());
                    bytes[offset..offset + 4].copy_from_slice(&(size + 12).to_be_bytes());
                }
                let mut empty_edit = Vec::new();
                empty_edit.extend((timescale / 20).to_be_bytes());
                empty_edit.extend((-1i32).to_be_bytes());
                empty_edit.extend([0, 1, 0, 0]);
                bytes.splice(elst + 16..elst + 16, empty_edit);
            }
            fs::write(&candidate, bytes).unwrap();
            let src = probe(source).unwrap();
            let dst = probe(&candidate).unwrap();
            assert_eq!(
                audio_subtitle_payloads(source).unwrap(),
                audio_subtitle_payloads(&candidate).unwrap()
            );
            assert_eq!(
                synthetic_audio_packets(source),
                synthetic_audio_packets(&candidate)
            );
            let (src_num, src_den) = exact_video_start(&src["streams"][0]).unwrap();
            let (dst_num, dst_den) = exact_video_start(&dst["streams"][0]).unwrap();
            if shifted {
                assert_eq!(
                    (dst_num * src_den - src_num * dst_den) * 20,
                    src_den * dst_den,
                    "fixture must shift only video start by exactly 50 ms"
                );
                let mut old_tolerance = dst.clone();
                old_tolerance["streams"][0]["start_time_exact"] =
                    src["streams"][0]["start_time_exact"].clone();
                compare_inventory(&src, &old_tolerance)
                    .expect("fixture otherwise fits the old 100 ms tolerance");
                assert!(format!("{:#}", compare_inventory(&src, &dst).unwrap_err())
                    .contains("video start time changed"));
            } else {
                assert!(compare_inventory(&src, &dst).is_ok());
            }
            let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
            fs::copy(&candidate, &plan.temp_output_path).unwrap();
            if shifted {
                let error = guard.finish_fixture(&plan).unwrap_err();
                assert!(format!("{error:#}").contains("video start time changed"));
                assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                assert!(!plan.final_output_path.exists());
                assert_eq!(
                    fs::read(&plan.temp_output_path).unwrap(),
                    fs::read(&candidate).unwrap()
                );
            } else {
                guard
                    .finish_fixture(&plan)
                    .expect("unchanged start and audio");
                assert_eq!(fs::read(&plan.final_output_path).unwrap(), original);
                assert!(!plan.input_path.exists());
            }
            let retained = fs::read_dir(&rollback)
                .unwrap()
                .map(|entry| entry.unwrap().path())
                .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
                .unwrap();
            assert_eq!(fs::read(retained).unwrap(), original);
        }
    }

    #[test]
    fn audio_reencode_is_allowed_but_subtitle_changes_are_held() {
        for case in [
            "identical",
            "audio",
            "cue",
            "timing",
            "title",
            "forced",
            "channels",
            "language",
            "count",
            "duration",
        ] {
            let Some((root, mut plan, rollback)) = fixture() else {
                return;
            };
            let make = |output: &Path,
                        tone: u32,
                        cue: &str,
                        title: &str,
                        forced: bool,
                        shifted: bool,
                        variant: &str| {
                let subtitle = root.path().join(format!("{tone}-{title}-{forced}.srt"));
                fs::write(
                    &subtitle,
                    format!(
                        "1\n{}\n{cue}\n",
                        if shifted {
                            "00:00:00,150 --> 00:00:01,050"
                        } else {
                            "00:00:00,100 --> 00:00:01,000"
                        }
                    ),
                )
                .unwrap();
                let mut command = Command::new("ffmpeg");
                command
                    .args([
                        "-v",
                        "error",
                        "-f",
                        "lavfi",
                        "-i",
                        "color=size=64x64:rate=10:duration=2",
                        "-f",
                        "lavfi",
                        "-i",
                        &format!(
                            "sine=frequency={tone}:duration={}",
                            if variant == "duration" { "1.5" } else { "2" }
                        ),
                        "-i",
                    ])
                    .arg(&subtitle)
                    .args([
                        "-map",
                        "0:v",
                        "-map",
                        "1:a",
                        "-map",
                        "2:s",
                        "-c:v",
                        "mpeg4",
                        "-c:a",
                        "aac",
                        "-b:a",
                        "96k",
                        "-c:s",
                        "srt",
                        "-threads",
                        "1",
                        "-metadata:s:a:0",
                        if variant == "language" {
                            "language=deu"
                        } else {
                            "language=eng"
                        },
                        "-metadata:s:a:0",
                        "title=Main audio",
                        "-metadata:s:s:0",
                        "language=eng",
                        "-metadata:s:s:0",
                    ])
                    .arg(format!("title={title}"))
                    .args(["-disposition:s:0", if forced { "forced" } else { "0" }]);
                if variant == "channels" {
                    command.args(["-ac", "2"]);
                }
                if variant == "count" {
                    command.args([
                        "-map",
                        "1:a",
                        "-metadata:s:a:1",
                        "language=deu",
                        "-metadata:s:a:1",
                        "title=Second audio",
                    ]);
                }
                assert!(command.arg(output).status().unwrap().success());
            };
            let source = root.path().join("source.mkv");
            let candidate = root.path().join("candidate.mkv");
            make(&source, 400, "Alpha cue", "Signs", true, false, "source");
            if case == "identical" {
                fs::copy(&source, &candidate).unwrap();
            } else {
                make(
                    &candidate,
                    if case == "audio" { 800 } else { 400 },
                    if case == "cue" {
                        "Omega cue"
                    } else {
                        "Alpha cue"
                    },
                    if case == "title" { "Other" } else { "Signs" },
                    case != "forced",
                    case == "timing",
                    case,
                );
            }
            let source_inventory = probe(&source).unwrap();
            let candidate_inventory = probe(&candidate).unwrap();
            if matches!(case, "identical" | "audio" | "cue" | "timing") {
                compare_inventory(&source_inventory, &candidate_inventory)
                    .expect("matching track inventory");
                decode_video_and_audio(&candidate).expect("changed payload remains decodable");
                let source_payload = audio_subtitle_payloads(&source).unwrap();
                let candidate_payload = audio_subtitle_payloads(&candidate).unwrap();
                match case {
                    "identical" => assert_eq!(source_payload, candidate_payload),
                    "audio" => {
                        assert_ne!(
                            synthetic_audio_packets(&source),
                            synthetic_audio_packets(&candidate)
                        );
                        assert!(source_payload[1].is_null());
                        assert_eq!(source_payload[1], candidate_payload[1]);
                        assert_eq!(source_payload[2], candidate_payload[2]);
                    }
                    "cue" | "timing" => {
                        assert_eq!(source_payload[1], candidate_payload[1]);
                        assert_ne!(source_payload[2], candidate_payload[2]);
                    }
                    _ => unreachable!(),
                }
            } else {
                let error = compare_inventory(&source_inventory, &candidate_inventory).unwrap_err();
                let expected = match case {
                    "count" => "stream count changed",
                    "duration" => "duration changed",
                    _ => "media stream metadata",
                };
                assert!(format!("{error:#}").contains(expected), "{case}: {error:#}");
            }
            fs::copy(&source, &plan.input_path).unwrap();
            let original = fs::read(&plan.input_path).unwrap();
            plan.final_output_path = plan.input_path.with_file_name("output.mkv");
            plan.temp_output_path = crate::staging::path_for(&plan.final_output_path, "tmp");
            let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
            fs::copy(&candidate, &plan.temp_output_path).unwrap();
            if matches!(case, "identical" | "audio") {
                guard
                    .finish_fixture(&plan)
                    .expect("compatible audio with identical subtitle streams");
                assert!(!plan.input_path.exists());
                assert_eq!(
                    fs::read(&plan.final_output_path).unwrap(),
                    fs::read(&candidate).unwrap()
                );
            } else {
                let error = guard.finish_fixture(&plan).unwrap_err();
                if matches!(case, "cue" | "timing") {
                    assert!(
                        format!("{error:#}").contains("subtitle packet content"),
                        "{case}: {error:#}"
                    );
                } else {
                    let expected = match case {
                        "count" => "stream count changed",
                        "duration" => "duration changed",
                        _ => "media stream metadata",
                    };
                    assert!(format!("{error:#}").contains(expected), "{case}: {error:#}");
                }
                assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                assert_eq!(
                    fs::read(&plan.temp_output_path).unwrap(),
                    fs::read(&candidate).unwrap()
                );
                assert!(!plan.final_output_path.exists());
            }
            let retained = fs::read_dir(&rollback)
                .unwrap()
                .map(|entry| entry.unwrap().path())
                .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
                .unwrap();
            assert_eq!(fs::read(retained).unwrap(), original);
        }
    }

    #[test]
    fn middle_audio_packet_timestamp_shift_is_held() {
        let Some((root, mut plan, rollback)) = fixture() else {
            return;
        };
        let source = root.path().join("timeline.mkv");
        assert!(Command::new("ffmpeg")
            .args([
                "-v",
                "error",
                "-f",
                "lavfi",
                "-i",
                "color=size=64x64:rate=10:duration=5",
                "-f",
                "lavfi",
                "-i",
                "sine=sample_rate=44100:duration=5",
                "-c:v",
                "mpeg4",
                "-c:a",
                "aac",
                "-threads",
                "1",
            ])
            .arg(&source)
            .status()
            .unwrap()
            .success());
        let packet_list = |path: &Path| -> Vec<Value> {
            let output = Command::new("ffprobe")
                .args([
                    "-v",
                    "error",
                    "-select_streams",
                    "a:0",
                    "-show_packets",
                    "-show_entries",
                    "packet=pts,pos,size",
                    "-of",
                    "json",
                ])
                .arg(path)
                .output()
                .unwrap();
            assert!(output.status.success());
            serde_json::from_slice::<Value>(&output.stdout).unwrap()["packets"]
                .as_array()
                .unwrap()
                .clone()
        };
        let original_packets = packet_list(&source);
        let index = original_packets
            .iter()
            .position(|p| p["pts"].as_i64() == Some(2299))
            .unwrap();
        let offset: usize = original_packets[index]["pos"]
            .as_str()
            .unwrap()
            .parse()
            .unwrap();
        let mut data = fs::read(&source).unwrap();
        // ffprobe's Matroska packet position is the SimpleBlock track-number byte.
        assert_eq!(data[offset], 0x82);
        let relative = i16::from_be_bytes([data[offset + 1], data[offset + 2]]);
        data[offset + 1..offset + 3]
            .copy_from_slice(&relative.checked_add(500).unwrap().to_be_bytes());
        let candidate = root.path().join("shifted.mkv");
        fs::write(&candidate, &data).unwrap();
        let changed_packets = packet_list(&candidate);
        assert_eq!(original_packets.len(), changed_packets.len());
        for (i, (before, after)) in original_packets.iter().zip(&changed_packets).enumerate() {
            assert_eq!(
                after["pts"].as_i64().unwrap() - before["pts"].as_i64().unwrap(),
                if i == index { 500 } else { 0 }
            );
            assert_eq!(before["size"], after["size"]);
        }
        let frames = |path: &Path| -> Vec<Value> {
            let output = Command::new("ffprobe")
                .args([
                    "-v",
                    "error",
                    "-select_streams",
                    "a:0",
                    "-show_frames",
                    "-show_entries",
                    "frame=pts,nb_samples",
                    "-of",
                    "json",
                ])
                .arg(path)
                .output()
                .unwrap();
            assert!(output.status.success());
            serde_json::from_slice::<Value>(&output.stdout).unwrap()["frames"]
                .as_array()
                .unwrap()
                .clone()
        };
        let original_frames = frames(&source);
        let changed_frames = frames(&candidate);
        assert_eq!(original_frames.len(), changed_frames.len());
        assert_eq!(
            original_frames.first().unwrap()["pts"],
            changed_frames.first().unwrap()["pts"]
        );
        assert_eq!(
            original_frames.last().unwrap()["pts"],
            changed_frames.last().unwrap()["pts"]
        );
        assert_eq!(
            original_frames
                .iter()
                .map(|f| f["nb_samples"].as_u64().unwrap())
                .sum::<u64>(),
            changed_frames
                .iter()
                .map(|f| f["nb_samples"].as_u64().unwrap())
                .sum::<u64>()
        );
        compare_inventory(&probe(&source).unwrap(), &probe(&candidate).unwrap()).unwrap();
        fs::copy(&source, &plan.input_path).unwrap();
        let original = fs::read(&plan.input_path).unwrap();
        plan.final_output_path = plan.input_path.with_file_name("output.mkv");
        plan.temp_output_path = crate::staging::path_for(&plan.final_output_path, "tmp");
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        fs::copy(&candidate, &plan.temp_output_path).unwrap();
        let error = guard.finish_fixture(&plan).unwrap_err();
        assert!(
            format!("{error:#}").contains("decoded audio presentation timeline"),
            "{error:#}"
        );
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        assert_eq!(fs::read(&plan.temp_output_path).unwrap(), data);
        assert!(!plan.final_output_path.exists());
        let retained = fs::read_dir(rollback)
            .unwrap()
            .map(|e| e.unwrap().path())
            .find(|p| p.extension().is_some_and(|ext| ext == "rollback"))
            .unwrap();
        assert_eq!(fs::read(retained).unwrap(), original);
    }

    #[test]
    fn reordered_b_frame_drop_extra_and_tail_shift_are_held() {
        for case in ["drop", "extra", "shift_tail"] {
            let Some((root, mut plan, rollback)) = fixture() else {
                return;
            };
            let source = root.path().join("b-source.mkv");
            let candidate = root.path().join("b-candidate.mkv");
            let make = |path: &Path, filter: &str| {
                assert!(Command::new("ffmpeg")
                    .args([
                        "-v",
                        "error",
                        "-f",
                        "lavfi",
                        "-i",
                        "testsrc2=size=64x64:rate=24000/1001:duration=2",
                        "-f",
                        "lavfi",
                        "-i",
                        "sine=sample_rate=48000:duration=2",
                        "-vf",
                        filter,
                        "-fps_mode",
                        "passthrough",
                        "-c:v",
                        "mpeg4",
                        "-bf",
                        "3",
                        "-g",
                        "8",
                        "-c:a",
                        "aac",
                        "-threads",
                        "1",
                    ])
                    .arg(path)
                    .status()
                    .unwrap()
                    .success());
            };
            make(&source, "null");
            make(
                &candidate,
                match case {
                    "drop" => r"select=not(eq(n\,20))",
                    "extra" => "fps=48000/1001",
                    _ => r"setpts=PTS+if(eq(N\,47)\,0.05/TB\,0)",
                },
            );
            let packets = Command::new("ffprobe")
                .args([
                    "-v",
                    "error",
                    "-fflags",
                    "+nofillin+noparse",
                    "-select_streams",
                    "v:0",
                    "-show_packets",
                    "-show_entries",
                    "packet=pts",
                    "-of",
                    "json",
                ])
                .arg(&source)
                .output()
                .unwrap();
            assert!(packets.status.success());
            let packet_data: Value = serde_json::from_slice(&packets.stdout).unwrap();
            let packet_pts: Vec<_> = packet_data["packets"]
                .as_array()
                .unwrap()
                .iter()
                .map(|packet| packet["pts"].as_i64().unwrap())
                .collect();
            assert!(packet_pts.windows(2).any(|pair| pair[0] > pair[1]));
            compare_inventory(&probe(&source).unwrap(), &probe(&candidate).unwrap()).unwrap();
            assert_eq!(
                synthetic_audio_packets(&source),
                synthetic_audio_packets(&candidate)
            );
            let before = media_payloads(&source).unwrap();
            let after = media_payloads(&candidate).unwrap();
            assert_eq!(before["video_timing"][0]["count"], 48);
            if case == "drop" {
                assert_eq!(after["video_timing"][0]["count"], 47);
            } else if case == "extra" {
                assert_eq!(after["video_timing"][0]["count"], 96);
            } else {
                assert_eq!(after["video_timing"][0]["count"], 48);
                assert_ne!(
                    before["video_timing"][0]["sha256"],
                    after["video_timing"][0]["sha256"]
                );
            }
            fs::copy(&source, &plan.input_path).unwrap();
            let original = fs::read(&plan.input_path).unwrap();
            plan.final_output_path = plan.input_path.with_file_name("output.mkv");
            plan.temp_output_path = crate::staging::path_for(&plan.final_output_path, "tmp");
            let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
            fs::copy(&candidate, &plan.temp_output_path).unwrap();
            let error = guard.finish_fixture(&plan).unwrap_err();
            assert!(
                format!("{error:#}").contains("video packet presentation timing changed"),
                "{case}: {error:#}"
            );
            assert_eq!(fs::read(&plan.input_path).unwrap(), original);
            assert_eq!(
                fs::read(&plan.temp_output_path).unwrap(),
                fs::read(&candidate).unwrap()
            );
            assert!(!plan.final_output_path.exists());
            let retained = fs::read_dir(&rollback)
                .unwrap()
                .map(|e| e.unwrap().path())
                .find(|p| p.extension().is_some_and(|ext| ext == "rollback"))
                .unwrap();
            assert_eq!(fs::read(retained).unwrap(), original);
        }
    }

    #[test]
    fn real_attachments_are_held_in_source_and_candidate() {
        for source_attachment in [true, false] {
            let Some((root, plan, rollback)) = fixture() else {
                return;
            };
            let data = root.path().join("synthetic.ttf");
            let attached = root.path().join("attached.mkv");
            fs::write(&data, b"synthetic font attachment").unwrap();
            assert!(Command::new("ffmpeg")
                .args(["-v", "error", "-i"])
                .arg(&plan.input_path)
                .args(["-map", "0", "-c", "copy", "-attach"])
                .arg(&data)
                .args(["-metadata:s:t", "mimetype=application/x-truetype-font"])
                .arg(&attached)
                .status()
                .unwrap()
                .success());
            let output = Command::new("ffprobe")
                .args(["-v", "error", "-show_streams", "-of", "json"])
                .arg(&attached)
                .output()
                .unwrap();
            assert!(output.status.success());
            let streams: Value = serde_json::from_slice(&output.stdout).unwrap();
            assert!(streams["streams"]
                .as_array()
                .unwrap()
                .iter()
                .any(|s| s["codec_type"] == "attachment"));
            if source_attachment {
                fs::copy(&attached, &plan.input_path).unwrap();
            }
            let original = fs::read(&plan.input_path).unwrap();
            if source_attachment {
                let error = Guard::start_under(&plan, &rollback, root.path())
                    .err()
                    .expect("attachment source held");
                assert!(
                    format!("{error:#}").contains("unsupported attachment")
                        || format!("{error:#}").contains("unknown media stream codec"),
                    "{error:#}"
                );
            } else {
                let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
                fs::copy(&attached, &plan.temp_output_path).unwrap();
                let error = guard.finish_fixture(&plan).unwrap_err();
                assert!(
                    format!("{error:#}").contains("unsupported attachment")
                        || format!("{error:#}").contains("unknown media stream codec"),
                    "{error:#}"
                );
                let retained = fs::read_dir(&rollback)
                    .unwrap()
                    .map(|e| e.unwrap().path())
                    .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
                    .unwrap();
                assert_eq!(fs::read(retained).unwrap(), original);
            }
            assert_eq!(fs::read(&plan.input_path).unwrap(), original);
            assert!(!plan.final_output_path.exists());
        }
    }

    #[test]
    fn retained_copy_survives_success_and_matches_original() {
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let original = fs::read(&plan.input_path).unwrap();
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        let retained: Vec<_> = fs::read_dir(&rollback)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .filter(|path| path.extension().is_some_and(|ext| ext == "rollback"))
            .collect();
        assert_eq!(retained.len(), 1);
        assert_eq!(fs::read(&retained[0]).unwrap(), original);
        fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
        guard.finish_fixture(&plan).unwrap();
        assert!(!plan.input_path.exists());
        assert_eq!(fs::read(&plan.final_output_path).unwrap(), original);
        assert_eq!(fs::read(&retained[0]).unwrap(), original);
        fs::copy(&retained[0], &plan.input_path).unwrap();
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
    }

    #[test]
    fn missing_track_and_changed_source_preserve_original() {
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let original = fs::read(&plan.input_path).unwrap();
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        let status = Command::new("ffmpeg")
            .args(["-v", "error", "-i"])
            .arg(&plan.input_path)
            .args(["-map", "0:v", "-c", "copy"])
            .arg(&plan.temp_output_path)
            .status()
            .unwrap();
        assert!(status.success());
        let candidate = fs::read(&plan.temp_output_path).unwrap();
        let error = guard.finish_fixture(&plan).unwrap_err();
        let message = format!("{error:#}");
        assert!(message.contains(&plan.temp_output_path.display().to_string()));
        assert!(message.contains("inspect it manually"));
        assert_eq!(fs::read(&plan.temp_output_path).unwrap(), candidate);
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        let retained = fs::read_dir(&rollback)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
            .unwrap();
        assert_eq!(fs::read(retained).unwrap(), original);
        assert!(!plan.final_output_path.exists());
        fs::remove_file(&plan.temp_output_path).unwrap();
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
        let mut source = OpenOptions::new()
            .append(true)
            .open(&plan.input_path)
            .unwrap();
        source.write_all(b"changed").unwrap();
        assert!(guard.finish_fixture(&plan).is_err());
        assert!(!plan.final_output_path.exists());
        assert!(plan.input_path.exists());
        assert_eq!(fs::read_dir(&rollback).unwrap().count(), 4);
    }

    #[test]
    fn exclusive_staging_rejects_symlink_inserted_after_guard_start() {
        use std::os::unix::fs::symlink;
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let original = fs::read(&plan.input_path).unwrap();
        let victim = root.path().join("victim");
        fs::write(&victim, b"do not truncate").unwrap();
        let mut guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        symlink(&victim, &plan.temp_output_path).unwrap();
        let error = guard.create_staging(&plan).unwrap_err();
        assert!(format!("{error:#}").contains("exclusively creating strict staging"));
        assert_eq!(fs::read(&victim).unwrap(), b"do not truncate");
        assert!(fs::symlink_metadata(&plan.temp_output_path)
            .unwrap()
            .file_type()
            .is_symlink());
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        assert!(!plan.final_output_path.exists());
        let retained = fs::read_dir(rollback)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
            .unwrap();
        assert_eq!(fs::read(retained).unwrap(), original);
    }

    #[test]
    fn pinned_ffmpeg_output_ignores_replaced_staging_path() {
        use rsmpeg::avformat::AVFormatContextOutput;
        use std::os::unix::fs::symlink;
        for replace_with_symlink in [true, false] {
            let Some((root, plan, rollback)) = fixture() else {
                return;
            };
            let original = fs::read(&plan.input_path).unwrap();
            let victim = root.path().join("victim");
            fs::write(&victim, b"do not truncate").unwrap();
            let mut guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
            let url = guard.create_staging(&plan).unwrap();
            fs::rename(&plan.temp_output_path, root.path().join("original-stage")).unwrap();
            if replace_with_symlink {
                symlink(&victim, &plan.temp_output_path).unwrap();
            } else {
                fs::write(&plan.temp_output_path, b"another writer").unwrap();
            }
            // Opening the output in linked FFmpeg must address the pinned file,
            // not the substituted pathname, even if FFmpeg opens with truncation.
            drop(
                AVFormatContextOutput::builder()
                    .format_name(cstr::cstr!("mp4"))
                    .filename(&url)
                    .build()
                    .unwrap(),
            );
            assert_eq!(fs::read(&victim).unwrap(), b"do not truncate");
            let error = guard.finish(&plan).unwrap_err();
            if replace_with_symlink {
                assert!(fs::symlink_metadata(&plan.temp_output_path)
                    .unwrap()
                    .file_type()
                    .is_symlink());
            } else {
                assert!(
                    format!("{error:#}").contains("staging identity changed"),
                    "{error:#}"
                );
                assert_eq!(fs::read(&plan.temp_output_path).unwrap(), b"another writer");
            }
            assert_eq!(fs::read(&plan.input_path).unwrap(), original);
            assert!(!plan.final_output_path.exists());
            let retained = fs::read_dir(rollback)
                .unwrap()
                .map(|entry| entry.unwrap().path())
                .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
                .unwrap();
            assert_eq!(fs::read(retained).unwrap(), original);
        }
    }

    #[test]
    fn unowned_staging_file_is_not_removed_on_verification_failure() {
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let original = fs::read(&plan.input_path).unwrap();
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
        let raced = root.path().join("raced");
        fs::write(&raced, b"another writer's file").unwrap();
        fs::rename(&raced, &plan.temp_output_path).unwrap();
        let error = guard.finish_fixture(&plan).unwrap_err();
        assert!(format!("{error:#}").contains("inspect it manually"));
        assert_eq!(
            fs::read(&plan.temp_output_path).unwrap(),
            b"another writer's file"
        );
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        assert!(!plan.final_output_path.exists());
    }

    #[test]
    fn destination_collision_after_backup_preserves_both_files() {
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let original = fs::read(&plan.input_path).unwrap();
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
        fs::write(&plan.final_output_path, b"existing destination").unwrap();
        assert!(guard.finish_fixture(&plan).is_err());
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        assert_eq!(
            fs::read(&plan.final_output_path).unwrap(),
            b"existing destination"
        );
        assert_eq!(fs::read_dir(&rollback).unwrap().count(), 2);
    }

    #[test]
    fn in_place_success_keeps_external_rollback() {
        let Some((root, mut plan, rollback)) = fixture() else {
            return;
        };
        plan.final_output_path = plan.input_path.clone();
        let original = fs::read(&plan.input_path).unwrap();
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
        guard.finish_fixture(&plan).unwrap();
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        let retained = fs::read_dir(&rollback)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
            .unwrap();
        assert_eq!(fs::read(retained).unwrap(), original);
    }

    #[test]
    fn corrupt_video_or_audio_payload_is_rejected_with_unchanged_inventory() {
        for stream in ["v:0", "a:0"] {
            let Some((root, plan, rollback)) = fixture() else {
                return;
            };
            assert!(Command::new("ffmpeg")
                .args([
                    "-v",
                    "error",
                    "-y",
                    "-f",
                    "lavfi",
                    "-i",
                    "testsrc2=size=128x96:rate=25:duration=5",
                    "-f",
                    "lavfi",
                    "-i",
                    "sine=duration=5",
                    "-c:v",
                    "mpeg4",
                    "-q:v",
                    "4",
                    "-c:a",
                    "aac",
                    "-threads",
                    "1",
                ])
                .arg(&plan.input_path)
                .status()
                .unwrap()
                .success());
            let original = fs::read(&plan.input_path).unwrap();
            let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
            fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
            let inventory_before = probe(&plan.temp_output_path).unwrap();
            let packets = Command::new("ffprobe")
                .args([
                    "-v",
                    "error",
                    "-select_streams",
                    stream,
                    "-show_packets",
                    "-show_entries",
                    "packet=pos,size",
                    "-of",
                    "json",
                ])
                .arg(&plan.temp_output_path)
                .output()
                .unwrap();
            assert!(packets.status.success());
            let packets: Value = serde_json::from_slice(&packets.stdout).unwrap();
            let packets = packets["packets"].as_array().unwrap();
            let packet = &packets[packets.len() / 2];
            let position: u64 = packet["pos"].as_str().unwrap().parse().unwrap();
            let size: usize = packet["size"].as_str().unwrap().parse().unwrap();
            assert!(size > 0);
            let mut candidate = OpenOptions::new()
                .write(true)
                .open(&plan.temp_output_path)
                .unwrap();
            candidate.seek(SeekFrom::Start(position)).unwrap();
            candidate.write_all(&vec![0xff; size]).unwrap();
            candidate.flush().unwrap();
            assert_eq!(
                probe(&plan.temp_output_path).unwrap(),
                inventory_before,
                "corruption must leave the probed inventory unchanged"
            );
            let error = guard.finish_fixture(&plan).unwrap_err();
            assert!(
                format!("{error:#}").contains("strict full video/audio decode failed"),
                "unexpected error: {error:#}"
            );
            assert_eq!(fs::read(&plan.input_path).unwrap(), original);
            assert!(!plan.final_output_path.exists());
            let retained = fs::read_dir(&rollback)
                .unwrap()
                .map(|entry| entry.unwrap().path())
                .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
                .unwrap();
            assert_eq!(fs::read(retained).unwrap(), original);
            if stream == "a:0" {
                fs::copy(&plan.temp_output_path, &plan.input_path).unwrap();
                fs::remove_file(&plan.temp_output_path).unwrap();
                let damaged = fs::read(&plan.input_path).unwrap();
                assert_eq!(probe(&plan.input_path).unwrap(), inventory_before);
                let error = Guard::start_under(&plan, &rollback, root.path())
                    .err()
                    .expect("corrupt original audio must be held");
                assert!(
                    format!("{error:#}").contains("strict full video/audio decode failed")
                        || format!("{error:#}")
                            .contains("inspecting audio/subtitle payloads and video packet timing"),
                    "{error:#}"
                );
                assert_eq!(fs::read(&plan.input_path).unwrap(), damaged);
                assert!(!plan.final_output_path.exists());
            }
        }
    }

    #[test]
    fn dropped_container_title_is_rejected_without_removing_original() {
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let tagged = plan.input_path.with_file_name(
            if plan.input_path.extension().is_some_and(|ext| ext == "mkv") {
                "tagged.mkv"
            } else {
                "tagged.mp4"
            },
        );
        assert!(Command::new("ffmpeg")
            .args(["-v", "error", "-i"])
            .arg(&plan.input_path)
            .args([
                "-map",
                "0",
                "-c",
                "copy",
                "-metadata",
                "title=Synthetic Title"
            ])
            .arg(&tagged)
            .status()
            .unwrap()
            .success());
        fs::rename(&tagged, &plan.input_path).unwrap();
        let original = fs::read(&plan.input_path).unwrap();
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        assert!(Command::new("ffmpeg")
            .args(["-v", "error", "-i"])
            .arg(&plan.input_path)
            .args(["-map", "0", "-map_metadata", "-1", "-c", "copy"])
            .arg(&plan.temp_output_path)
            .status()
            .unwrap()
            .success());
        let error = guard.finish_fixture(&plan).unwrap_err();
        assert!(format!("{error:#}").contains("container metadata"));
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        assert!(!plan.final_output_path.exists());
    }

    fn child_plan(root: &Path) -> ReplacePlan {
        let library = root.join("library");
        let input = library.join(if unsafe { rsmpeg::ffi::avformat_version() } == 0x3e0364 {
            "source.mkv"
        } else {
            "source.mp4"
        });
        let final_output = library.join("output.mp4");
        let temp = crate::staging::path_for(&final_output, "tmp");
        ReplacePlan {
            kind: IntegrationKind::Sonarr,
            event_type: "Download".into(),
            display_name: None,
            is_upgrade: None,
            input_cstring: CString::new(input.as_os_str().as_bytes()).unwrap(),
            temp_output_cstring: CString::new(temp.as_os_str().as_bytes()).unwrap(),
            input_path: input,
            final_output_path: final_output,
            temp_output_path: temp,
            backup_path: library.join("source.mp4.direct-play-nice.bak"),
        }
    }

    #[test]
    fn linked_mp4_muxer_reports_synthetic_track_metadata() {
        use rsmpeg::avformat::{AVFormatContextInput, AVFormatContextOutput};

        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let input = root.path().join("titled.mka");
        let output = root.path().join("titled.mp4");
        assert!(Command::new("ffmpeg")
            .args([
                "-v",
                "error",
                "-f",
                "lavfi",
                "-i",
                "sine=frequency=400:duration=1",
                "-f",
                "lavfi",
                "-i",
                "sine=frequency=600:duration=1",
                "-map",
                "0:a:0",
                "-map",
                "1:a:0",
                "-c:a",
                "aac",
                "-metadata:s:a:0",
                "title=Ścieżka główna",
                "-metadata:s:a:0",
                "handler_name=Synthetic Handler",
                "-metadata:s:a:0",
                "language=eng",
                "-metadata:s:a:1",
                "title=Komentarz żółć",
                "-metadata:s:a:1",
                "handler_name=Commentary Handler",
                "-metadata:s:a:1",
                "language=deu",
                "-threads",
                "1",
            ])
            .arg(&input)
            .status()
            .unwrap()
            .success());
        let path = |path: &Path| CString::new(path.as_os_str().as_bytes()).unwrap();
        let tags = |input: &AVFormatContextInput, index: usize| -> Vec<(String, String)> {
            input.streams()[index]
                .metadata()
                .as_deref()
                .map(|dict| {
                    dict.iter()
                        .map(|entry| {
                            (
                                entry.key().to_string_lossy().to_ascii_lowercase(),
                                entry.value().to_string_lossy().into_owned(),
                            )
                        })
                        .collect()
                })
                .unwrap_or_default()
        };
        let mut source = AVFormatContextInput::open(&path(&input)).unwrap();
        let before: Vec<_> = (0..2).map(|index| tags(&source, index)).collect();
        let expected = [
            ("Ścieżka główna", "Synthetic Handler"),
            ("Komentarz żółć", "Commentary Handler"),
        ];
        for (index, (title, handler)) in expected.iter().enumerate() {
            assert!(before[index].contains(&("title".to_string(), title.to_string())));
            assert!(before[index].contains(&("handler_name".to_string(), handler.to_string())));
        }
        let mut muxer = AVFormatContextOutput::create(&path(&output)).unwrap();
        for stream in source.streams() {
            let mut target = muxer.new_stream();
            target.set_time_base(stream.time_base);
            let mut codecpar = stream.codecpar().clone();
            unsafe { (*codecpar.as_mut_ptr()).codec_tag = 0 };
            target.set_codecpar(codecpar);
            target.set_metadata(stream.metadata().as_deref().cloned());
        }
        crate::ffmpeg_utils::write_container_header(&mut muxer).unwrap();
        while let Some(mut packet) = source.read_packet().unwrap() {
            let index = packet.stream_index as usize;
            packet.rescale_ts(
                source.streams()[index].time_base,
                muxer.streams()[index].time_base,
            );
            muxer.interleaved_write_frame(&mut packet).unwrap();
        }
        muxer.write_trailer().unwrap();
        drop(muxer);
        let after = AVFormatContextInput::open(&path(&output)).unwrap();
        let linked_tags: Vec<_> = (0..2).map(|index| tags(&after, index)).collect();
        let version = unsafe { CStr::from_ptr(rsmpeg::ffi::av_version_info()) }.to_string_lossy();
        for (index, (title, handler)) in expected.iter().enumerate() {
            assert!(linked_tags[index].contains(&("handler_name".to_string(), handler.to_string())));
            if version == "8.1.2" {
                assert!(linked_tags[index].contains(&("name".to_string(), title.to_string())));
            }
            for (key, value) in &linked_tags[index] {
                if key == "title" || key == "name" {
                    assert_eq!(value, title);
                }
            }
        }
        let matched_names = expected.iter().enumerate().all(|(index, (title, _))| {
            linked_tags[index].contains(&("name".to_string(), title.to_string()))
                && !linked_tags[index].iter().any(|(key, _)| key == "title")
        });
        let comparison = compare_inventory(&probe(&input).unwrap(), &probe(&output).unwrap());
        if matched_names {
            comparison.expect("exact per-track MP4 names and handlers must match");
            fs::copy(&input, &plan.input_path).unwrap();
            let original = fs::read(&plan.input_path).unwrap();
            let same_payloads = audio_subtitle_payloads(&input).unwrap()
                == audio_subtitle_payloads(&output).unwrap();
            let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
            fs::copy(&output, &plan.temp_output_path).unwrap();
            if same_payloads {
                guard
                    .finish_fixture(&plan)
                    .expect("matching names and payloads");
                assert!(!plan.input_path.exists());
                assert_eq!(
                    fs::read(&plan.final_output_path).unwrap(),
                    fs::read(&output).unwrap()
                );
            } else {
                let error = guard.finish_fixture(&plan).unwrap_err();
                assert!(format!("{error:#}").contains("subtitle packet content"));
                assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                assert!(!plan.final_output_path.exists());
            }
            let retained = fs::read_dir(&rollback)
                .unwrap()
                .map(|entry| entry.unwrap().path())
                .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
                .unwrap();
            assert_eq!(fs::read(retained).unwrap(), original);
        } else {
            let error = comparison.expect_err("missing titles and names must be held");
            assert!(
                format!("{error:#}").contains("stream metadata"),
                "{error:#}"
            );
        }
        let external = Command::new("ffprobe")
            .args(["-v", "error", "-show_entries", "stream_tags", "-of", "json"])
            .arg(&output)
            .output()
            .unwrap();
        assert!(external.status.success());
        let external: Value = serde_json::from_slice(&external.stdout).unwrap();
        eprintln!("linked FFmpeg {version} title experiment: input={before:?} linked={linked_tags:?} external={external}");
    }

    #[test]
    fn child_guard_without_external_ffmpeg() {
        let Some(root) = std::env::var_os("DPN_TEST_NO_FFMPEG_ROOT") else {
            return;
        };
        let root = PathBuf::from(root);
        let plan = child_plan(&root);
        let original = fs::read(&plan.input_path).unwrap();
        let guard = Guard::start_under(&plan, &root.join("rollback"), &root)
            .expect("guard must inventory media without external executables");
        if let Some(candidate) = std::env::var_os("DPN_TEST_CANDIDATE_FIXTURE") {
            fs::copy(candidate, &plan.temp_output_path).unwrap();
        } else {
            fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
        }
        if std::env::var_os("DPN_TEST_MULTI_TRACK").is_some() {
            let inventory = probe(&plan.input_path).unwrap();
            assert_eq!(inventory["streams"].as_array().unwrap().len(), 5);
            assert!(inventory["streams"]
                .as_array()
                .unwrap()
                .iter()
                .any(|s| s["codec_type"] == "subtitle"
                    && tag(s, "title") == Some("English Signs")
                    && tag(s, "language") == Some("eng")));
            assert_eq!(inventory["chapters"].as_array().unwrap().len(), 1);
            assert_eq!(
                tag(&inventory["format"], "title"),
                Some("Synthetic Collection")
            );
        }
        if let Ok(position) = std::env::var("DPN_TEST_CORRUPT_POS") {
            let before = probe(&plan.temp_output_path).unwrap();
            let size: usize = std::env::var("DPN_TEST_CORRUPT_SIZE")
                .unwrap()
                .parse()
                .unwrap();
            let mut candidate = OpenOptions::new()
                .write(true)
                .open(&plan.temp_output_path)
                .unwrap();
            candidate
                .seek(SeekFrom::Start(position.parse().unwrap()))
                .unwrap();
            candidate.write_all(&vec![0xff; size]).unwrap();
            candidate.flush().unwrap();
            assert_eq!(probe(&plan.temp_output_path).unwrap(), before);
            let error = guard.finish_fixture(&plan).unwrap_err();
            assert!(
                format!("{error:#}").contains("strict full video/audio decode failed"),
                "{error:#}"
            );
            assert_eq!(fs::read(&plan.input_path).unwrap(), original);
            assert!(!plan.final_output_path.exists());
        } else if let Ok(expected) = std::env::var("DPN_TEST_EXPECT_INVENTORY_ERROR") {
            let error = guard.finish_fixture(&plan).unwrap_err();
            assert!(format!("{error:#}").contains(&expected), "{error:#}");
            assert_eq!(fs::read(&plan.input_path).unwrap(), original);
            assert!(!plan.final_output_path.exists());
        } else {
            guard
                .finish_fixture(&plan)
                .expect("guard must decode media without external executables");
            assert!(!plan.input_path.exists());
            assert_eq!(fs::read(&plan.final_output_path).unwrap(), original);
        }
        let retained = fs::read_dir(root.join("rollback"))
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
            .unwrap();
        assert_eq!(fs::read(retained).unwrap(), original);
    }

    #[test]
    fn guard_succeeds_with_no_ffmpeg_or_ffprobe_on_path() {
        let Some((root, _, _)) = fixture() else {
            return;
        };
        let empty_path = root.path().join("empty-path");
        fs::create_dir(&empty_path).unwrap();
        let status = Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "servarr::safe_replacement::tests::child_guard_without_external_ffmpeg",
                "--nocapture",
            ])
            .env("PATH", &empty_path)
            .env("DPN_TEST_NO_FFMPEG_ROOT", root.path())
            .status()
            .unwrap();
        assert!(
            status.success(),
            "guard unexpectedly requires an external executable"
        );
    }

    #[test]
    fn isolated_multi_track_validation_and_secondary_corruption() {
        for case in ["valid", "audio", "video", "subtitle", "title"] {
            let corrupt = match case {
                "audio" => Some("a:1"),
                "video" => Some("v:1"),
                _ => None,
            };
            let Some((root, plan, _)) = fixture() else {
                return;
            };
            let subtitle = root.path().join("subtitle.srt");
            let chapters = root.path().join("chapters.txt");
            fs::write(
                &subtitle,
                "1\n00:00:00,100 --> 00:00:01,000\nSynthetic signs\n",
            )
            .unwrap();
            fs::write(&chapters, ";FFMETADATA1\ntitle=Synthetic Collection\n[CHAPTER]\nTIMEBASE=1/1000\nSTART=0\nEND=1000\ntitle=Chapter One\n").unwrap();
            assert!(Command::new("ffmpeg")
                .args([
                    "-v",
                    "error",
                    "-y",
                    "-f",
                    "lavfi",
                    "-i",
                    "testsrc2=size=128x96:rate=25:duration=5",
                    "-f",
                    "lavfi",
                    "-i",
                    "testsrc2=size=96x64:rate=25:duration=5",
                    "-f",
                    "lavfi",
                    "-i",
                    "sine=frequency=400:duration=5",
                    "-f",
                    "lavfi",
                    "-i",
                    "sine=frequency=800:duration=5",
                    "-i",
                ])
                .arg(&subtitle)
                .args(["-f", "ffmetadata", "-i"])
                .arg(&chapters)
                .args([
                    "-map",
                    "0:v",
                    "-map",
                    "1:v",
                    "-map",
                    "2:a",
                    "-map",
                    "3:a",
                    "-map",
                    "4:s",
                    "-map_metadata",
                    "5",
                    "-map_chapters",
                    "5",
                    "-c:v",
                    "mpeg4",
                    "-q:v",
                    "4",
                    "-c:a",
                    "aac",
                    "-c:s",
                    "srt",
                    "-threads",
                    "1",
                    "-metadata:s:v:0",
                    "title=Main Video",
                    "-metadata:s:v:1",
                    "title=Alternate Video",
                    "-metadata:s:a:0",
                    "title=Main Audio",
                    "-metadata:s:a:1",
                    "title=Commentary",
                    "-metadata:s:s:0",
                    "title=English Signs",
                    "-metadata:s:s:0",
                    "language=eng",
                    "-f",
                    "matroska",
                ])
                .arg(&plan.input_path)
                .status()
                .unwrap()
                .success());
            if corrupt.is_some() {
                // MP4 packet positions point to elementary payload, unlike Matroska
                // packet positions which can include the enclosing block header.
                assert!(Command::new("ffmpeg")
                    .args([
                        "-v",
                        "error",
                        "-y",
                        "-f",
                        "lavfi",
                        "-i",
                        "testsrc2=size=128x96:rate=25:duration=5",
                        "-f",
                        "lavfi",
                        "-i",
                        "testsrc2=size=96x64:rate=25:duration=5",
                        "-f",
                        "lavfi",
                        "-i",
                        "sine=frequency=400:duration=5",
                        "-f",
                        "lavfi",
                        "-i",
                        "sine=frequency=800:duration=5",
                        "-map",
                        "0:v",
                        "-map",
                        "1:v",
                        "-map",
                        "2:a",
                        "-map",
                        "3:a",
                        "-c:v",
                        "mpeg4",
                        "-q:v",
                        "4",
                        "-c:a",
                        "aac",
                        "-threads",
                        "1",
                        "-metadata:s:v:0",
                        "language=eng",
                        "-metadata:s:v:1",
                        "language=deu",
                        "-metadata:s:a:0",
                        "language=eng",
                        "-metadata:s:a:1",
                        "language=deu",
                    ])
                    .arg(&plan.input_path)
                    .status()
                    .unwrap()
                    .success());
            }
            let empty_path = root.path().join("empty-path");
            fs::create_dir(&empty_path).unwrap();
            let mut child = Command::new(std::env::current_exe().unwrap());
            child
                .args([
                    "--exact",
                    "servarr::safe_replacement::tests::child_guard_without_external_ffmpeg",
                    "--nocapture",
                ])
                .env("PATH", &empty_path)
                .env("DPN_TEST_NO_FFMPEG_ROOT", root.path());
            if corrupt.is_none() {
                child.env("DPN_TEST_MULTI_TRACK", "1");
            }
            if case == "subtitle" || case == "title" {
                let candidate = root.path().join("candidate.mkv");
                let mut command = Command::new("ffmpeg");
                command
                    .args(["-v", "error", "-i"])
                    .arg(&plan.input_path)
                    .args(["-map", "0"]);
                if case == "subtitle" {
                    command.args(["-map", "-0:s"]);
                }
                if case == "title" {
                    command.args(["-metadata:s:a:1", "title=Tampered"]);
                }
                assert!(command
                    .args(["-c", "copy"])
                    .arg(&candidate)
                    .status()
                    .unwrap()
                    .success());
                child.env("DPN_TEST_CANDIDATE_FIXTURE", &candidate).env(
                    "DPN_TEST_EXPECT_INVENTORY_ERROR",
                    if case == "subtitle" {
                        "stream count changed"
                    } else {
                        "stream metadata"
                    },
                );
            }
            if let Some(stream) = corrupt {
                let output = Command::new("ffprobe")
                    .args([
                        "-v",
                        "error",
                        "-select_streams",
                        stream,
                        "-show_packets",
                        "-show_entries",
                        "packet=pos,size",
                        "-of",
                        "json",
                    ])
                    .arg(&plan.input_path)
                    .output()
                    .unwrap();
                assert!(output.status.success());
                let packets: Value = serde_json::from_slice(&output.stdout).unwrap();
                let packets = packets["packets"].as_array().unwrap();
                let packet = &packets[packets.len() / 2];
                child
                    .env("DPN_TEST_CORRUPT_POS", packet["pos"].as_str().unwrap())
                    .env("DPN_TEST_CORRUPT_SIZE", packet["size"].as_str().unwrap());
            }
            assert!(child.status().unwrap().success(), "case {case}");
        }
    }

    #[derive(Clone, Copy)]
    struct SideDataFixture {
        rotation: Option<f64>,
        mastering_max: Option<i32>,
        light: Option<(u32, u32)>,
    }

    fn write_side_data_fixture(input: &Path, output_path: &Path, data: SideDataFixture) {
        write_side_data_fixture_with_moov_placement(input, output_path, data, false);
    }

    fn write_side_data_fixture_with_moov_placement(
        input: &Path,
        output_path: &Path,
        data: SideDataFixture,
        moov_at_end: bool,
    ) {
        use rsmpeg::ffi;
        let path = |path: &Path| CString::new(path.as_os_str().as_bytes()).unwrap();
        let mut source = rsmpeg::avformat::AVFormatContextInput::open(&path(input)).unwrap();
        let mut output =
            rsmpeg::avformat::AVFormatContextOutput::create(&path(output_path)).unwrap();
        for stream in source.streams() {
            let mut dst = output.new_stream();
            dst.set_time_base(stream.time_base);
            let mut cp = stream.codecpar().clone();
            if cp.codec_type == ffi::AVMEDIA_TYPE_VIDEO {
                let cp = unsafe { &mut *cp.as_mut_ptr() };
                let mut add = |kind, size| {
                    let side = unsafe {
                        ffi::av_packet_side_data_new(
                            &mut cp.coded_side_data,
                            &mut cp.nb_coded_side_data,
                            kind,
                            size,
                            0,
                        )
                    };
                    assert!(!side.is_null());
                    unsafe { (*side).data }
                };
                if let Some(angle) = data.rotation {
                    let matrix = add(ffi::AV_PKT_DATA_DISPLAYMATRIX, 9 * 4);
                    unsafe {
                        ffi::av_display_rotation_set(matrix.cast(), angle);
                    }
                }
                if let Some(max) = data.mastering_max {
                    let p = add(
                        ffi::AV_PKT_DATA_MASTERING_DISPLAY_METADATA,
                        std::mem::size_of::<ffi::AVMasteringDisplayMetadata>(),
                    );
                    let q = |num, den| ffi::AVRational { num, den };
                    let metadata = ffi::AVMasteringDisplayMetadata {
                        display_primaries: [
                            [q(34000, 50000), q(16000, 50000)],
                            [q(13250, 50000), q(34500, 50000)],
                            [q(7500, 50000), q(3000, 50000)],
                        ],
                        white_point: [q(15635, 50000), q(16450, 50000)],
                        min_luminance: q(50, 10000),
                        max_luminance: q(max, 1),
                        has_primaries: 1,
                        has_luminance: 1,
                    };
                    unsafe {
                        p.cast::<ffi::AVMasteringDisplayMetadata>()
                            .write_unaligned(metadata);
                    }
                }
                if let Some((max, average)) = data.light {
                    let p = add(
                        ffi::AV_PKT_DATA_CONTENT_LIGHT_LEVEL,
                        std::mem::size_of::<ffi::AVContentLightMetadata>(),
                    );
                    let metadata = ffi::AVContentLightMetadata {
                        MaxCLL: max,
                        MaxFALL: average,
                    };
                    unsafe {
                        p.cast::<ffi::AVContentLightMetadata>()
                            .write_unaligned(metadata);
                    }
                }
            }
            dst.set_codecpar(cp);
            dst.set_metadata(stream.metadata().as_deref().cloned());
        }
        if moov_at_end {
            output.write_header(&mut None).unwrap();
        } else {
            crate::ffmpeg_utils::write_container_header(&mut output).unwrap();
        }
        while let Some(mut packet) = source.read_packet().unwrap() {
            let index = packet.stream_index as usize;
            packet.rescale_ts(
                source.streams()[index].time_base,
                output.streams()[index].time_base,
            );
            output.interleaved_write_frame(&mut packet).unwrap();
        }
        output.write_trailer().unwrap();
    }

    fn duplicate_mp4_hdr_box(input: &Path, output: &Path, kind: &[u8; 4]) {
        fn find(data: &[u8], start: usize, end: usize, path: &[[u8; 4]]) -> Option<Vec<usize>> {
            let mut pos = start;
            while pos + 8 <= end {
                let size = u32::from_be_bytes(data[pos..pos + 4].try_into().unwrap()) as usize;
                assert!(size >= 8 && pos + size <= end);
                if data[pos + 4..pos + 8] == path[0] {
                    if path.len() == 1 {
                        return Some(vec![pos]);
                    }
                    let skip = match &path[0] {
                        b"stsd" => 16,
                        b"mp4v" => 86,
                        _ => 8,
                    };
                    if pos + skip <= pos + size {
                        if let Some(mut found) = find(data, pos + skip, pos + size, &path[1..]) {
                            found.insert(0, pos);
                            return Some(found);
                        }
                    }
                }
                pos += size;
            }
            None
        }
        let mut bytes = fs::read(input).unwrap();
        let path = [
            *b"moov", *b"trak", *b"mdia", *b"minf", *b"stbl", *b"stsd", *b"mp4v", *kind,
        ];
        let ancestors = find(&bytes, 0, bytes.len(), &path).expect("HDR box in video sample entry");
        let mdat = find(&bytes, 0, bytes.len(), &[*b"mdat"]).unwrap()[0];
        assert!(mdat < ancestors[0], "fixture must put mdat before moov");
        let original = *ancestors.last().unwrap();
        let size = u32::from_be_bytes(bytes[original..original + 4].try_into().unwrap()) as usize;
        let mut duplicate = bytes[original..original + size].to_vec();
        match kind {
            b"mdcv" => duplicate[24..28].copy_from_slice(&12_000_000_u32.to_be_bytes()),
            b"clli" => duplicate[8..10].copy_from_slice(&1200_u16.to_be_bytes()),
            _ => panic!("unexpected HDR box"),
        }
        assert_ne!(&duplicate[..], &bytes[original..original + size]);
        for &offset in &ancestors[..ancestors.len() - 1] {
            let old = u32::from_be_bytes(bytes[offset..offset + 4].try_into().unwrap());
            bytes[offset..offset + 4].copy_from_slice(&(old + size as u32).to_be_bytes());
        }
        bytes.splice(original + size..original + size, duplicate);
        fs::write(output, bytes).unwrap();
    }

    #[test]
    fn discarded_duplicate_hdr_boxes_hold_source_and_candidate() {
        for kind in [b"mdcv", b"clli"] {
            for corrupt_source in [true, false] {
                let Some((root, plan, rollback)) = fixture() else {
                    return;
                };
                let valid = root.path().join("valid.mp4");
                let duplicate = root.path().join("duplicate.mp4");
                let data = SideDataFixture {
                    rotation: None,
                    mastering_max: Some(1000),
                    light: Some((1000, 400)),
                };
                write_side_data_fixture_with_moov_placement(&plan.input_path, &valid, data, true);
                duplicate_mp4_hdr_box(&valid, &duplicate, kind);
                let raw_side_data = |path: &Path| {
                    let path = CString::new(path.as_os_str().as_bytes()).unwrap();
                    let input = rsmpeg::avformat::AVFormatContextInput::open(&path).unwrap();
                    let cp = input.streams()[0].codecpar();
                    media::side_data(unsafe { &*cp.as_ptr() }).unwrap()
                };
                assert_eq!(
                    raw_side_data(&valid),
                    raw_side_data(&duplicate),
                    "FFmpeg exposes only the first box"
                );
                let error = probe(&duplicate).unwrap_err();
                assert!(
                    format!("{error:#}")
                        .contains("discarded duplicate or unsupported container HDR metadata"),
                    "{error:#}"
                );
                if corrupt_source {
                    fs::copy(&duplicate, &plan.input_path).unwrap();
                    let original = fs::read(&plan.input_path).unwrap();
                    let error = Guard::start_under(&plan, &rollback, root.path())
                        .err()
                        .expect("duplicate source must be held");
                    assert!(format!("{error:#}")
                        .contains("discarded duplicate or unsupported container HDR metadata"));
                    assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                    assert!(!plan.final_output_path.exists());
                } else {
                    fs::copy(&valid, &plan.input_path).unwrap();
                    let original = fs::read(&plan.input_path).unwrap();
                    if unsafe { rsmpeg::ffi::avformat_version() } == 0x3e0364 {
                        let error = Guard::start_under(&plan, &rollback, root.path())
                            .err()
                            .unwrap();
                        assert!(format!("{error:#}")
                            .contains("source name preservation requires audited"));
                        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                        continue;
                    }
                    let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
                    fs::copy(&duplicate, &plan.temp_output_path).unwrap();
                    let error = guard.finish_fixture(&plan).unwrap_err();
                    assert!(format!("{error:#}")
                        .contains("discarded duplicate or unsupported container HDR metadata"));
                    assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                    assert!(!plan.final_output_path.exists());
                    let retained = fs::read_dir(&rollback)
                        .unwrap()
                        .map(|e| e.unwrap().path())
                        .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
                        .unwrap();
                    assert_eq!(fs::read(retained).unwrap(), original);
                }
            }
        }
    }

    #[test]
    fn display_matrix_and_hdr_side_data_must_match_exactly() {
        let base = SideDataFixture {
            rotation: Some(90.0),
            mastering_max: Some(1000),
            light: Some((1000, 400)),
        };
        let none = SideDataFixture {
            rotation: None,
            mastering_max: None,
            light: None,
        };
        for case in [
            "preserved",
            "rotation",
            "mastering",
            "light",
            "removed",
            "added",
        ] {
            let Some((root, plan, rollback)) = fixture() else {
                return;
            };
            let source = root.path().join("source-variant.mp4");
            let candidate = root.path().join("candidate-variant.mp4");
            let source_data = if case == "added" { none } else { base };
            let mut candidate_data = base;
            match case {
                "rotation" => candidate_data.rotation = Some(180.0),
                "mastering" => candidate_data.mastering_max = Some(1200),
                "light" => candidate_data.light = Some((1200, 400)),
                "removed" => candidate_data.light = None,
                _ => {}
            }
            write_side_data_fixture(&plan.input_path, &source, source_data);
            write_side_data_fixture(&plan.input_path, &candidate, candidate_data);
            let source_inventory = probe(&source).unwrap();
            let candidate_inventory = probe(&candidate).unwrap();
            if case != "added" {
                assert_eq!(
                    source_inventory["streams"][0]["side_data_list"]
                        .as_array()
                        .unwrap()
                        .len(),
                    3
                );
            }
            assert_eq!(
                candidate_inventory["streams"][0]["side_data_list"]
                    .as_array()
                    .unwrap()
                    .len(),
                if case == "removed" { 2 } else { 3 }
            );
            fs::rename(&source, &plan.input_path).unwrap();
            let original = fs::read(&plan.input_path).unwrap();
            if unsafe { rsmpeg::ffi::avformat_version() } == 0x3e0364 {
                let comparison = compare_inventory(&source_inventory, &candidate_inventory);
                if case == "preserved" {
                    comparison.unwrap();
                } else {
                    assert!(format!("{:#}", comparison.unwrap_err())
                        .contains("side data was not preserved exactly"));
                }
                let error = Guard::start_under(&plan, &rollback, root.path())
                    .err()
                    .unwrap();
                assert!(format!("{error:#}").contains("source name preservation requires audited"));
                assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                continue;
            }
            let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
            fs::copy(&candidate, &plan.temp_output_path).unwrap();
            if case == "preserved" {
                guard
                    .finish_fixture(&plan)
                    .expect("matching side data must be accepted");
                assert!(!plan.input_path.exists());
                assert_eq!(
                    fs::read(&plan.final_output_path).unwrap(),
                    fs::read(&candidate).unwrap()
                );
            } else {
                let error = guard.finish_fixture(&plan).unwrap_err();
                assert!(
                    format!("{error:#}").contains("side data was not preserved exactly"),
                    "{case}: {error:#}"
                );
                assert_eq!(fs::read(&plan.input_path).unwrap(), original);
                assert!(!plan.final_output_path.exists());
            }
            let retained = fs::read_dir(&rollback)
                .unwrap()
                .map(|entry| entry.unwrap().path())
                .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
                .unwrap();
            assert_eq!(fs::read(retained).unwrap(), original);
        }
    }

    #[test]
    fn unknown_stereo_side_data_holds_source_and_candidate() {
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let stereo = root.path().join("stereo.mkv");
        assert!(Command::new("ffmpeg")
            .args(["-v", "error", "-i"])
            .arg(&plan.input_path)
            .args([
                "-map",
                "0",
                "-c",
                "copy",
                "-metadata:s:v:0",
                "stereo_mode=left_right"
            ])
            .arg(&stereo)
            .status()
            .unwrap()
            .success());
        let original = fs::read(&plan.input_path).unwrap();
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        fs::copy(&stereo, &plan.temp_output_path).unwrap();
        let error = guard.finish_fixture(&plan).unwrap_err();
        assert!(
            format!("{error:#}").contains("unsupported stream side data type"),
            "{error:#}"
        );
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        let retained = fs::read_dir(&rollback)
            .unwrap()
            .map(|e| e.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
            .unwrap();
        assert_eq!(fs::read(retained).unwrap(), original);
        assert!(!plan.final_output_path.exists());
        fs::remove_file(&plan.temp_output_path).unwrap();
        fs::rename(&stereo, &plan.input_path).unwrap();
        let original = fs::read(&plan.input_path).unwrap();
        let error = Guard::start_under(&plan, &rollback, root.path())
            .err()
            .expect("unknown source side data must be held");
        assert!(
            format!("{error:#}").contains("unsupported stream side data type"),
            "{error:#}"
        );
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        assert!(!plan.final_output_path.exists());
    }

    #[test]
    fn child_holds_guard_lock() {
        let Some(root) = std::env::var_os("DPN_TEST_GUARD_LOCK_ROOT") else {
            return;
        };
        let root = PathBuf::from(root);
        let plan = child_plan(&root);
        let guard = Guard::start_under(&plan, &root.join("rollback"), &root).unwrap();
        println!("DPN_GUARD_READY");
        std::io::stdout().flush().unwrap();
        let mut signal = [0u8; 1];
        std::io::stdin().read_exact(&mut signal).unwrap();
        drop(guard);
    }

    #[test]
    fn child_guard_runs_as_unprivileged_user() {
        use std::os::unix::fs::PermissionsExt;
        let Some(root) = std::env::var_os("DPN_TEST_UNPRIVILEGED_ROOT") else {
            return;
        };
        assert_ne!(unsafe { libc::geteuid() }, 0, "test must not run as root");
        let status = fs::read_to_string("/proc/self/status").unwrap();
        let capabilities = status
            .lines()
            .find_map(|line| line.strip_prefix("CapEff:"))
            .unwrap()
            .trim();
        let cap_eff = u64::from_str_radix(capabilities, 16).unwrap();
        assert_eq!(cap_eff & (1 << 21), 0, "CAP_SYS_ADMIN");
        assert_eq!(cap_eff & 1, 0, "CAP_CHOWN");
        let root = PathBuf::from(root);
        let plan = child_plan(&root);
        let rollback = root.join("rollback");
        fs::set_permissions(&plan.input_path, fs::Permissions::from_mode(0o640)).unwrap();
        let file = File::open(&plan.input_path).unwrap();
        let attr_name = CString::new("user.dpn_unprivileged").unwrap();
        let value = b"visible-xattr";
        assert_eq!(
            unsafe {
                libc::fsetxattr(
                    file.as_raw_fd(),
                    attr_name.as_ptr(),
                    value.as_ptr().cast(),
                    value.len(),
                    0,
                )
            },
            0
        );
        let mut acl = 2u32.to_le_bytes().to_vec();
        for (tag, perm, id) in [
            (1u16, 6u16, u32::MAX),
            (2, 4, 12345),
            (4, 4, u32::MAX),
            (16, 4, u32::MAX),
            (32, 0, u32::MAX),
        ] {
            acl.extend(tag.to_le_bytes());
            acl.extend(perm.to_le_bytes());
            acl.extend(id.to_le_bytes());
        }
        let acl_name = CString::new("system.posix_acl_access").unwrap();
        let has_acl = (unsafe {
            libc::fsetxattr(
                file.as_raw_fd(),
                acl_name.as_ptr(),
                acl.as_ptr().cast(),
                acl.len(),
                0,
            )
        }) == 0;
        eprintln!("unprivileged visible xattr test: posix_acl={has_acl}");
        let bytes = fs::read(&plan.input_path).unwrap();
        let source_metadata = file.metadata().unwrap();
        let guard = Guard::start_under(&plan, &rollback, &root).unwrap();
        fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
        guard.finish_fixture(&plan).unwrap();
        let retained = fs::read_dir(&rollback)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
            .unwrap();
        for path in [&plan.final_output_path, &retained] {
            let output = File::open(path).unwrap();
            let metadata = output.metadata().unwrap();
            assert_eq!(
                (metadata.uid(), metadata.gid(), metadata.mode() & 0o7777),
                (
                    source_metadata.uid(),
                    source_metadata.gid(),
                    source_metadata.mode() & 0o7777
                )
            );
            assert_eq!(
                (
                    metadata.atime(),
                    metadata.atime_nsec(),
                    metadata.mtime(),
                    metadata.mtime_nsec()
                ),
                (
                    source_metadata.atime(),
                    source_metadata.atime_nsec(),
                    source_metadata.mtime(),
                    source_metadata.mtime_nsec()
                )
            );
            let mut actual = [0u8; 64];
            let n = unsafe {
                libc::fgetxattr(
                    output.as_raw_fd(),
                    attr_name.as_ptr(),
                    actual.as_mut_ptr().cast(),
                    actual.len(),
                )
            };
            assert_eq!(n, value.len() as isize);
            assert_eq!(&actual[..n as usize], value);
            if has_acl {
                let mut actual_acl = vec![0u8; acl.len()];
                let n = unsafe {
                    libc::fgetxattr(
                        output.as_raw_fd(),
                        acl_name.as_ptr(),
                        actual_acl.as_mut_ptr().cast(),
                        actual_acl.len(),
                    )
                };
                assert_eq!(n, acl.len() as isize);
                assert_eq!(actual_acl, acl);
            }
        }
        assert_eq!(fs::read(&plan.final_output_path).unwrap(), bytes);
        assert_eq!(fs::read(&retained).unwrap(), bytes);

        // A read-only source may have both a user xattr and an access ACL.
        // Both the backup and replacement must retain them without root.
        let readonly_input = root.join("library").join("readonly.mp4");
        fs::copy(&plan.final_output_path, &readonly_input).unwrap();
        let readonly = File::open(&readonly_input).unwrap();
        assert_eq!(
            unsafe {
                libc::fsetxattr(
                    readonly.as_raw_fd(),
                    attr_name.as_ptr(),
                    value.as_ptr().cast(),
                    value.len(),
                    0,
                )
            },
            0
        );
        if has_acl {
            assert_eq!(
                unsafe {
                    libc::fsetxattr(
                        readonly.as_raw_fd(),
                        acl_name.as_ptr(),
                        acl.as_ptr().cast(),
                        acl.len(),
                        0,
                    )
                },
                0
            );
        }
        fs::set_permissions(&readonly_input, fs::Permissions::from_mode(0o444)).unwrap();
        let readonly_metadata = readonly.metadata().unwrap();
        let readonly_acl = if has_acl {
            let mut data = vec![0u8; acl.len()];
            let n = unsafe {
                libc::fgetxattr(
                    readonly.as_raw_fd(),
                    acl_name.as_ptr(),
                    data.as_mut_ptr().cast(),
                    data.len(),
                )
            };
            assert_eq!(n, acl.len() as isize);
            Some(data)
        } else {
            None
        };
        let mut readonly_plan = child_plan(&root);
        readonly_plan.input_cstring = CString::new(readonly_input.as_os_str().as_bytes()).unwrap();
        readonly_plan.input_path = readonly_input.clone();
        readonly_plan.final_output_path = root.join("library").join("readonly-output.mp4");
        readonly_plan.temp_output_path =
            crate::staging::path_for(&readonly_plan.final_output_path, "tmp");
        readonly_plan.temp_output_cstring =
            CString::new(readonly_plan.temp_output_path.as_os_str().as_bytes()).unwrap();
        let guard = Guard::start_under(&readonly_plan, &rollback, &root)
            .expect("read-only source with visible xattr");
        fs::copy(&readonly_input, &readonly_plan.temp_output_path).unwrap();
        guard
            .finish_fixture(&readonly_plan)
            .expect("preserve read-only metadata");
        assert!(!readonly_input.exists());
        let readonly_backup = fs::read_dir(&rollback)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| {
                path.extension().is_some_and(|ext| ext == "rollback")
                    && fs::metadata(path).unwrap().mode() & 0o7777 == 0o444
            })
            .unwrap();
        for path in [&readonly_plan.final_output_path, &readonly_backup] {
            let output = File::open(path).unwrap();
            let metadata = output.metadata().unwrap();
            assert_eq!(
                (metadata.uid(), metadata.gid(), metadata.mode() & 0o7777),
                (readonly_metadata.uid(), readonly_metadata.gid(), 0o444)
            );
            assert_eq!(
                (
                    metadata.atime(),
                    metadata.atime_nsec(),
                    metadata.mtime(),
                    metadata.mtime_nsec()
                ),
                (
                    readonly_metadata.atime(),
                    readonly_metadata.atime_nsec(),
                    readonly_metadata.mtime(),
                    readonly_metadata.mtime_nsec()
                )
            );
            let mut actual = [0u8; 64];
            let n = unsafe {
                libc::fgetxattr(
                    output.as_raw_fd(),
                    attr_name.as_ptr(),
                    actual.as_mut_ptr().cast(),
                    actual.len(),
                )
            };
            assert_eq!(n, value.len() as isize);
            assert_eq!(&actual[..n as usize], value);
            if let Some(expected) = &readonly_acl {
                let mut actual_acl = vec![0u8; expected.len()];
                let n = unsafe {
                    libc::fgetxattr(
                        output.as_raw_fd(),
                        acl_name.as_ptr(),
                        actual_acl.as_mut_ptr().cast(),
                        actual_acl.len(),
                    )
                };
                assert_eq!(n, expected.len() as isize);
                assert_eq!(&actual_acl, expected);
            }
            assert_eq!(fs::read(path).unwrap(), bytes);
        }

        let foreign_input = root.join("library").join("foreign.mp4");
        if foreign_input.exists() {
            let mut foreign_plan = child_plan(&root);
            foreign_plan.input_cstring =
                CString::new(foreign_input.as_os_str().as_bytes()).unwrap();
            foreign_plan.input_path = foreign_input.clone();
            foreign_plan.final_output_path = root.join("library").join("foreign-output.mp4");
            foreign_plan.temp_output_path =
                crate::staging::path_for(&foreign_plan.final_output_path, "tmp");
            foreign_plan.temp_output_cstring =
                CString::new(foreign_plan.temp_output_path.as_os_str().as_bytes()).unwrap();
            let foreign_metadata = fs::metadata(&foreign_input).unwrap();
            assert_ne!(foreign_metadata.uid(), unsafe { libc::geteuid() });
            assert_eq!(foreign_metadata.gid(), unsafe { libc::getegid() });
            assert_eq!(foreign_metadata.mode() & 0o7777, 0o644);
            let error = Guard::start_under(&foreign_plan, &rollback, &root)
                .err()
                .expect("unpreservable ownership must fail closed");
            assert!(format!("{error:#}").contains("preserving owner and group"));
            assert_eq!(fs::read(foreign_input).unwrap(), bytes);
            assert!(!foreign_plan.final_output_path.exists());
        }

        let input = root.join("library").join("foreign-equal.mp4");
        if input.exists() {
            let mut plan = child_plan(&root);
            plan.input_cstring = CString::new(input.as_os_str().as_bytes()).unwrap();
            plan.input_path = input.clone();
            plan.final_output_path = root.join("library").join("foreign-equal-output.mp4");
            plan.temp_output_path = crate::staging::path_for(&plan.final_output_path, "tmp");
            plan.temp_output_cstring =
                CString::new(plan.temp_output_path.as_os_str().as_bytes()).unwrap();
            let source = File::open(&input).unwrap();
            let source_hash = digest(&mut File::open(&input).unwrap()).unwrap();
            let original = source.metadata().unwrap();
            assert_ne!(original.uid(), unsafe { libc::geteuid() });
            assert_eq!(original.gid(), unsafe { libc::getegid() });
            assert_eq!(original.mode() & 0o7777, 0o666);
            let guard = Guard::start_under(&plan, &rollback, &root).unwrap();
            let retained = fs::read_dir(&rollback)
                .unwrap()
                .map(|e| e.unwrap().path())
                .find(|path| {
                    path.extension().is_some_and(|ext| ext == "rollback")
                        && fs::metadata(path).unwrap().mode() & 0o7777 == 0o666
                })
                .unwrap();
            let manifest = fs::read_dir(&rollback)
                .unwrap()
                .map(|e| e.unwrap().path())
                .filter(|path| path.extension().is_some_and(|ext| ext == "json"))
                .map(|path| serde_json::from_slice::<Value>(&fs::read(path).unwrap()).unwrap())
                .find(|value| value["original_uid"] == original.uid())
                .unwrap();
            assert_eq!(manifest["rollback_uid"], unsafe { libc::geteuid() });
            assert_eq!(manifest["expected_output_uid"], unsafe { libc::geteuid() });
            fs::copy(&input, &plan.temp_output_path).unwrap();
            guard.finish_fixture(&plan).unwrap();
            assert!(!input.exists());
            for path in [&retained, &plan.final_output_path] {
                let file = File::open(path).unwrap();
                let actual = file.metadata().unwrap();
                assert_eq!(
                    (actual.uid(), actual.gid(), actual.mode() & 0o7777),
                    (unsafe { libc::geteuid() }, original.gid(), 0o666)
                );
                assert_eq!(
                    (
                        actual.atime(),
                        actual.atime_nsec(),
                        actual.mtime(),
                        actual.mtime_nsec()
                    ),
                    (
                        original.atime(),
                        original.atime_nsec(),
                        original.mtime(),
                        original.mtime_nsec()
                    )
                );
                let mut value = [0u8; 32];
                let name = CString::new("user.dpn_foreign").unwrap();
                let n = unsafe {
                    libc::fgetxattr(
                        file.as_raw_fd(),
                        name.as_ptr(),
                        value.as_mut_ptr().cast(),
                        value.len(),
                    )
                };
                assert_eq!(&value[..n as usize], b"foreign-xattr");
                assert_eq!(digest(&mut File::open(path).unwrap()).unwrap(), source_hash);
            }
        }
    }

    #[test]
    fn guard_preserves_visible_metadata_without_root_or_sys_admin() {
        let Some((root, plan, _rollback)) = fixture() else {
            return;
        };
        let mut command;
        let mut hidden_trusted = false;
        if unsafe { libc::geteuid() } == 0 {
            if Command::new("setpriv").arg("--version").output().is_err() {
                eprintln!("skipping unprivileged test: setpriv unavailable");
                return;
            }
            fs::copy(
                &plan.input_path,
                root.path().join("library").join("foreign.mp4"),
            )
            .unwrap();
            let foreign = root.path().join("library").join("foreign.mp4");
            let foreign = CString::new(foreign.as_os_str().as_bytes()).unwrap();
            assert_eq!(unsafe { libc::chown(foreign.as_ptr(), 12345, 65534) }, 0);
            assert_eq!(unsafe { libc::chmod(foreign.as_ptr(), 0o644) }, 0);
            let foreign_equal = root.path().join("library").join("foreign-equal.mp4");
            fs::copy(&plan.input_path, &foreign_equal).unwrap();
            let file = File::open(&foreign_equal).unwrap();
            let name = CString::new("user.dpn_foreign").unwrap();
            let value = b"foreign-xattr";
            assert_eq!(
                unsafe {
                    libc::fsetxattr(
                        file.as_raw_fd(),
                        name.as_ptr(),
                        value.as_ptr().cast(),
                        value.len(),
                        0,
                    )
                },
                0
            );
            let path = CString::new(foreign_equal.as_os_str().as_bytes()).unwrap();
            assert_eq!(unsafe { libc::chown(path.as_ptr(), 12345, 65534) }, 0);
            assert_eq!(unsafe { libc::fchmod(file.as_raw_fd(), 0o666) }, 0);
            let source = File::open(&plan.input_path).unwrap();
            let hidden_name = CString::new("trusted.dpn_hidden").unwrap();
            let hidden_value = b"hidden";
            hidden_trusted = unsafe {
                libc::fsetxattr(
                    source.as_raw_fd(),
                    hidden_name.as_ptr(),
                    hidden_value.as_ptr().cast(),
                    hidden_value.len(),
                    0,
                )
            } == 0;
            for path in [
                root.path(),
                &root.path().join("library"),
                &root.path().join("rollback"),
                &plan.input_path,
            ] {
                let path = CString::new(path.as_os_str().as_bytes()).unwrap();
                assert_eq!(unsafe { libc::chown(path.as_ptr(), 65534, 65534) }, 0);
            }
            command = Command::new("setpriv");
            command
                .args([
                    "--reuid=65534",
                    "--regid=65534",
                    "--clear-groups",
                    "--no-new-privs",
                    "--",
                ])
                .arg(std::env::current_exe().unwrap());
        } else {
            command = Command::new(std::env::current_exe().unwrap());
        }
        let status = command
            .args([
                "--exact",
                "servarr::safe_replacement::tests::child_guard_runs_as_unprivileged_user",
                "--nocapture",
            ])
            .env("DPN_TEST_UNPRIVILEGED_ROOT", root.path())
            .status()
            .unwrap();
        assert!(status.success());
        if hidden_trusted {
            let output = File::open(&plan.final_output_path).unwrap();
            let name = CString::new("trusted.dpn_hidden").unwrap();
            let size = unsafe {
                libc::fgetxattr(output.as_raw_fd(), name.as_ptr(), std::ptr::null_mut(), 0)
            };
            assert_eq!(
                size, -1,
                "the unprivileged guard cannot preserve a hidden trusted xattr"
            );
            assert_eq!(
                std::io::Error::last_os_error().raw_os_error(),
                Some(libc::ENODATA)
            );
        }
    }

    #[test]
    fn concurrent_guard_process_cannot_reach_staging_checks() {
        use std::io::BufRead;
        use std::process::Stdio;
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let original = fs::read(&plan.input_path).unwrap();
        let mut child = Command::new(std::env::current_exe().unwrap())
            .args([
                "--exact",
                "servarr::safe_replacement::tests::child_holds_guard_lock",
                "--nocapture",
            ])
            .env("DPN_TEST_GUARD_LOCK_ROOT", root.path())
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .unwrap();
        let mut stdout = std::io::BufReader::new(child.stdout.take().unwrap());
        let mut line = String::new();
        loop {
            line.clear();
            assert_ne!(
                stdout.read_line(&mut line).unwrap(),
                0,
                "guard child exited before locking"
            );
            if line.contains("DPN_GUARD_READY") {
                break;
            }
        }
        fs::write(&plan.temp_output_path, b"do not overwrite").unwrap();
        let error = Guard::start_under(&plan, &rollback, root.path())
            .err()
            .expect("second guard must fail");
        assert!(format!("{error:#}").contains("locked by another job"));
        let second_input = plan.input_path.with_file_name("other.mp4");
        fs::copy(&plan.input_path, &second_input).unwrap();
        let mut other_plan = plan.clone();
        other_plan.input_cstring = CString::new(second_input.as_os_str().as_bytes()).unwrap();
        other_plan.input_path = second_input;
        let error = Guard::start_under(&other_plan, &rollback, root.path())
            .err()
            .expect("directory lock must protect common staging paths");
        assert!(format!("{error:#}").contains("directory is locked"));
        assert_eq!(
            fs::read(&plan.temp_output_path).unwrap(),
            b"do not overwrite"
        );
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        child.stdin.take().unwrap().write_all(b"x").unwrap();
        assert!(child.wait().unwrap().success());
    }

    #[test]
    fn preserves_filesystem_metadata_in_candidate_and_backup() {
        use std::os::unix::fs::PermissionsExt;
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        fs::set_permissions(&plan.input_path, fs::Permissions::from_mode(0o640)).unwrap();
        let source = File::open(&plan.input_path).unwrap();
        let set_attr = |name: &str, bytes: &[u8]| {
            let name = CString::new(name).unwrap();
            (unsafe {
                libc::fsetxattr(
                    source.as_raw_fd(),
                    name.as_ptr(),
                    bytes.as_ptr().cast(),
                    bytes.len(),
                    0,
                )
            }) == 0
        };
        assert!(set_attr("user.dpn_test", b"synthetic-xattr"));
        let trusted = set_attr("trusted.dpn_test", b"privileged-xattr");
        let mut acl = 2u32.to_le_bytes().to_vec();
        for (tag, perm, id) in [
            (1u16, 6u16, u32::MAX),
            (2, 4, 12345),
            (4, 4, u32::MAX),
            (16, 4, u32::MAX),
            (32, 0, u32::MAX),
        ] {
            acl.extend(tag.to_le_bytes());
            acl.extend(perm.to_le_bytes());
            acl.extend(id.to_le_bytes());
        }
        let has_acl = set_attr("system.posix_acl_access", &acl);
        eprintln!("synthetic metadata coverage: trusted_xattr={trusted}, posix_acl={has_acl}");
        let original = source.metadata().unwrap();
        let guard = Guard::start_under(&plan, &rollback, root.path()).unwrap();
        fs::copy(&plan.input_path, &plan.temp_output_path).unwrap();
        fs::set_permissions(&plan.temp_output_path, fs::Permissions::from_mode(0o600)).unwrap();
        guard.finish_fixture(&plan).unwrap();
        let retained = fs::read_dir(&rollback)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
            .unwrap();
        for path in [&plan.final_output_path, &retained] {
            let file = File::open(path).unwrap();
            let m = file.metadata().unwrap();
            assert_eq!(
                (m.uid(), m.gid(), m.mode() & 0o7777),
                (original.uid(), original.gid(), original.mode() & 0o7777)
            );
            assert_eq!(
                (m.atime(), m.atime_nsec(), m.mtime(), m.mtime_nsec()),
                (
                    original.atime(),
                    original.atime_nsec(),
                    original.mtime(),
                    original.mtime_nsec()
                )
            );
            let get_attr = |name: &str| {
                let name = CString::new(name).unwrap();
                let n = unsafe {
                    libc::fgetxattr(file.as_raw_fd(), name.as_ptr(), std::ptr::null_mut(), 0)
                };
                assert!(n >= 0);
                let mut buf = vec![0u8; n as usize];
                assert_eq!(
                    unsafe {
                        libc::fgetxattr(
                            file.as_raw_fd(),
                            name.as_ptr(),
                            buf.as_mut_ptr().cast(),
                            buf.len(),
                        )
                    },
                    n
                );
                buf
            };
            assert_eq!(get_attr("user.dpn_test"), b"synthetic-xattr");
            if trusted {
                assert_eq!(get_attr("trusted.dpn_test"), b"privileged-xattr");
            }
            if has_acl {
                assert_eq!(get_attr("system.posix_acl_access"), acl);
            }
        }
        let manifest = fs::read_dir(&rollback)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "json"))
            .unwrap();
        let metadata: Value = serde_json::from_slice(&fs::read(manifest).unwrap()).unwrap();
        assert_eq!(metadata["uid"], original.uid());
        assert_eq!(metadata["mode"], original.mode() & 0o7777);
        assert_eq!(metadata["sha256"].as_str().unwrap().len(), 64);
        assert!(metadata["xattrs"]
            .as_array()
            .unwrap()
            .iter()
            .any(
                |attribute| attribute["name_hex"] == "757365722e64706e5f74657374"
                    && attribute["value_hex"] == "73796e7468657469632d7861747472"
            ));
        assert_eq!(
            metadata["ctime_informational"],
            serde_json::json!([original.ctime(), original.ctime_nsec()])
        );
    }

    #[test]
    fn symlinked_rollback_directory_is_rejected() {
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let link = root.path().join("link");
        std::os::unix::fs::symlink(&rollback, &link).unwrap();
        let original = fs::read(&plan.input_path).unwrap();
        assert!(Guard::start_under(&plan, &link, root.path()).is_err());
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        assert_eq!(fs::read_dir(&rollback).unwrap().count(), 0);
    }

    #[test]
    fn backup_errors_and_existing_paths_never_replace_or_delete() {
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let original = fs::read(&plan.input_path).unwrap();
        assert!(Guard::start_under(&plan, &rollback.join("missing"), root.path()).is_err());
        fs::write(&plan.temp_output_path, b"sentinel").unwrap();
        assert!(Guard::start_under(&plan, &rollback, root.path()).is_err());
        assert_eq!(fs::read(&plan.temp_output_path).unwrap(), b"sentinel");
        fs::remove_file(&plan.temp_output_path).unwrap();
        fs::write(&plan.final_output_path, b"destination").unwrap();
        assert!(Guard::start_under(&plan, &rollback, root.path()).is_err());
        assert_eq!(fs::read(&plan.final_output_path).unwrap(), b"destination");
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        assert_eq!(fs::read_dir(&rollback).unwrap().count(), 0);
    }
}
