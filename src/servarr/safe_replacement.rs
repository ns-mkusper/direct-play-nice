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
use std::process::{Command, Stdio};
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

fn probe(path: &Path) -> Result<Value> {
    let output = Command::new("ffprobe")
        .args([
            "-v",
            "error",
            "-show_streams",
            "-show_chapters",
            "-show_format",
            "-of",
            "json",
        ])
        .arg(path)
        .output()
        .context("running ffprobe for strict preservation")?;
    if !output.status.success() || !output.stderr.is_empty() {
        bail!("ffprobe could not reliably inspect {:?}", path);
    }
    serde_json::from_slice(&output.stdout).context("parsing ffprobe inventory")
}

fn decode_video_and_audio(path: &Path) -> Result<()> {
    let mut child = Command::new("ffmpeg")
        .args([
            "-nostdin",
            "-hide_banner",
            "-v",
            "error",
            "-xerror",
            "-threads",
            "1",
            "-filter_threads",
            "1",
            "-filter_complex_threads",
            "1",
            "-err_detect",
            "explode",
            "-i",
        ])
        .arg(path)
        .args([
            "-map",
            "0:v?",
            "-map",
            "0:a?",
            "-threads",
            "1",
            "-abort_on",
            "empty_output_stream",
            "-f",
            "null",
            "-",
        ])
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .context("running ffmpeg for strict video/audio decode")?;
    let Some(mut stderr) = child.stderr.take() else {
        let _ = child.kill();
        let _ = child.wait();
        bail!("capturing ffmpeg decode errors failed");
    };
    let error_bytes = match std::io::copy(&mut stderr, &mut std::io::sink()) {
        Ok(bytes) => bytes,
        Err(error) => {
            let _ = child.kill();
            let _ = child.wait();
            return Err(error).context("reading ffmpeg decode errors");
        }
    };
    let status = child.wait().context("waiting for ffmpeg decode")?;
    // Some decoders report errors but still return a successful process status.
    if !status.success() || error_bytes != 0 {
        bail!("strict full video/audio decode failed for {:?} (status {status}, {error_bytes} bytes of error output)", path);
    }
    Ok(())
}

fn tag<'a>(stream: &'a Value, key: &str) -> Option<&'a str> {
    stream
        .get("tags")?
        .as_object()?
        .iter()
        .find(|(k, _)| k.eq_ignore_ascii_case(key))
        .and_then(|(_, v)| v.as_str())
}

fn stream_key(stream: &Value) -> Result<String> {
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
    Ok(format!(
        "{:?}",
        (
            kind,
            tag(stream, "language"),
            tag(stream, "title"),
            disposition,
            channels
        )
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

fn compare_inventory(source: &Value, candidate: &Value) -> Result<()> {
    compare_format(source, candidate)?;
    let streams = |value: &Value| -> Result<Vec<(String, Value)>> {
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
        for stream in streams {
            let key = stream_key(stream)?;
            if !keys.insert(key.clone()) {
                bail!("ambiguous duplicate streams in strict mode");
            }
            result.push((key, stream.clone()));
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
    let source_streams = streams(source)?;
    let output_streams = streams(candidate)?;
    if source_streams.len() != output_streams.len() {
        bail!("media stream count changed");
    }
    for ((source_key, source_stream), (output_key, output_stream)) in
        source_streams.iter().zip(&output_streams)
    {
        if source_key != output_key {
            bail!("media stream metadata, disposition or channel count changed: {source_key:?} vs {output_key:?}");
        }
        let expected_tags = normalized_tags(source_stream.get("tags"), true)?;
        let actual_tags = normalized_tags(output_stream.get("tags"), true)?;
        for (key, value) in expected_tags {
            if actual_tags.get(&key) != Some(&value) {
                bail!("media stream metadata {key:?} was not preserved");
            }
        }
        for field in [
            "sample_aspect_ratio",
            "color_range",
            "color_space",
            "color_transfer",
            "color_primaries",
            "chroma_location",
            "field_order",
            "side_data_list",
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

pub(crate) struct Guard {
    source: File,
    source_dir: File,
    source_path: PathBuf,
    identity: Identity,
    hash: [u8; 32],
    inventory: Value,
    metadata: FileMetadata,
    rollback_uid: u32,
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
        let mut source = OpenOptions::new()
            .read(true)
            .custom_flags(libc::O_NOFOLLOW | libc::O_CLOEXEC)
            .open(&plan.input_path)
            .context("opening guarded source")?;
        FileExt::try_lock_exclusive(&source).context("guarded source is locked by another job")?;
        check_filesystem(&source)?;
        let metadata = source.metadata()?;
        if !metadata.is_file() {
            bail!("guarded source must be a regular file");
        }
        let source_id = identity(&metadata);
        if identity(&fs::symlink_metadata(&plan.input_path)?) != source_id {
            bail!("guarded source changed while acquiring lock");
        }
        FileExt::try_lock_exclusive(&source_dir)
            .context("guarded source directory is locked by another job")?;
        absent(&plan.temp_output_path)?;
        absent(&crate::staging::path_for(&plan.final_output_path, "conv").with_extension("mp4"))?;
        absent(&crate::staging::path_for(&plan.temp_output_path, "ocr"))?;
        absent(&plan.backup_path)?;
        if plan.final_output_path != plan.input_path {
            absent(&plan.final_output_path)?;
        }
        let source_metadata = FileMetadata::capture(&source)?;
        let inventory = probe(&plan.input_path)?;
        // Comparing an inventory with itself also rejects unsupported and ambiguous tracks.
        compare_inventory(&inventory, &inventory)?;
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
        std::io::copy(&mut source, &mut backup).context("copying original to rollback")?;
        backup.flush()?;
        backup.sync_all().context("syncing rollback data")?;
        let backup_hash = digest(&mut backup)?;
        let source_hash = digest(&mut source)?;
        if backup_hash != source_hash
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
            metadata: source_metadata,
            rollback_uid,
        })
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
        let mut candidate = OpenOptions::new()
            .read(true)
            .custom_flags(libc::O_NOFOLLOW)
            .open(&plan.temp_output_path)?;
        check_filesystem(&candidate)?;
        if !candidate.metadata()?.is_file() {
            bail!("candidate is not a regular file");
        }
        let candidate_id = identity(&candidate.metadata()?);
        let candidate_hash = digest(&mut candidate)?;
        compare_inventory(&self.inventory, &probe(&plan.temp_output_path)?)?;
        decode_video_and_audio(&plan.temp_output_path)?;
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
        let input = source_dir.join("source.mp4");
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

    fn inventory() -> Value {
        serde_json::json!({"streams": [
            {"codec_type": "video", "codec_name": "h264", "disposition": {"default": 1, "forced": 0, "attached_pic": 0}, "start_time": "0", "duration": "1"},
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
        guard.finish(&plan).unwrap();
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
        let error = guard.finish(&plan).unwrap_err();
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
        assert!(guard.finish(&plan).is_err());
        assert!(!plan.final_output_path.exists());
        assert!(plan.input_path.exists());
        assert_eq!(fs::read_dir(&rollback).unwrap().count(), 4);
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
        let error = guard.finish(&plan).unwrap_err();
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
        assert!(guard.finish(&plan).is_err());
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
        guard.finish(&plan).unwrap();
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
            let error = guard.finish(&plan).unwrap_err();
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
        }
    }

    #[test]
    fn dropped_container_title_is_rejected_without_removing_original() {
        let Some((root, plan, rollback)) = fixture() else {
            return;
        };
        let tagged = plan.input_path.with_file_name("tagged.mp4");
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
        let error = guard.finish(&plan).unwrap_err();
        assert!(format!("{error:#}").contains("container metadata"));
        assert_eq!(fs::read(&plan.input_path).unwrap(), original);
        assert!(!plan.final_output_path.exists());
    }

    fn child_plan(root: &Path) -> ReplacePlan {
        let library = root.join("library");
        let input = library.join("source.mp4");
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
        guard.finish(&plan).unwrap();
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
            .finish(&readonly_plan)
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
            guard.finish(&plan).unwrap();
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
        guard.finish(&plan).unwrap();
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
