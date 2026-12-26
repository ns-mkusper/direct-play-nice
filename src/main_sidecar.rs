//! Sidecar subtitle utilities for writing OCR outputs and handling subtitle post-processing tasks.

use anyhow::{Context, Result};
use log::{debug, info, warn};
use std::collections::HashMap;
use std::ffi::CStr;
use std::fs;
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};

use crate::{subtitle_ocr, OcrEngine, OcrFormat, SubMode, SubtitleFailurePolicy};

pub(super) struct OcrSidecarRequest<'a> {
    pub(super) input_file: &'a CStr,
    pub(super) mux_source_file: &'a CStr,
    pub(super) output_file: &'a CStr,
    pub(super) sub_mode: SubMode,
    pub(super) default_ocr_language: Option<&'a str>,
    pub(super) ocr_engine: OcrEngine,
    pub(super) ocr_format: OcrFormat,
    pub(super) ocr_external_command: Option<&'a str>,
    pub(super) ocr_write_srt_sidecar: bool,
    pub(super) ocr_stream_filter: &'a subtitle_ocr::OcrStreamFilter,
    pub(super) subtitle_failure_policy: SubtitleFailurePolicy,
}

pub(super) fn post_process_ocr_subtitles(request: OcrSidecarRequest<'_>) -> Result<bool> {
    let OcrSidecarRequest {
        input_file,
        mux_source_file,
        output_file,
        sub_mode,
        default_ocr_language,
        ocr_engine,
        ocr_format,
        ocr_external_command,
        ocr_write_srt_sidecar,
        ocr_stream_filter,
        subtitle_failure_policy,
    } = request;

    if matches!(sub_mode, SubMode::Skip) {
        return Ok(false);
    }

    let ocr_work_dir = OcrWorkDir::create()?;

    let tracks = subtitle_ocr::convert_bitmap_subtitles(
        input_file,
        ocr_work_dir.path(),
        subtitle_ocr::OcrOptions {
            sub_mode,
            default_language: default_ocr_language,
            ocr_engine,
            ocr_format,
            ocr_external_command,
            stream_filter: ocr_stream_filter,
            failure_policy: subtitle_failure_policy,
        },
    )?;
    if tracks.is_empty() {
        info!("No bitmap subtitle tracks required OCR; no OCR mux output was produced.");
        return Ok(false);
    }

    subtitle_ocr::mux_text_tracks_from(mux_source_file, output_file, &tracks)?;
    write_ocr_srt_sidecars(output_file, &tracks, ocr_write_srt_sidecar)?;

    Ok(true)
}

struct OcrWorkDir {
    path: PathBuf,
}

static OCR_WORK_DIR_COUNTER: AtomicU64 = AtomicU64::new(0);

impl OcrWorkDir {
    fn create() -> Result<Self> {
        let mut path = std::env::temp_dir();
        let now = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .map(|d| d.as_millis())
            .unwrap_or(0);
        let nonce = OCR_WORK_DIR_COUNTER.fetch_add(1, Ordering::Relaxed);
        path.push(format!(
            "direct-play-nice-ocr-{}-{}-{}",
            std::process::id(),
            now,
            nonce
        ));
        fs::create_dir(&path)
            .with_context(|| format!("creating OCR temporary directory '{}'", path.display()))?;
        Ok(Self { path })
    }

    fn path(&self) -> &Path {
        &self.path
    }
}

impl Drop for OcrWorkDir {
    fn drop(&mut self) {
        if std::env::var("DPN_OCR_KEEP_WORK_DIR")
            .ok()
            .map(|v| {
                matches!(
                    v.trim().to_ascii_lowercase().as_str(),
                    "1" | "true" | "yes" | "on"
                )
            })
            .unwrap_or(false)
        {
            debug!(
                "Keeping OCR temporary directory '{}' due to DPN_OCR_KEEP_WORK_DIR",
                self.path.display()
            );
            return;
        }
        if let Err(err) = fs::remove_dir_all(&self.path) {
            debug!(
                "Failed to clean OCR temporary directory '{}': {}",
                self.path.display(),
                err
            );
        }
    }
}

fn sanitize_sidecar_language(language: &str) -> String {
    let normalized: String = language
        .trim()
        .to_ascii_lowercase()
        .chars()
        .filter(|ch| ch.is_ascii_alphanumeric() || *ch == '-' || *ch == '_')
        .collect();
    if normalized.is_empty() {
        "und".to_string()
    } else {
        normalized
    }
}

pub(super) fn sidecar_path_for_track(
    output_path: &Path,
    language: &str,
    language_occurrence: usize,
) -> PathBuf {
    let parent = output_path.parent().unwrap_or_else(|| Path::new("."));
    let stem = output_path
        .file_stem()
        .and_then(|value| value.to_str())
        .unwrap_or("output");
    let suffix = if language_occurrence <= 1 {
        format!("{stem}.{language}.srt")
    } else {
        format!("{stem}.{language}.{language_occurrence}.srt")
    };
    parent.join(suffix)
}

pub(super) fn write_ocr_srt_sidecars(
    output_file: &CStr,
    tracks: &[subtitle_ocr::OcrSubtitleTrack],
    enabled: bool,
) -> Result<()> {
    if !enabled || tracks.is_empty() {
        return Ok(());
    }

    let output_path = PathBuf::from(output_file.to_string_lossy().into_owned());
    let mut language_counts: HashMap<String, usize> = HashMap::new();

    for track in tracks {
        if !matches!(track.format, OcrFormat::Srt) {
            warn!(
                "Skipping OCR sidecar write for '{}' because format is {:?} (SRT required).",
                track.subtitle_path.display(),
                track.format
            );
            continue;
        }

        let language = sanitize_sidecar_language(&track.language);
        let occurrence = {
            let count = language_counts.entry(language.clone()).or_insert(0);
            *count += 1;
            *count
        };
        let sidecar_path = sidecar_path_for_track(&output_path, &language, occurrence);
        let source = subtitle_ocr::sidecar_source_for(&track.subtitle_path);
        fs::copy(&source, &sidecar_path).with_context(|| {
            format!(
                "writing OCR sidecar '{}' from '{}'",
                sidecar_path.display(),
                track.subtitle_path.display()
            )
        })?;
        info!(
            "Wrote OCR sidecar subtitle '{}' (language={}, source='{}').",
            sidecar_path.display(),
            language,
            track.subtitle_path.display()
        );
    }

    Ok(())
}
