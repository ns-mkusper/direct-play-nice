//! High-level conversion orchestration from parsed arguments through planning, probing, and execution.

use std::fs;

use anyhow::{anyhow, bail, Context, Result};
use clap::ArgMatches;
use log::{debug, info, warn};
use rsmpeg::ffi;

use crate::config;
use crate::config_merge::apply_config_overrides;
use crate::devices::{self, ContainerFormat, StreamingDevice};
use crate::ffmpeg_utils::{cstr_to_path_buf, path_to_cstring, Args, StreamingDeviceSelection};
use crate::gpu::{gather_probe_json, print_probe, print_probe_codecs};
use crate::logging::log_relevant_env;
use crate::main_probe::{gather_streams_info_json, print_streams_info};
use crate::main_retry::{
    cleanup_partial_output, handle_hw_encoder_init_error, handle_hw_profile_mismatch,
    retry_with_software_encoder,
};
use crate::main_sidecar::{post_process_ocr_subtitles, OcrSidecarRequest};
use crate::plex;
use crate::servarr;
use crate::servarr::{ArgsView as ServeArrArgsView, IntegrationPreparation, ReplacePlan};
use crate::subtitle_ocr;
use crate::throttle::acquire_slot;
use crate::transcoder::app::app_convert::ConversionParams;
use crate::transcoder::convert_video_file;
use crate::transcoder::dry_run::{DryRunAction, DryRunReport, SourceHandling};
use crate::transcoder::h264::{DecoderError, HwEncoderInitError, HwProfileLevelMismatch};
use crate::transcoder::helpers::{describe_bitrate, describe_resolution, devices_support_codec};
use crate::transcoder::pipeline::{
    assess_direct_play_compatibility, AudioDecodeErrorLimits, CudaResizeInputNotCuda,
    DirectPlayConstraints, StrictVideoTimingError,
};
use crate::transcoder::quality::{QualityLimits, VideoCodecPreference};
use crate::transcoder::verification::{validate_output_file, OutputValidationOptions};
use crate::transcoder::ConversionOutcome;
use crate::types::{OcrFormat, OutputFormat, ResizeBackend};

fn should_retry_software_resize(err: &anyhow::Error, backend: ResizeBackend, strict: bool) -> bool {
    !strict
        && backend == ResizeBackend::Auto
        && err.downcast_ref::<CudaResizeInputNotCuda>().is_some()
}

fn skip_h264_retry(err: &anyhow::Error, strict: bool) -> bool {
    strict
        || err.downcast_ref::<CudaResizeInputNotCuda>().is_some()
        || err.downcast_ref::<StrictVideoTimingError>().is_some()
}

pub(crate) fn run(mut args: Args, matches_snapshot: ArgMatches) -> Result<()> {
    let plex_refresher = prepare_runtime_configuration(&mut args, &matches_snapshot)?;
    if args.dry_run {
        enable_dry_run(&mut args);
    }
    if maybe_handle_probe_modes(&args)? {
        return Ok(());
    }
    if args.servarr_strict_preservation != args.servarr_rollback_dir.is_some() {
        bail!(
            "--servarr-strict-preservation and --servarr-rollback-dir must be configured together"
        );
    }
    if args.servarr_strict_preservation {
        if cfg!(not(target_os = "linux")) {
            bail!("strict Servarr preservation is supported only on Linux");
        }
        if args.servarr_language_audit
            || args.servarr_language_check
            || args.servarr_untagged_audio_language.is_some()
            || args.servarr_untagged_subtitle_language.is_some()
        {
            bail!("strict Servarr preservation cannot run language audit, language check or pre-conversion retagging");
        }
        if args.ocr_write_srt_sidecar {
            bail!("strict Servarr preservation does not support OCR sidecar writes");
        }
    }
    if args.servarr_language_audit {
        return run_servarr_language_audit(&args);
    }

    let servarr_preparation = prepare_servarr(&args)?;
    if let IntegrationPreparation::Skip { reason } = &servarr_preparation {
        info!("{}", reason);
        return Ok(());
    }
    if args.servarr_strict_preservation
        && matches!(servarr_preparation, IntegrationPreparation::None)
    {
        bail!("strict Servarr preservation requires a Servarr replacement plan, not explicit CLI paths");
    }
    log_servarr_context(&servarr_preparation);

    let base_args = args.clone();
    run_batch(base_args, servarr_preparation, plex_refresher)
}

/// Turns every write path off for this process: Servarr language actions run in
/// their own dry-run mode, DPN's language cache is read-only, and conversion
/// stops after planning (see `run_conversion`).
fn enable_dry_run(args: &mut Args) {
    args.servarr_language_dry_run = true;
    servarr::disable_cache_writes();
    info!("Dry run enabled: no file will be written, renamed, or deleted.");
}

/// Loads optional file config, applies precedence merge, and creates Plex side-effect policy.
fn prepare_runtime_configuration(
    args: &mut Args,
    matches_snapshot: &ArgMatches,
) -> Result<Option<plex::PlexRefresher>> {
    let loaded_config = config::load(args.config_file.as_deref())?;
    log_config_source(&loaded_config);
    if let Some((cfg, _)) = &loaded_config {
        // Apply config only when the user did not set the same option explicitly.
        apply_config_overrides(args, cfg, matches_snapshot);
    }
    let config_plex = loaded_config
        .as_ref()
        .and_then(|(cfg, _)| cfg.plex.as_ref());
    plex::PlexRefresher::from_sources(
        config_plex,
        args.plex_refresh,
        args.plex_url.as_deref(),
        args.plex_token.as_deref(),
        args.plex_remove_replaced_versions,
    )
}

/// Emits user-visible information about where runtime configuration was loaded from.
fn log_config_source(loaded_config: &Option<(config::Config, config::ConfigSource)>) {
    if loaded_config.is_none() {
        warn!(
            "No direct-play-nice configuration found. Falling back to CLI defaults; set {} or place config.toml under ~/.config/direct-play-nice/ to override.",
            config::CONFIG_ENV_VAR
        );
        return;
    }
    if let Some((_, source)) = loaded_config {
        match source {
            config::ConfigSource::Cli(path) => {
                info!("Loaded configuration from '{}'.", path.display());
            }
            config::ConfigSource::Env(path) => {
                info!(
                    "Loaded configuration from '{}' (via {}).",
                    path.display(),
                    config::CONFIG_ENV_VAR
                );
            }
            config::ConfigSource::Default(path) => {
                info!("Loaded configuration from '{}'.", path.display());
            }
        }
    }
}

/// Handles all probe-only command branches. Returns true when execution should stop early.
fn maybe_handle_probe_modes(args: &Args) -> Result<bool> {
    if args.probe_streams {
        handle_probe_streams(args)?;
        return Ok(true);
    }
    if args.probe_ocr_fixtures.is_some() {
        handle_probe_ocr_fixtures(args)?;
        return Ok(true);
    }
    if args.probe_hw || args.probe_codecs {
        handle_probe_hw_codecs(args)?;
        return Ok(true);
    }
    Ok(false)
}

/// Prints stream-level introspection data in user-selected output format.
fn handle_probe_streams(args: &Args) -> Result<()> {
    let input = args
        .input_file
        .as_ref()
        .context("<INPUT_FILE> required for --probe-streams")?;
    match args.output {
        OutputFormat::Json => {
            let j = gather_streams_info_json(input.as_c_str(), args.streams_filter)?;
            println!("{}", serde_json::to_string_pretty(&j)?);
        }
        OutputFormat::Text => {
            print_streams_info(input.as_c_str(), args.streams_filter)?;
        }
    }
    Ok(())
}

/// Runs OCR fixture evaluation and prints a report in text/JSON form.
fn handle_probe_ocr_fixtures(args: &Args) -> Result<()> {
    let fixture_dir = args
        .probe_ocr_fixtures
        .as_deref()
        .context("--probe-ocr-fixtures requires a directory path")?;
    let report = crate::subtitle_ocr::evaluate_ocr_fixture_accuracy(fixture_dir, args.ocr_engine)?;
    match args.output {
        OutputFormat::Json => {
            println!("{}", serde_json::to_string_pretty(&report)?);
        }
        OutputFormat::Text => {
            println!(
                "{}",
                crate::subtitle_ocr::render_ocr_fixture_report_markdown(&report)
            );
        }
    }
    Ok(())
}

/// Prints hardware and codec inventory probes, optionally in JSON form.
fn handle_probe_hw_codecs(args: &Args) -> Result<()> {
    let want_json = args.probe_json || matches!(args.output, OutputFormat::Json);
    if want_json {
        let summary = gather_probe_json(
            args.only_video,
            args.only_hw,
            args.probe_hw,
            args.probe_codecs,
        );
        println!("{}", serde_json::to_string_pretty(&summary)?);
    } else {
        if args.probe_hw {
            print_probe();
        }
        if args.probe_codecs {
            print_probe_codecs(args.only_video, args.only_hw);
        }
    }
    Ok(())
}

fn servarr_untagged_retag_options(args: &Args) -> servarr::UntaggedRetagOptions {
    servarr::UntaggedRetagOptions {
        audio_language: servarr::parse_language_list(
            args.servarr_untagged_audio_language.as_deref(),
        )
        .into_iter()
        .next(),
        subtitle_language: servarr::parse_language_list(
            args.servarr_untagged_subtitle_language.as_deref(),
        )
        .into_iter()
        .next(),
        dry_run: args.servarr_language_dry_run,
    }
}

fn parse_optional_i64_list(raw: Option<&str>) -> Result<Vec<i64>> {
    let Some(raw) = raw else {
        return Ok(Vec::new());
    };
    raw.split([',', ';', '|', ' '])
        .map(str::trim)
        .filter(|part| !part.is_empty())
        .map(|part| {
            part.parse::<i64>()
                .with_context(|| format!("parsing Servarr audit episode id '{part}'"))
        })
        .collect()
}

fn run_servarr_language_audit(args: &Args) -> Result<()> {
    let requirements = servarr::LanguageRequirements {
        enabled: true,
        audio: servarr::parse_language_list(args.required_audio_languages.as_deref()),
        subtitles: servarr::parse_language_list(args.required_subtitle_languages.as_deref()),
    };
    if !requirements.is_effective() {
        bail!("--servarr-language-audit requires --required-audio-languages and/or --required-subtitle-languages");
    }
    let audit_kind = if args.servarr_api_url.as_deref().is_some_and(|url| {
        url.to_ascii_lowercase().contains("7878") || url.to_ascii_lowercase().contains("radarr")
    }) {
        servarr::IntegrationKind::Radarr
    } else {
        servarr::IntegrationKind::Sonarr
    };
    servarr::set_no_candidate_max_cooldown_days(
        args.servarr_language_audit_no_candidate_max_cooldown_days,
    );
    let summary = servarr::run_language_audit(
        audit_kind,
        &servarr::ApiSettings {
            url: args.servarr_api_url.clone(),
            api_key: args.servarr_api_key.clone(),
        },
        &requirements,
        servarr::RedownloadOptions {
            dry_run: args.servarr_language_dry_run,
            candidate_policy: args.servarr_language_candidate_policy,
        },
        servarr::AuditOptions {
            scope: args.servarr_language_audit_scope,
            lookback_days: args.servarr_language_audit_lookback_days,
            max_searches: args.servarr_language_audit_max_searches,
            no_candidate_cooldown_days: args.servarr_language_audit_no_candidate_cooldown_days,
            latest_missing_no_candidate_cooldown_days: args
                .servarr_language_audit_latest_missing_no_candidate_cooldown_days,
            stale_queue_days: args.servarr_language_audit_stale_queue_days,
            stale_queue_max_removals: args.servarr_language_audit_stale_queue_max_removals,
            episode_ids: parse_optional_i64_list(
                args.servarr_language_audit_episode_ids.as_deref(),
            )?,
            untagged_retag: servarr_untagged_retag_options(args),
        },
    )?;
    info!("Servarr language audit summary: {:?}", summary);
    Ok(())
}

/// Computes Servarr integration strategy based on CLI and process environment.
fn prepare_servarr(args: &Args) -> Result<IntegrationPreparation> {
    let streaming_devices = resolve_streaming_devices(args.streaming_devices.as_deref())?;
    let servarr_view = ServeArrArgsView {
        has_input: args.input_file.is_some(),
        has_output: args.output_file.is_some(),
        output_extension_override: args.servarr_output_extension.as_deref(),
        streaming_devices: &streaming_devices,
        desired_suffix: &args.servarr_output_suffix,
        desired_video_quality: servarr_filename_video_quality(args),
        language_requirements: servarr::LanguageRequirements {
            enabled: args.servarr_language_check,
            audio: servarr::parse_language_list(args.required_audio_languages.as_deref()),
            subtitles: servarr::parse_language_list(args.required_subtitle_languages.as_deref()),
        },
        untagged_retag: servarr_untagged_retag_options(args),
        api_settings: servarr::ApiSettings {
            url: args.servarr_api_url.clone(),
            api_key: args.servarr_api_key.clone(),
        },
        redownload_options: servarr::RedownloadOptions {
            dry_run: args.servarr_language_dry_run,
            candidate_policy: args.servarr_language_candidate_policy,
        },
    };
    servarr::prepare_from_env(servarr_view)
}

/// Computes the quality token Servarr replacement paths should use.
///
/// Explicit `--video-quality` values win; otherwise, mirror the effective
/// device-cap quality so downscaled replacements do not keep a misleading
/// source-resolution filename token.
fn servarr_filename_video_quality(args: &Args) -> crate::transcoder::VideoQuality {
    use crate::devices::Resolution;
    use crate::transcoder::VideoQuality;

    if args.video_quality != VideoQuality::MatchSource {
        return args.video_quality;
    }

    let selections = args
        .streaming_devices
        .clone()
        .unwrap_or_else(|| vec![StreamingDeviceSelection::All]);

    let mut streaming_devices: Vec<&StreamingDevice> = if selections
        .iter()
        .any(|selection| matches!(selection, StreamingDeviceSelection::All))
    {
        devices::STREAMING_DEVICES.iter().collect()
    } else {
        selections
            .into_iter()
            .flat_map(|selection| match selection {
                StreamingDeviceSelection::Model(device) => vec![device],
                StreamingDeviceSelection::Family(family) => devices::devices_for_family(family),
                StreamingDeviceSelection::All => Vec::new(),
            })
            .collect()
    };

    streaming_devices.sort_by_key(|device| device.model);
    streaming_devices.dedup_by_key(|device| device.model);

    let Ok(resolved_profile) = devices::resolve_target_profile(&streaming_devices) else {
        return VideoQuality::MatchSource;
    };

    match resolved_profile.max_resolution {
        Resolution::Resolution480p => VideoQuality::P480,
        Resolution::Resolution720p => VideoQuality::P720,
        Resolution::Resolution1080p => VideoQuality::P1080,
        Resolution::Resolution1440p => VideoQuality::P1440,
        Resolution::Resolution2160p => VideoQuality::P2160,
    }
}

/// Logs Servarr-related environment context for replacement/batch runs.
fn log_servarr_context(servarr_preparation: &IntegrationPreparation) {
    match servarr_preparation {
        IntegrationPreparation::Replace(plan) => {
            log_relevant_env(plan.kind);
        }
        IntegrationPreparation::Batch(plans) => {
            if let Some(first) = plans.first() {
                log_relevant_env(first.kind);
            }
        }
        _ => {}
    }
}

fn resolve_streaming_devices(
    selections: Option<&[StreamingDeviceSelection]>,
) -> Result<Vec<&'static StreamingDevice>> {
    let selections = selections.unwrap_or(&[]);
    let mut resolved: Vec<&StreamingDevice> = if selections.is_empty()
        || selections
            .iter()
            .any(|selection| matches!(selection, StreamingDeviceSelection::All))
    {
        devices::STREAMING_DEVICES.iter().collect()
    } else {
        selections
            .iter()
            .flat_map(|selection| match selection {
                StreamingDeviceSelection::Model(device) => vec![*device],
                StreamingDeviceSelection::Family(family) => devices::devices_for_family(*family),
                StreamingDeviceSelection::All => Vec::new(),
            })
            .collect()
    };

    resolved.sort_by_key(|device| device.model);
    resolved.dedup_by_key(|device| device.model);
    if resolved.is_empty() {
        bail!("No streaming devices resolved from CLI arguments.");
    }
    Ok(resolved)
}

/// Converts a Servarr preparation strategy into per-file conversion jobs.
fn prepare_run_queue(servarr_preparation: IntegrationPreparation) -> Vec<Option<ReplacePlan>> {
    match servarr_preparation {
        IntegrationPreparation::None => vec![None],
        IntegrationPreparation::Replace(plan) => vec![Some(plan)],
        IntegrationPreparation::Batch(plans) => plans.into_iter().map(Some).collect(),
        IntegrationPreparation::Skip { .. } => unreachable!(),
    }
}

/// Runs conversion for every queued file replacement plan.
fn run_batch(
    base_args: Args,
    servarr_preparation: IntegrationPreparation,
    plex_refresher: Option<plex::PlexRefresher>,
) -> Result<()> {
    let run_queue = prepare_run_queue(servarr_preparation);
    for plan in run_queue {
        run_conversion(
            &base_args,
            plan,
            &plex_refresher,
            #[cfg(all(test, target_os = "linux"))]
            None,
        )?;
    }
    Ok(())
}

fn run_conversion(
    base_args: &Args,
    plan: Option<ReplacePlan>,
    plex_refresher: &Option<plex::PlexRefresher>,
    #[cfg(all(test, target_os = "linux"))] test_rollback_root: Option<&std::path::Path>,
) -> Result<()> {
    let mut args = base_args.clone();

    if let Some(ref plan_ref) = plan {
        plan_ref.assign_to_args(&mut args.input_file, &mut args.output_file);
    }

    if args.input_file.is_none() || args.output_file.is_none() {
        bail!(
            "<INPUT_FILE> and <OUTPUT_FILE> are required unless you use --probe-* flags or run inside a Sonarr/Radarr Download event."
        );
    }

    let mut quality_limits = QualityLimits::default();
    quality_limits.apply_video_quality(args.video_quality);
    quality_limits.apply_audio_quality(args.audio_quality);
    if let Some(video_cap) = args.max_video_bitrate {
        quality_limits.max_video_bitrate = Some(video_cap);
    }
    if let Some(audio_cap) = args.max_audio_bitrate {
        quality_limits.max_audio_bitrate = Some(audio_cap);
    }

    debug!(
        "Video quality {}, audio quality {}, caps: resolution={:?}, video={:?} bps, audio={:?} bps",
        args.video_quality,
        args.audio_quality,
        quality_limits.max_video_dimensions,
        quality_limits.max_video_bitrate,
        quality_limits.max_audio_bitrate
    );

    let input_display = args
        .input_file
        .as_ref()
        .map(|c| c.to_string_lossy().into_owned())
        .unwrap_or_else(|| "<unset>".to_string());
    let output_display = args
        .output_file
        .as_ref()
        .map(|c| c.to_string_lossy().into_owned())
        .unwrap_or_else(|| "<unset>".to_string());

    let streaming_devices = resolve_streaming_devices(args.streaming_devices.as_deref())?;

    let resolved_profile = devices::resolve_target_profile(&streaming_devices)?;
    let common_containers = StreamingDevice::get_common_containers(&streaming_devices)?;

    let target_video_codec = match args.video_codec {
        VideoCodecPreference::Auto => resolved_profile.video_codec,
        VideoCodecPreference::H264 => {
            if devices_support_codec(&streaming_devices, ffi::AV_CODEC_ID_H264) {
                ffi::AV_CODEC_ID_H264
            } else {
                bail!(
                    "Requested video codec H.264 is not supported by all selected streaming devices"
                );
            }
        }
        VideoCodecPreference::Hevc => {
            if devices_support_codec(&streaming_devices, ffi::AV_CODEC_ID_HEVC) {
                ffi::AV_CODEC_ID_HEVC
            } else {
                bail!(
                    "Requested video codec HEVC is not supported by all selected streaming devices"
                );
            }
        }
    };
    let common_audio_codec = resolved_profile.audio_codec;
    let h264_constraints = if target_video_codec == ffi::AV_CODEC_ID_H264 {
        resolved_profile.h264_constraints
    } else {
        None
    };
    let min_fps = resolved_profile.max_fps;
    let min_resolution = resolved_profile.max_resolution;
    let device_cap = min_resolution.to_dimensions();

    if let Some(device_video_limit) = resolved_profile.max_video_bitrate {
        quality_limits.max_video_bitrate = Some(
            quality_limits
                .max_video_bitrate
                .map(|value| value.min(device_video_limit))
                .unwrap_or(device_video_limit),
        );
    }
    if let Some(device_audio_limit) = resolved_profile.max_audio_bitrate {
        quality_limits.max_audio_bitrate = Some(
            quality_limits
                .max_audio_bitrate
                .map(|value| value.min(device_audio_limit))
                .unwrap_or(device_audio_limit),
        );
    }

    let device_names = streaming_devices
        .iter()
        .map(|device| device.name)
        .collect::<Vec<_>>();

    info!("Converting '{}' -> '{}'", input_display, output_display);
    info!(
        "Target streaming devices ({}): {}",
        device_names.len(),
        device_names.join(", ")
    );
    info!("Hardware acceleration preference: {:?}", args.hw_accel);
    info!(
        "Video quality preset: {} ({}; bitrate {})",
        args.video_quality,
        describe_resolution(quality_limits.max_video_dimensions),
        describe_bitrate(quality_limits.max_video_bitrate)
    );
    info!("Resize quality: {}", args.resize_quality);
    info!("Resize backend: {}", args.resize_backend);
    info!(
        "Audio quality preset: {} (bitrate {})",
        args.audio_quality,
        describe_bitrate(quality_limits.max_audio_bitrate)
    );
    info!(
        "Common output containers: {}",
        common_containers
            .iter()
            .map(|c| c.as_str())
            .collect::<Vec<_>>()
            .join(", ")
    );
    if let Some((profile, level)) = h264_constraints {
        info!(
            "Device capability ceiling: {}x{}, H.264 profile {:?}, level {:?}",
            device_cap.0, device_cap.1, profile, level
        );
    } else {
        info!(
            "Device capability ceiling: {}x{}",
            device_cap.0, device_cap.1
        );
    }

    let input_file = args
        .input_file
        .as_deref()
        .context("INPUT_FILE is required unless using --probe-* flags")?;
    let output_file = args
        .output_file
        .as_deref()
        .context("OUTPUT_FILE is required unless using --probe-* flags")?;
    let output_path = cstr_to_path_buf(output_file);
    let output_extension = output_path
        .extension()
        .and_then(|ext| ext.to_str())
        .map(|ext| ext.to_ascii_lowercase())
        .unwrap_or_default();
    let requested_container = match output_extension.as_str() {
        "mka" | "mks" => Some(ContainerFormat::Mkv),
        other => ContainerFormat::from_extension(other),
    };
    let requested_container = requested_container.ok_or_else(|| {
        anyhow!(
            "Unsupported output extension '{}'. Supported by selected devices: {}",
            output_extension,
            common_containers
                .iter()
                .map(|container| container.as_str())
                .collect::<Vec<_>>()
                .join(", ")
        )
    })?;
    if !common_containers.contains(&requested_container) {
        bail!(
            "Output container '{}' is not compatible with all selected devices. Supported common containers: {}",
            requested_container.as_str(),
            common_containers
                .iter()
                .map(|container| container.as_str())
                .collect::<Vec<_>>()
                .join(", ")
        );
    }
    let target_is_mp4 = matches!(output_extension.as_str(), "mp4" | "m4v");
    let output_is_mkv = matches!(output_extension.as_str(), "mkv" | "mka" | "mks");
    let should_ocr = target_is_mp4 || matches!(args.ocr_format, OcrFormat::Ass);
    let ocr_stream_filter =
        subtitle_ocr::OcrStreamFilter::new(args.skip_redundant_ocr, args.ocr_languages.as_deref());

    // Direct conversion stages its output the same way Servarr replacement does:
    // write to `<output>.direct-play-nice.tmp.<ext>`, promote by rename on
    // success, remove on failure. Servarr plans already hand us their staging
    // path as the output, so only the direct path needs a stage here.
    let direct_staging = if plan.is_none() {
        Some(DirectStaging {
            final_path: output_path.clone(),
            staged_cstring: path_to_cstring(&servarr::staging_path_for(&output_path))?,
        })
    } else {
        None
    };
    let (output_file, output_path) = match direct_staging.as_ref() {
        Some(staging) => (
            staging.staged_cstring.as_c_str(),
            cstr_to_path_buf(&staging.staged_cstring),
        ),
        None => (output_file, output_path),
    };

    #[cfg(target_os = "linux")]
    let mut guard = if args.servarr_strict_preservation && !args.dry_run {
        let plan = plan
            .as_ref()
            .context("strict preservation requires a replacement plan")?;
        let rollback_dir = args
            .servarr_rollback_dir
            .as_deref()
            .context("rollback directory is required")?;
        #[cfg(test)]
        let result = match test_rollback_root {
            Some(root) => {
                servarr::safe_replacement::Guard::start_for_test(plan, rollback_dir, root)
            }
            None => servarr::safe_replacement::Guard::start(plan, rollback_dir),
        };
        #[cfg(not(test))]
        let result = servarr::safe_replacement::Guard::start(plan, rollback_dir);
        Some(result?)
    } else {
        None
    };

    let mut needs_conversion = true;
    let mut dry_run_action = DryRunAction::Transcode;
    let mut dry_run_reasons = Vec::new();
    match assess_direct_play_compatibility(
        input_file,
        DirectPlayConstraints {
            target_is_mp4,
            sub_mode: args.sub_mode,
            ocr_stream_filter: &ocr_stream_filter,
            target_video_codec,
            target_audio_codec: common_audio_codec,
            h264_constraints,
            max_fps: min_fps,
            device_cap,
            supported_containers: &common_containers,
            quality_limits: &quality_limits,
            primary_video_stream_index: args.primary_video_stream_index,
            primary_criteria: args.primary_video_criteria,
        },
    ) {
        Ok(assessment) => {
            if assessment.compatible {
                if !should_ocr {
                    info!(
                        "Input is already direct-play compatible for the requested devices; skipping conversion."
                    );
                    if !args.dry_run {
                        return Ok(());
                    }
                    dry_run_action = DryRunAction::Skip;
                } else {
                    info!(
                        "Input is direct-play compatible for the requested devices; skipping video/audio transcode but OCR is requested."
                    );
                    needs_conversion = false;
                    dry_run_action = DryRunAction::RemuxSubtitles;
                }
            } else {
                info!("Transcoding required to satisfy requested device constraints.");
                for reason in &assessment.reasons {
                    info!("  - {}", reason);
                }
                dry_run_reasons = assessment.reasons;
            }
        }
        Err(err) => {
            warn!(
                "Unable to determine direct-play compatibility automatically; proceeding with conversion: {}",
                err
            );
            dry_run_reasons.push(format!(
                "compatibility could not be determined ({err}); conversion would be attempted"
            ));
        }
    }

    let temp_output_cstring = if needs_conversion && output_is_mkv {
        let base_output = plan
            .as_ref()
            .map(|plan| plan.final_output_path.as_path())
            .or_else(|| {
                direct_staging
                    .as_ref()
                    .map(|staging| staging.final_path.as_path())
            })
            .unwrap_or(&output_path);
        let tmp_path = crate::staging::path_for(base_output, "conv").with_extension("mp4");
        Some(path_to_cstring(&tmp_path)?)
    } else {
        None
    };
    let conversion_output_file = temp_output_cstring.as_deref().unwrap_or(output_file);

    if args.servarr_strict_preservation && !args.dry_run && temp_output_cstring.is_some() {
        bail!("strict preservation cannot safely clean or promote the Matroska conversion intermediate");
    }

    if args.dry_run {
        let report = build_dry_run_report(DryRunInputs {
            args: &args,
            plan: plan.as_ref(),
            action: dry_run_action,
            reasons: dry_run_reasons,
            input_file,
            output_path: &output_path,
            conversion_temp: temp_output_cstring.as_deref().map(cstr_to_path_buf),
            direct_staging: direct_staging.as_ref(),
            device_names: &device_names,
            target_video_codec,
            common_audio_codec,
            container: requested_container,
            should_ocr,
        });
        println!("{}", report.render(args.output));
        return Ok(());
    }

    #[cfg(target_os = "linux")]
    let strict_output_url = if needs_conversion {
        match guard.as_mut() {
            Some(guard) => Some(
                guard.create_staging(
                    plan.as_ref()
                        .context("strict preservation requires a replacement plan")?,
                )?,
            ),
            None => None,
        }
    } else {
        None
    };
    #[cfg(not(target_os = "linux"))]
    let strict_output_url: Option<std::ffi::CString> = None;

    let conversion_params = ConversionParams {
        sub_mode: args.sub_mode,
        target_video_codec,
        target_audio_codec: common_audio_codec,
        h264_constraints,
        min_fps,
        device_max_resolution: min_resolution,
        quality_limits: &quality_limits,
        uv_policy: args.unsupported_video_policy,
        primary_video_stream_index: args.primary_video_stream_index,
        primary_criteria: args.primary_video_criteria,
        requested_video_quality: args.video_quality,
        requested_audio_quality: args.audio_quality,
        resize_quality: args.resize_quality,
        resize_backend: args.resize_backend,
        skip_codec_check: args.skip_codec_check,
        subtitle_failure_policy: args.subtitle_failure_policy,
        should_ocr,
        ocr_stream_filter: &ocr_stream_filter,
        audio_decode_error_limits: AudioDecodeErrorLimits {
            policy: args.audio_decode_error_policy,
            max_packets: args.audio_decode_error_max_packets,
            max_ratio: args.audio_decode_error_max_ratio,
        },
        strict_video_timing: args.servarr_strict_preservation,
        strict_output_url: strict_output_url.as_deref(),
        hw_accel: args.hw_accel,
    };

    let mut retry_params = conversion_params;
    let mut conversion_result = if needs_conversion {
        let disable_cuda_pin = should_ocr && ocr_multi_gpu_requested();
        let prev_cuda_pin = if disable_cuda_pin {
            let prev = std::env::var("DPN_DISABLE_CUDA_VISIBLE_DEVICES_PIN").ok();
            std::env::set_var("DPN_DISABLE_CUDA_VISIBLE_DEVICES_PIN", "1");
            Some(prev)
        } else {
            None
        };
        let _conversion_slot = acquire_slot()?;
        let mut result = convert_video_file(input_file, conversion_output_file, conversion_params);
        if result.as_ref().err().is_some_and(|err| {
            should_retry_software_resize(err, args.resize_backend, args.servarr_strict_preservation)
        }) {
            warn!("CUDA decoding fell back to software; retrying with software resize");
            cleanup_partial_output(conversion_output_file);
            retry_params = retry_params.with_resize_backend(ResizeBackend::Software);
            result = convert_video_file(input_file, conversion_output_file, retry_params);
        }
        if let Some(prev) = prev_cuda_pin {
            if let Some(value) = prev {
                std::env::set_var("DPN_DISABLE_CUDA_VISIBLE_DEVICES_PIN", value);
            } else {
                std::env::remove_var("DPN_DISABLE_CUDA_VISIBLE_DEVICES_PIN");
            }
        }
        result
    } else {
        Ok(ConversionOutcome::default())
    };

    if needs_conversion {
        if let Err(err0) = conversion_result {
            if skip_h264_retry(&err0, args.servarr_strict_preservation) {
                conversion_result = Err(err0);
            } else if target_video_codec == ffi::AV_CODEC_ID_H264 {
                conversion_result = match err0.downcast::<HwProfileLevelMismatch>() {
                    Ok(mismatch) => handle_hw_profile_mismatch(
                        mismatch,
                        &args,
                        input_file,
                        conversion_output_file,
                        retry_params,
                    ),
                    Err(err1) => match err1.downcast::<HwEncoderInitError>() {
                        Ok(init_err) => handle_hw_encoder_init_error(
                            init_err,
                            &args,
                            input_file,
                            conversion_output_file,
                            retry_params,
                        ),
                        Err(err2) => match err2.downcast::<DecoderError>() {
                            Ok(dec_err) => Err(anyhow!(dec_err)),
                            Err(err3) => {
                                warn!(
                                    "NVENC initialization failed ({}); retrying with software encoder",
                                    err3
                                );
                                cleanup_partial_output(conversion_output_file);
                                retry_with_software_encoder(
                                    input_file,
                                    conversion_output_file,
                                    retry_params,
                                )
                            }
                        },
                    },
                };
            } else {
                conversion_result = Err(err0);
            }
        }
    }

    let mut output_ready = conversion_result.is_ok() && needs_conversion && !output_is_mkv;

    if conversion_result.is_ok() && should_ocr && !args.servarr_strict_preservation {
        let mux_source_file = if needs_conversion {
            conversion_output_file
        } else {
            input_file
        };
        conversion_result = conversion_result.and_then(|outcome| {
            let ocr_output_ready = post_process_ocr_subtitles(OcrSidecarRequest {
                input_file,
                mux_source_file,
                output_file,
                sub_mode: args.sub_mode,
                default_ocr_language: args.ocr_default_language.as_deref(),
                ocr_engine: args.ocr_engine,
                ocr_format: args.ocr_format,
                ocr_external_command: args.ocr_external_command.as_deref(),
                ocr_write_srt_sidecar: args.ocr_write_srt_sidecar,
                ocr_stream_filter: &ocr_stream_filter,
                subtitle_failure_policy: args.subtitle_failure_policy,
            })?;
            output_ready = output_ready || ocr_output_ready;
            Ok(outcome)
        });
        if conversion_result.is_ok() && !output_ready && needs_conversion && output_is_mkv {
            subtitle_ocr::remux_copy_streams(conversion_output_file, output_file)?;
            output_ready = true;
        }
    } else if conversion_result.is_ok() && needs_conversion && output_is_mkv {
        subtitle_ocr::remux_copy_streams(conversion_output_file, output_file)?;
        output_ready = true;
    }

    if conversion_result.is_ok() && output_ready && args.validate_output {
        if let Err(err) = validate_output_file(
            input_file,
            output_file,
            target_video_codec,
            common_audio_codec,
            OutputValidationOptions {
                visual_validate: args.visual_validate_output,
                visual_quality_report: args.visual_quality_report,
                visual_scan_frames: args.visual_scan_frames,
                visual_sample_interval: args.visual_sample_interval,
                visual_failure_ratio: args.visual_failure_ratio,
            },
        ) {
            conversion_result = Err(err);
        }
    }

    if let Some(tmp_cstr) = temp_output_cstring.as_ref() {
        let tmp_path = cstr_to_path_buf(tmp_cstr);
        if tmp_path != output_path && !args.servarr_strict_preservation {
            let _ = fs::remove_file(&tmp_path);
        }
    }

    match (plan, conversion_result) {
        (Some(plan), Ok(outcome)) => {
            debug_assert!(outcome.profile_verified());
            if !output_ready {
                info!(
                    "No output was produced for {:?} integration because the input was already compatible; leaving source file '{}' untouched.",
                    plan.kind,
                    plan.input_path.display()
                );
                return Ok(());
            }
            let replaced_path = plan.input_path.clone();
            #[cfg(target_os = "linux")]
            let final_path = match guard {
                Some(guard) => guard.finish(&plan)?,
                None => plan.finalize_success()?,
            };
            #[cfg(not(target_os = "linux"))]
            let final_path = plan.finalize_success()?;
            if let Some(ref refresher) = plex_refresher {
                if let Err(err) = refresher.refresh_replaced(&final_path, Some(&replaced_path)) {
                    warn!(
                        "Plex refresh failed for '{}': {}",
                        final_path.display(),
                        err
                    );
                }
            }
            Ok(())
        }
        (Some(plan), Err(err)) => {
            if !args.servarr_strict_preservation {
                if let Err(cleanup_err) = plan.abort_on_failure() {
                    warn!(
                        "Failed to clean up after {:?} integration error: {}",
                        plan.kind, cleanup_err
                    );
                }
            } else {
                warn!(
                    "Strict preservation left any staging output for manual inspection: '{}' and '{}'.",
                    cstr_to_path_buf(conversion_output_file).display(),
                    output_path.display()
                );
            }
            Err(err)
        }
        (None, Ok(outcome)) => {
            let final_output_path = match direct_staging.as_ref() {
                Some(staging) => {
                    if output_ready {
                        servarr::promote_staged_output(&output_path, &staging.final_path)?;
                    } else {
                        let _ = fs::remove_file(&output_path);
                    }
                    staging.final_path.clone()
                }
                None => output_path.clone(),
            };
            let mut deleted_source = None;
            if args.delete_source.unwrap_or(false) && output_ready {
                if !outcome.profile_verified() {
                    warn!(
                        "Skipping --delete-source because profile/level verification did not confirm expected constraints"
                    );
                } else if let Some(input_cstr) = args.input_file.as_ref() {
                    let input_path = cstr_to_path_buf(input_cstr);
                    let output_path = final_output_path.clone();
                    if input_path != output_path {
                        match fs::remove_file(&input_path) {
                            Ok(_) => {
                                info!(
                                    "Deleted source file '{}' after successful conversion",
                                    input_path.display()
                                );
                                deleted_source = Some(input_path);
                            }
                            Err(err) => warn!(
                                "Failed to delete source file '{}': {}",
                                input_path.display(),
                                err
                            ),
                        }
                    } else {
                        warn!(
                            "Skipping --delete-source because input and output paths are identical"
                        );
                    }
                }
            }
            if output_ready {
                if let Some(ref refresher) = plex_refresher {
                    if let Err(err) =
                        refresher.refresh_replaced(&final_output_path, deleted_source.as_deref())
                    {
                        warn!(
                            "Plex refresh failed for '{}': {}",
                            final_output_path.display(),
                            err
                        );
                    }
                }
            }
            Ok(())
        }
        (None, Err(err)) => {
            if direct_staging.is_some() {
                cleanup_partial_output(output_file);
            }
            Err(err)
        }
    }
}

/// Staging bookkeeping for direct conversion: the user-facing output path and
/// the temporary path the pipeline actually writes to.
struct DirectStaging {
    final_path: std::path::PathBuf,
    staged_cstring: std::ffi::CString,
}

struct DryRunInputs<'a> {
    args: &'a Args,
    plan: Option<&'a ReplacePlan>,
    action: DryRunAction,
    reasons: Vec<String>,
    input_file: &'a std::ffi::CStr,
    output_path: &'a std::path::Path,
    conversion_temp: Option<std::path::PathBuf>,
    direct_staging: Option<&'a DirectStaging>,
    device_names: &'a [&'a str],
    target_video_codec: ffi::AVCodecID,
    common_audio_codec: ffi::AVCodecID,
    container: ContainerFormat,
    should_ocr: bool,
}

/// Assembles the paths and decisions a real run would act on, without acting on them.
fn build_dry_run_report(inputs: DryRunInputs<'_>) -> DryRunReport {
    use crate::transcoder::helpers::describe_codec;

    let DryRunInputs {
        args,
        plan,
        action,
        reasons,
        input_file,
        output_path,
        conversion_temp,
        direct_staging,
        device_names,
        target_video_codec,
        common_audio_codec,
        container,
        should_ocr,
    } = inputs;

    let mut temp_outputs = Vec::new();
    let (output, backup) = match (plan, direct_staging) {
        (Some(plan), _) => {
            temp_outputs.push(plan.temp_output_path.clone());
            (
                plan.final_output_path.clone(),
                Some(plan.backup_path.clone()),
            )
        }
        (None, Some(staging)) => {
            temp_outputs.push(output_path.to_path_buf());
            (staging.final_path.clone(), None)
        }
        (None, None) => (output_path.to_path_buf(), None),
    };
    if let Some(temp) = conversion_temp {
        temp_outputs.push(temp);
    }

    let source_handling = match (action, plan) {
        (DryRunAction::Skip, _) => SourceHandling::Keep,
        (_, Some(_)) => SourceHandling::ReplaceViaBackup,
        (_, None) if args.delete_source.unwrap_or(false) => SourceHandling::DeleteAfterVerify,
        (_, None) => SourceHandling::Keep,
    };

    DryRunReport {
        mode: DryRunReport::mode_for(plan),
        action,
        input: cstr_to_path_buf(input_file),
        output,
        temp_outputs,
        backup,
        source_handling,
        reasons,
        target_devices: device_names.iter().map(|name| name.to_string()).collect(),
        video_codec: describe_codec(target_video_codec).to_string(),
        audio_codec: describe_codec(common_audio_codec).to_string(),
        container: container.as_str().to_string(),
        subtitle_ocr_pass: should_ocr,
    }
}

fn ocr_multi_gpu_requested() -> bool {
    let Ok(raw) = std::env::var("DPN_OCR_CUDA_DEVICES") else {
        return false;
    };
    let ids = raw
        .split(',')
        .filter_map(|part| part.trim().parse::<i32>().ok())
        .collect::<Vec<_>>();
    ids.len() > 1
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::servarr::IntegrationKind;
    use crate::transcoder::VideoQuality;
    use clap::Parser;
    use std::ffi::CString;
    use std::path::PathBuf;

    #[test]
    fn software_resize_retry_only_applies_to_automatic_backend() {
        let error = anyhow!(CudaResizeInputNotCuda { format: 1 });
        assert!(should_retry_software_resize(
            &error,
            ResizeBackend::Auto,
            false
        ));
        assert!(!should_retry_software_resize(
            &error,
            ResizeBackend::Cuda,
            false
        ));
        assert!(!should_retry_software_resize(
            &error,
            ResizeBackend::Software,
            false
        ));
        assert!(!should_retry_software_resize(
            &anyhow!("unrelated error"),
            ResizeBackend::Auto,
            false
        ));
    }

    #[test]
    fn strict_timing_failure_does_not_trigger_conversion_retries() {
        let error = anyhow!(StrictVideoTimingError("is unavailable"))
            .context("Failed to flush video decoder");
        assert!(skip_h264_retry(&error, false));
        assert!(!should_retry_software_resize(
            &error,
            ResizeBackend::Auto,
            false
        ));
        assert!(!skip_h264_retry(&anyhow!("unrelated error"), false));
        assert!(skip_h264_retry(&anyhow!("unrelated error"), true));
        assert!(!should_retry_software_resize(
            &anyhow!(CudaResizeInputNotCuda { format: 1 }),
            ResizeBackend::Auto,
            true
        ));
    }

    fn make_plan(tag: &str) -> ReplacePlan {
        let input_path = PathBuf::from(format!("/tmp/{tag}.mkv"));
        let temp_output_path = PathBuf::from(format!("/tmp/{tag}.tmp.mp4"));
        let final_output_path = PathBuf::from(format!("/tmp/{tag}.mp4"));
        let backup_path = PathBuf::from(format!("/tmp/{tag}.bak"));
        ReplacePlan {
            kind: IntegrationKind::Sonarr,
            event_type: "Download".to_string(),
            display_name: Some(tag.to_string()),
            is_upgrade: Some(false),
            input_cstring: CString::new(input_path.to_string_lossy().as_ref()).unwrap(),
            temp_output_cstring: CString::new(temp_output_path.to_string_lossy().as_ref()).unwrap(),
            input_path,
            final_output_path,
            temp_output_path,
            backup_path,
        }
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn strict_matroska_real_conversion_preserves_rollback() {
        run_unprivileged_conversion(false, false, false, false, false, None);
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn strict_subtitle_conversion_is_held_when_not_packet_identical() {
        run_unprivileged_conversion(true, false, false, false, false, None);
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn strict_matroska_intermediate_does_not_overwrite_or_remove_competing_file() {
        run_unprivileged_conversion(false, true, true, false, false, None);
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn strict_matroska_intermediate_is_held_before_conversion() {
        run_unprivileged_conversion(false, true, false, false, false, None);
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn strict_fractional_frame_rate_preserves_rollback() {
        run_unprivileged_conversion(false, false, false, true, false, None);
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn strict_b_frame_reorder_preserves_rollback() {
        run_unprivileged_conversion(false, false, false, true, true, None);
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn strict_creation_time_survives_reencode() {
        run_unprivileged_conversion(false, false, false, false, false, Some("creation"));
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn strict_mp4_name_is_held_with_ffmpeg_80() {
        if unsafe { ffi::avformat_version() } != 0x3e0364 {
            eprintln!("skipping FFmpeg 8.0 name-visibility hold test");
            return;
        }
        run_unprivileged_conversion(false, false, false, false, false, Some("named"));
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn strict_named_audio_and_creation_time_survive_reencode() {
        if unsafe { ffi::avformat_version() } != 0x3e0c66 {
            eprintln!(
                "skipping MP4 name test: linked libavformat does not match the audited name reader"
            );
            return;
        }
        run_unprivileged_conversion(false, false, false, false, false, Some("named"));
    }

    #[cfg(target_os = "linux")]
    fn run_unprivileged_conversion(
        with_subtitle: bool,
        target_mkv: bool,
        competing: bool,
        fractional: bool,
        b_frames: bool,
        metadata_fixture: Option<&str>,
    ) {
        use std::os::fd::AsRawFd;
        use std::process::Command;
        let base = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("target");
        fs::create_dir_all(&base).unwrap();
        let mut stat = std::mem::MaybeUninit::<libc::statfs>::uninit();
        let fd = fs::File::open(&base).unwrap();
        if unsafe { libc::fstatfs(fd.as_raw_fd(), stat.as_mut_ptr()) } != 0 {
            return;
        }
        let magic = unsafe { stat.assume_init().f_type } as u64;
        if !matches!(magic, 0xef53 | 0x58465342 | 0x9123683e)
            || Command::new("ffmpeg").arg("-version").output().is_err()
            || Command::new("ffprobe").arg("-version").output().is_err()
        {
            eprintln!("skipping real conversion test: filesystem or ffmpeg unavailable");
            return;
        }
        let root = tempfile::Builder::new()
            .prefix("dpn-actual-conversion-")
            .tempdir_in(base)
            .unwrap();
        let mut command;
        if unsafe { libc::geteuid() } == 0 {
            if Command::new("setpriv").arg("--version").output().is_err() {
                eprintln!("skipping real conversion test: setpriv unavailable");
                return;
            }
            let path = CString::new(root.path().to_str().unwrap()).unwrap();
            assert_eq!(unsafe { libc::chown(path.as_ptr(), 65534, 65534) }, 0);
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
        if with_subtitle {
            command.env("DPN_TEST_WITH_SUBTITLE", "1");
        }
        if target_mkv {
            command.env("DPN_TEST_TARGET_MKV", "1");
        }
        if competing {
            command.env("DPN_TEST_MKV_SENTINEL", "1");
        }
        if fractional {
            command.env("DPN_TEST_FRACTIONAL_RATE", "1");
        }
        if b_frames {
            command.env("DPN_TEST_B_FRAMES", "1");
        }
        if let Some(metadata_fixture) = metadata_fixture {
            command.env("DPN_TEST_METADATA_FIXTURE", metadata_fixture);
        }
        let status = command.args(["--exact", "transcoder::app::app_entry::tests::child_strict_matroska_conversion_is_unprivileged", "--nocapture"])
            .env("DPN_TEST_UNPRIVILEGED_CONVERSION_ROOT", root.path()).status().unwrap();
        assert!(status.success());
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn child_strict_matroska_conversion_is_unprivileged() {
        use std::process::Command;
        let Some(root) = std::env::var_os("DPN_TEST_UNPRIVILEGED_CONVERSION_ROOT") else {
            return;
        };
        assert_ne!(
            unsafe { libc::geteuid() },
            0,
            "conversion must not run as root"
        );
        let status = fs::read_to_string("/proc/self/status").unwrap();
        let capabilities = status
            .lines()
            .find_map(|line| line.strip_prefix("CapEff:"))
            .unwrap()
            .trim();
        // CAP_SYS_ADMIN (21) and CAP_CHOWN (0) must both be absent.
        assert_eq!(
            u64::from_str_radix(capabilities, 16).unwrap() & ((1 << 21) | 1),
            0
        );
        let root = PathBuf::from(root);
        std::env::set_var("DIRECT_PLAY_NICE_LOCK_DIR", root.join("locks"));
        let library = root.join("library");
        let rollback = root.join("rollback");
        fs::create_dir(&library).unwrap();
        fs::create_dir(&rollback).unwrap();
        let metadata_fixture = std::env::var("DPN_TEST_METADATA_FIXTURE").ok();
        let named_audio = metadata_fixture.as_deref() == Some("named");
        let name_reader_unavailable = named_audio && unsafe { ffi::avformat_version() } == 0x3e0364;
        let input = library.join(if named_audio {
            "episode.mp4"
        } else {
            "episode.mkv"
        });
        let with_subtitle = std::env::var_os("DPN_TEST_WITH_SUBTITLE").is_some();
        let target_mkv = std::env::var_os("DPN_TEST_TARGET_MKV").is_some();
        let fractional = std::env::var_os("DPN_TEST_FRACTIONAL_RATE").is_some();
        let b_frames = std::env::var_os("DPN_TEST_B_FRAMES").is_some();
        let mut fixture = Command::new("ffmpeg");
        fixture.args([
            "-v",
            "error",
            "-f",
            "lavfi",
            "-i",
            if b_frames {
                "testsrc2=size=64x64:rate=24000/1001:duration=2"
            } else if fractional {
                "color=size=64x64:rate=24000/1001:duration=2"
            } else {
                "color=size=64x64:rate=10:duration=2"
            },
            "-f",
            "lavfi",
            "-i",
            "sine=sample_rate=48000:duration=2",
        ]);
        if with_subtitle {
            let subtitle = root.join("synthetic.srt");
            fs::write(
                &subtitle,
                "1\n00:00:00,100 --> 00:00:01,000\nSynthetic sign\n",
            )
            .unwrap();
            fixture.arg("-i").arg(&subtitle).args([
                "-map",
                "0:v",
                "-map",
                "1:a",
                "-map",
                "2:s",
                "-c:s",
                "srt",
                "-metadata:s:s:0",
                "language=eng",
                "-metadata:s:s:0",
                "title=Signs",
                "-disposition:s:0",
                "forced",
            ]);
        }
        if metadata_fixture.is_some() {
            fixture.args(["-metadata", "creation_time=2018-04-17T22:19:11.000000Z"]);
        }
        if named_audio {
            fixture.args([
                "-metadata:s:a:0",
                "title=VF",
                "-metadata:s:a:0",
                "handler_name=SoundHandler",
                "-pix_fmt",
                "yuv444p",
            ]);
        }
        if b_frames {
            fixture.args(["-bf", "3", "-g", "8", "-sc_threshold", "0"]);
        }
        assert!(fixture
            .args([
                "-c:v",
                if b_frames || named_audio {
                    "libx264"
                } else {
                    "mpeg4"
                },
                "-c:a",
                if target_mkv || named_audio {
                    "aac"
                } else {
                    "mp2"
                },
                "-metadata:s:v:0",
                "language=eng",
                "-metadata:s:a:0",
                "language=eng",
                "-disposition:v:0",
                "default",
                "-disposition:a:0",
                "default",
                "-threads",
                "1",
            ])
            .arg(&input)
            .status()
            .unwrap()
            .success());
        let probe = Command::new("ffprobe")
            .args(["-v", "error", "-show_streams", "-of", "json"])
            .arg(&input)
            .output()
            .unwrap();
        let inventory: serde_json::Value = serde_json::from_slice(&probe.stdout).unwrap();
        if fractional {
            assert_eq!(inventory["streams"][0]["time_base"], "1/1000");
            assert_eq!(inventory["streams"][0]["r_frame_rate"], "24000/1001");
        }
        if !named_audio {
            assert!(inventory["streams"][0].get("duration").is_none());
            assert!(inventory["streams"][0]["tags"]["DURATION"].is_string());
        }
        assert_eq!(
            inventory["streams"][1]["codec_name"],
            if target_mkv || named_audio {
                "aac"
            } else {
                "mp2"
            }
        );
        let check_metadata = |path: &std::path::Path| {
            use rsmpeg::avformat::AVFormatContextInput;
            let path = CString::new(path.to_str().unwrap()).unwrap();
            let context = AVFormatContextInput::open(&path).unwrap();
            let global = context.metadata().unwrap();
            assert_eq!(
                global
                    .get(cstr::cstr!("creation_time"), None, 0)
                    .unwrap()
                    .value(),
                cstr::cstr!("2018-04-17T22:19:11.000000Z")
            );
            if named_audio {
                let streams = context.streams();
                let tags = streams[1].metadata().unwrap();
                if name_reader_unavailable {
                    assert!(tags.get(cstr::cstr!("name"), None, 0).is_none());
                } else {
                    assert_eq!(
                        tags.get(cstr::cstr!("name"), None, 0).unwrap().value(),
                        cstr::cstr!("VF")
                    );
                }
                assert_eq!(
                    tags.get(cstr::cstr!("handler_name"), None, 0)
                        .unwrap()
                        .value(),
                    cstr::cstr!("SoundHandler")
                );
            }
        };
        if metadata_fixture.is_some() {
            check_metadata(&input);
        }
        if with_subtitle {
            assert_eq!(inventory["streams"][2]["tags"]["title"], "Signs");
            assert_eq!(inventory["streams"][2]["disposition"]["forced"], 1);
        }
        let video_packets = |path: &std::path::Path| -> Vec<serde_json::Value> {
            let output = Command::new("ffprobe")
                .args([
                    "-v",
                    "error",
                    "-fflags",
                    "+nofillin+noparse",
                    "-select_streams",
                    "v:0",
                    "-show_packets",
                    "-show_entries",
                    "packet=pts_time,duration_time,flags",
                    "-of",
                    "json",
                ])
                .arg(path)
                .output()
                .unwrap();
            assert!(output.status.success());
            serde_json::from_slice::<serde_json::Value>(&output.stdout).unwrap()["packets"]
                .as_array()
                .unwrap()
                .clone()
        };
        let original_video_packets = fractional.then(|| video_packets(&input));
        let original = fs::read(&input).unwrap();
        let empty_path = root.join("empty-path");
        fs::create_dir(&empty_path).unwrap();
        // This child process runs only this test; fixture generation is complete.
        let fixture_path = std::env::var_os("PATH").unwrap_or_default();
        std::env::set_var("PATH", &empty_path);
        let final_path = library.join(if target_mkv {
            "episode.fixed.mkv"
        } else {
            "episode.fixed.mp4"
        });
        let competing_intermediate =
            crate::staging::path_for(&final_path, "conv").with_extension("mp4");
        let competing = std::env::var_os("DPN_TEST_MKV_SENTINEL").is_some();
        if competing {
            fs::write(&competing_intermediate, b"competing writer").unwrap();
        }
        let temp = servarr::staging_path_for(&final_path);
        let plan = ReplacePlan {
            kind: IntegrationKind::Sonarr,
            event_type: "Download".into(),
            display_name: None,
            is_upgrade: None,
            input_cstring: CString::new(input.to_str().unwrap()).unwrap(),
            temp_output_cstring: CString::new(temp.to_str().unwrap()).unwrap(),
            input_path: input.clone(),
            final_output_path: final_path.clone(),
            temp_output_path: temp.clone(),
            backup_path: library.join("episode.direct-play-nice.bak.mkv"),
        };
        let mut args = Args::parse_from(["direct_play_nice", "--hw-accel", "none"]);
        if target_mkv {
            args.streaming_devices = Some(vec![
                Args::parse_device_selection("fire_tv_stick_4k").unwrap()
            ]);
        }
        args.servarr_strict_preservation = true;
        args.servarr_rollback_dir = Some(rollback.clone());
        let result = run_conversion(&args, Some(plan), &None, Some(&root));

        if name_reader_unavailable {
            let error = result.expect_err("unverifiable MP4 track name must be held");
            assert!(
                format!("{error:#}").contains("source name preservation requires audited"),
                "{error:#}"
            );
            assert_eq!(fs::read(&input).unwrap(), original);
            assert!(!final_path.exists());
            assert!(!temp.exists());
            assert!(fs::read_dir(&rollback).unwrap().next().is_none());
            return;
        } else if target_mkv {
            let error = result.expect_err("strict Matroska intermediate must be held");
            if competing {
                assert!(format!("{error:#}").contains("already exists"), "{error:#}");
                assert_eq!(
                    fs::read(&competing_intermediate).unwrap(),
                    b"competing writer"
                );
            } else {
                assert!(
                    format!("{error:#}").contains("cannot safely clean or promote"),
                    "{error:#}"
                );
                assert!(!competing_intermediate.exists());
            }
            assert_eq!(fs::read(&input).unwrap(), original);
            assert!(!final_path.exists());
            assert!(!temp.exists());
        } else if with_subtitle {
            let error = result.expect_err("unverified subtitle conversion must be held");
            let message = format!("{error:#}");
            assert!(
                message.contains("media stream metadata")
                    || message.contains("subtitle packet content")
                    || message.contains("media stream count changed"),
                "{message}"
            );
            assert_eq!(fs::read(&input).unwrap(), original);
            assert!(!final_path.exists());
            assert!(temp.is_file());
        } else {
            result.expect("unprivileged guarded conversion must succeed");
            assert!(!input.exists());
            assert!(final_path.is_file());
            if metadata_fixture.is_some() {
                check_metadata(&final_path);
            }
            std::env::set_var("PATH", fixture_path);
            let output_probe = Command::new("ffprobe")
                .args(["-v", "error", "-show_streams", "-of", "json"])
                .arg(&final_path)
                .output()
                .unwrap();
            assert!(output_probe.status.success());
            let output_inventory: serde_json::Value =
                serde_json::from_slice(&output_probe.stdout).unwrap();
            assert_eq!(output_inventory["streams"][0]["codec_name"], "h264");
            assert_eq!(output_inventory["streams"][1]["codec_name"], "aac");
            assert_eq!(
                output_inventory["streams"][1]["channels"],
                inventory["streams"][1]["channels"]
            );
            assert_eq!(output_inventory["streams"][1]["tags"]["language"], "eng");
            assert_eq!(
                output_inventory["streams"][1]["disposition"]["default"],
                inventory["streams"][1]["disposition"]["default"]
            );
            assert_eq!(
                output_inventory["streams"][1]["disposition"]["forced"],
                inventory["streams"][1]["disposition"]["forced"]
            );
            if let Some(mut source_packets) = original_video_packets {
                let mut output_packets = video_packets(&final_path);
                assert_eq!(source_packets.len(), 48);
                assert_eq!(source_packets.len(), output_packets.len());
                let seconds =
                    |value: &serde_json::Value| value.as_str().unwrap().parse::<f64>().unwrap();
                if b_frames {
                    assert!(source_packets
                        .windows(2)
                        .any(|w| seconds(&w[0]["pts_time"]) > seconds(&w[1]["pts_time"])));
                    assert_ne!(
                        source_packets
                            .iter()
                            .map(|p| p["pts_time"].clone())
                            .collect::<Vec<_>>(),
                        output_packets
                            .iter()
                            .map(|p| p["pts_time"].clone())
                            .collect::<Vec<_>>()
                    );
                }
                let order = |a: &serde_json::Value, b: &serde_json::Value| {
                    seconds(&a["pts_time"]).total_cmp(&seconds(&b["pts_time"]))
                };
                source_packets.sort_by(order);
                output_packets.sort_by(order);
                if b_frames {
                    let key_pts = |packets: &[serde_json::Value]| {
                        packets
                            .iter()
                            .filter(|p| p["flags"].as_str().unwrap().starts_with('K'))
                            .map(|p| p["pts_time"].clone())
                            .collect::<Vec<_>>()
                    };
                    assert_ne!(key_pts(&source_packets), key_pts(&output_packets));
                }
                for (source, output) in source_packets.iter().zip(output_packets.iter()) {
                    assert_eq!(source["pts_time"], output["pts_time"]);
                    if !b_frames {
                        assert_eq!(source["flags"], output["flags"]);
                    }
                    assert!(
                        (seconds(&source["duration_time"]) - seconds(&output["duration_time"]))
                            .abs()
                            <= 0.001_001
                    );
                }
            }
        }
        if competing {
            assert!(fs::read_dir(&rollback).unwrap().next().is_none());
            return;
        }
        let retained = fs::read_dir(&rollback)
            .unwrap()
            .map(|entry| entry.unwrap().path())
            .find(|path| path.extension().is_some_and(|ext| ext == "rollback"))
            .unwrap();
        assert_eq!(fs::read(retained).unwrap(), original);
    }

    #[test]
    fn servarr_filename_video_quality_uses_all_device_cap_for_match_source() {
        let mut args = Args::parse_from(["direct_play_nice"]);
        args.video_quality = VideoQuality::MatchSource;
        args.streaming_devices = Some(vec![StreamingDeviceSelection::All]);

        assert_eq!(servarr_filename_video_quality(&args), VideoQuality::P720);
    }

    #[test]
    fn servarr_filename_video_quality_prefers_explicit_video_quality() {
        let mut args = Args::parse_from(["direct_play_nice"]);
        args.video_quality = VideoQuality::P720;
        args.streaming_devices = Some(vec![StreamingDeviceSelection::All]);

        assert_eq!(servarr_filename_video_quality(&args), VideoQuality::P720);
    }

    #[test]
    fn run_queue_none_yields_single_direct_job() {
        let queue = prepare_run_queue(IntegrationPreparation::None);
        assert_eq!(queue.len(), 1);
        assert!(queue[0].is_none());
    }

    #[test]
    fn run_queue_replace_keeps_single_plan() {
        let queue = prepare_run_queue(IntegrationPreparation::Replace(make_plan("single")));
        assert_eq!(queue.len(), 1);
        let Some(plan) = queue[0].as_ref() else {
            panic!("expected replace plan");
        };
        assert_eq!(plan.display_name.as_deref(), Some("single"));
    }

    #[test]
    fn run_queue_batch_preserves_plan_order() {
        let queue = prepare_run_queue(IntegrationPreparation::Batch(vec![
            make_plan("first"),
            make_plan("second"),
        ]));
        assert_eq!(queue.len(), 2);
        let names = queue
            .iter()
            .map(|entry| entry.as_ref().and_then(|plan| plan.display_name.as_deref()))
            .collect::<Vec<_>>();
        assert_eq!(names, vec![Some("first"), Some("second")]);
    }
}
