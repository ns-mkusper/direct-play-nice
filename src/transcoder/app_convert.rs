//! Core transcoding execution path that coordinates decode, transform, encode, and mux stages.

use crate::transcoder::prelude::*;

#[derive(Clone, Copy)]
/// Immutable conversion plan resolved before stream processing starts.
///
/// This bundles policy-level decisions (codecs, quality caps, stream policy) so
/// retry flows can rerun conversion with a modified hardware preference while
/// keeping all other inputs identical.
pub(crate) struct ConversionParams<'a> {
    pub(crate) sub_mode: SubMode,
    pub(crate) target_video_codec: ffi::AVCodecID,
    pub(crate) target_audio_codec: ffi::AVCodecID,
    pub(crate) h264_constraints: Option<(H264Profile, H264Level)>,
    pub(crate) min_fps: u32,
    pub(crate) device_max_resolution: Resolution,
    pub(crate) quality_limits: &'a QualityLimits,
    pub(crate) uv_policy: UnsupportedVideoPolicy,
    pub(crate) primary_video_stream_index: Option<usize>,
    pub(crate) primary_criteria: PrimaryVideoCriteria,
    pub(crate) requested_video_quality: VideoQuality,
    pub(crate) requested_audio_quality: AudioQuality,
    pub(crate) resize_quality: ResizeQuality,
    pub(crate) resize_backend: ResizeBackend,
    pub(crate) skip_codec_check: bool,
    pub(crate) subtitle_failure_policy: SubtitleFailurePolicy,
    pub(crate) should_ocr: bool,
    pub(crate) ocr_stream_filter: &'a subtitle_ocr::OcrStreamFilter,
    pub(crate) audio_decode_error_limits: AudioDecodeErrorLimits,
    pub(crate) strict_video_timing: bool,
    pub(crate) strict_output_url: Option<&'a CStr>,
    pub(crate) hw_accel: HwAccel,
}

impl ConversionParams<'_> {
    pub(crate) fn with_hw_accel(self, hw_accel: HwAccel) -> Self {
        Self { hw_accel, ..self }
    }

    pub(crate) fn with_resize_backend(self, resize_backend: ResizeBackend) -> Self {
        Self {
            resize_backend,
            ..self
        }
    }
}

fn preserve_audio_name_for_mp4(metadata: Option<AVDictionary>) -> Option<AVDictionary> {
    let mut metadata = metadata?;
    let name = if metadata.get(cstr::cstr!("title"), None, 0).is_none() {
        metadata
            .get(cstr::cstr!("name"), None, 0)
            .map(|entry| entry.value().to_owned())
            .filter(|name| !name.as_bytes().is_empty())
    } else {
        None
    };
    if let Some(name) = name {
        metadata = metadata.set(cstr::cstr!("title"), &name, 0);
    }
    Some(metadata)
}

fn handle_subtitle_decoder_failure(
    policy: SubtitleFailurePolicy,
    stream_index: i32,
    codec: &str,
    reason: &str,
) -> Result<()> {
    match policy {
        SubtitleFailurePolicy::SkipStream => {
            warn!("Skipping subtitle stream {stream_index} (codec {codec}): {reason}.");
            Ok(())
        }
        SubtitleFailurePolicy::Fail => bail!(
            "Subtitle stream {stream_index} (codec {codec}): {reason}; failing due to --subtitle-failure-policy=fail"
        ),
    }
}

pub(crate) fn convert_video_file(
    input_file: &CStr,
    output_file: &CStr,
    params: ConversionParams<'_>,
) -> Result<ConversionOutcome> {
    let ConversionParams {
        sub_mode,
        target_video_codec,
        target_audio_codec,
        h264_constraints,
        min_fps: _min_fps,
        device_max_resolution,
        quality_limits,
        uv_policy,
        primary_video_stream_index,
        primary_criteria,
        requested_video_quality,
        requested_audio_quality,
        resize_quality,
        resize_backend,
        skip_codec_check,
        subtitle_failure_policy,
        should_ocr,
        ocr_stream_filter,
        audio_decode_error_limits,
        strict_video_timing,
        strict_output_url,
        hw_accel,
    } = params;
    audio_decode_error_limits.validate()?;

    // H.264 profile/level checks are only meaningful when the output codec is H.264.
    let h264_constraints = if target_video_codec == ffi::AV_CODEC_ID_H264 {
        h264_constraints
    } else {
        None
    };
    let mut input_format_context = AVFormatContextInput::open(input_file)?;
    if log::log_enabled!(Level::Debug) {
        input_format_context.dump(0, input_file)?;
    }

    let output_path_buf = cstr_to_path_buf(output_file);
    let output_path = output_path_buf.as_path();
    let mut output_format_context = if let Some(url) = strict_output_url {
        let format = match output_path.extension().and_then(|ext| ext.to_str()) {
            Some(ext) if ext.eq_ignore_ascii_case("mp4") => cstr::cstr!("mp4"),
            Some(ext) if ext.eq_ignore_ascii_case("m4v") => cstr::cstr!("ipod"),
            _ => bail!("unsupported strict staging output format"),
        };
        AVFormatContextOutput::builder()
            .format_name(format)
            .filename(url)
            .build()?
    } else {
        AVFormatContextOutput::create(output_file)?
    };
    if strict_video_timing {
        let result = unsafe {
            ffi::av_dict_copy(
                &mut (*output_format_context.as_mut_ptr()).metadata,
                (*input_format_context.as_ptr()).metadata,
                0,
            )
        };
        if result < 0 {
            bail!(
                "copying source container metadata failed: {}",
                av_error_to_string(result)
            );
        }
    }
    let output_file = strict_output_url.unwrap_or(output_file);

    let mut stream_contexts: Vec<StreamProcessingContext> = Vec::new();
    let mut progress_tracker = create_progress_tracker(&mut input_format_context);

    info!(
        "Target codecs resolved: video={}, audio={}",
        describe_codec(target_video_codec),
        describe_codec(target_audio_codec)
    );

    let is_constant_quality_mode = requested_video_quality == VideoQuality::MatchSource;

    let allow_cuda_hw_decode = matches!(hw_accel, HwAccel::Auto | HwAccel::Nvenc);
    let shared_hw_device_owner = if allow_cuda_hw_decode {
        // acquire_hw_device transfers ownership of the returned FFmpeg reference.
        acquire_hw_device(hw_accel).map(|buffer| unsafe { OwnedBufferRef::from_raw(buffer) })
    } else {
        None
    };
    let shared_hw_device = shared_hw_device_owner.as_ref().map(OwnedBufferRef::as_ptr);

    if log::log_enabled!(Level::Debug) {
        if let Ok(dav1d_name) = CString::new("libdav1d") {
            let present = AVCodec::find_decoder_by_name(dav1d_name.as_c_str()).is_some();
            debug!("libdav1d decoder available: {}", present);
        }
        if let Ok(libaom_name) = CString::new("libaom-av1") {
            let present = AVCodec::find_decoder_by_name(libaom_name.as_c_str()).is_some();
            debug!("libaom-av1 decoder available: {}", present);
        }
    }

    let mut logged_video_encoder = false;
    let mut logged_audio_encoder = false;
    let mut desired_h264_profile: Option<H264Profile> = None;
    let mut desired_h264_level: Option<H264Level> = None;
    let mut last_video_encoder_name: Option<String> = None;
    let mut hardware_encoder_used = false;
    let mut hw_decode_blacklist: HashSet<ffi::AVCodecID> = HashSet::new();

    // Exactly one video stream is treated as the primary conversion target.
    let primary_index = select_primary_video_stream_index(
        &input_format_context,
        primary_video_stream_index,
        primary_criteria,
    )?;
    let mut _video_streams_seen = 0usize;
    let mut video_streams_added = 0usize;
    let skipped_ocr_streams =
        if !should_ocr && subtitle_failure_policy == SubtitleFailurePolicy::Fail {
            ocr_stream_filter.skipped(&subtitle_ocr::subtitle_stream_facts(&input_format_context))
        } else {
            Default::default()
        };

    for stream in input_format_context.streams() {
        let input_codec_type = stream.codecpar().codec_type;
        if should_skip_auxiliary_stream(stream, input_codec_type) {
            continue;
        }

        let input_stream_codecpar = stream.codecpar();
        let input_codec_id = input_stream_codecpar.codec_id;
        let input_codec_name = codec_name(input_codec_id);
        if input_codec_type == ffi::AVMEDIA_TYPE_SUBTITLE {
            if matches!(sub_mode, SubMode::Skip) {
                info!(
                    "Skipping subtitle stream {} due to --sub-mode=skip",
                    stream.index
                );
                continue;
            }
            if is_image_based_subtitle(input_codec_id) {
                if !should_ocr {
                    if subtitle_failure_policy == SubtitleFailurePolicy::Fail
                        && !skipped_ocr_streams.contains_key(&stream.index)
                    {
                        bail!(
                            "Selected bitmap subtitle stream {} (codec {}) cannot be preserved: no OCR side pass is configured; failing due to --subtitle-failure-policy=fail",
                            stream.index,
                            input_codec_name
                        );
                    }
                    warn!(
                        "Dropping bitmap subtitle stream {} (codec {}): no OCR side pass is configured.",
                        stream.index, input_codec_name
                    );
                } else {
                    info!(
                        "Deferring bitmap subtitle stream {} (codec {}) to OCR side pass.",
                        stream.index, input_codec_name
                    );
                }
                continue;
            }
        }
        // Disable hardware decode per codec after the first hard failure to
        // avoid repeated slow failures on every stream with that codec.
        let prefer_hw_decode = allow_cuda_hw_decode
            && shared_hw_device.is_some()
            && input_codec_type == ffi::AVMEDIA_TYPE_VIDEO
            && !hw_decode_blacklist.contains(&input_codec_id);
        let mut decoder = match find_decoder_with_fallback(input_codec_id, prefer_hw_decode) {
            Some(dec) => dec,
            None if input_codec_type == ffi::AVMEDIA_TYPE_SUBTITLE => {
                handle_subtitle_decoder_failure(
                    subtitle_failure_policy,
                    stream.index,
                    &input_codec_name,
                    "decoder not available",
                )?;
                continue;
            }
            None => {
                bail!(
                    "Decoder not found for stream {} (codec {}).",
                    stream.index,
                    input_codec_name
                );
            }
        };
        let mut decoder_name_owned = decoder.name().to_string_lossy().into_owned();
        debug!(
            "Selected decoder '{}' for stream {} (codec {})",
            decoder_name_owned, stream.index, input_codec_name
        );
        let mut decode_context = new_decode_context(&decoder, stream)?;

        let mut hw_decoder_active = false;
        let mut need_software_retry = false;
        if prefer_hw_decode
            && (decoder_name_owned.contains("cuvid")
                || decoder_name_owned.contains("nvdec")
                || (input_codec_id == ffi::AV_CODEC_ID_H264
                    && decoder_supports_cuda_device(&decoder)))
        {
            if let Some(device) = shared_hw_device {
                match configure_cuda_hw_decoder(&mut decode_context, device) {
                    Ok(()) => {
                        hw_decoder_active = true;
                        ensure_decoder_pkt_time_base(&mut decode_context, stream.time_base);
                        debug!(
                            "Configured CUDA hardware decoder '{}' for stream {}",
                            decoder_name_owned, stream.index
                        );
                    }
                    Err(err) => {
                        warn!(
                            "Failed to configure CUDA hardware decoder '{}' for stream {}: {}; falling back to software decode",
                            decoder_name_owned,
                            stream.index,
                            err
                        );
                        clear_decoder_hardware_state(&mut decode_context);
                        if hw_decode_blacklist.insert(input_codec_id) {
                            debug!(
                                "Disabling CUDA hardware decode for codec {} after init failure",
                                describe_codec(input_codec_id)
                            );
                        }
                        need_software_retry = true;
                    }
                }
            }
        }

        if need_software_retry {
            if let Some(sw_decoder) = find_decoder_with_fallback(input_codec_id, false) {
                decoder = sw_decoder;
                decoder_name_owned = decoder.name().to_string_lossy().into_owned();
                debug!(
                    "Retrying stream {} with software decoder '{}'",
                    stream.index, decoder_name_owned
                );
                decode_context = new_decode_context(&decoder, stream)?;
            } else {
                warn!(
                    "Hardware decoder '{}' unavailable and no software fallback found for stream {}",
                    decoder_name_owned, stream.index
                );
            }
        }

        let mut decoder_open_error = decode_context.open(None).err();

        if hw_decoder_active {
            if let Some(open_err) = decoder_open_error.take() {
                warn!(
                    "Hardware decoder '{}' failed to open for stream {}: {}; retrying with software decoder",
                    decoder_name_owned,
                    stream.index,
                    open_err
                );
                let mut fallback_error = Some(open_err);
                if let Some(sw_decoder) = find_decoder_with_fallback(input_codec_id, false) {
                    decoder = sw_decoder;
                    decoder_name_owned = decoder.name().to_string_lossy().into_owned();
                    debug!(
                        "Retrying stream {} with software decoder '{}'",
                        stream.index, decoder_name_owned
                    );
                    decode_context = new_decode_context(&decoder, stream)?;
                    fallback_error = decode_context.open(None).err();
                    hw_decoder_active = false;
                    if hw_decode_blacklist.insert(input_codec_id) {
                        debug!(
                            "Disabling CUDA hardware decode for codec {} after open failure",
                            describe_codec(input_codec_id)
                        );
                    }
                }
                decoder_open_error = fallback_error;
            }
        }

        if let Some(err) = decoder_open_error {
            if hw_decode_blacklist.insert(input_codec_id) {
                debug!(
                    "Disabling CUDA hardware decode for codec {} due to decoder error",
                    describe_codec(input_codec_id)
                );
            }
            if input_codec_type == ffi::AVMEDIA_TYPE_SUBTITLE {
                handle_subtitle_decoder_failure(
                    subtitle_failure_policy,
                    stream.index,
                    &input_codec_name,
                    &format!("failed to open decoder ({err})"),
                )?;
                continue;
            } else {
                return Err(anyhow!(
                    "Error opening decoder for stream {} (codec {}): {}",
                    stream.index,
                    input_codec_name,
                    err
                ));
            }
        }

        debug!(
            "Decoder '{}' ready for stream {} (hardware={})",
            decoder_name_owned, stream.index, hw_decoder_active
        );

        let mut encode_context: AVCodecContext;
        let media_type: ffi::AVMediaType;
        let mut frame_buffer: Option<AVAudioFifo> = None;
        let mut resample_context: Option<SwrContext> = None;
        let mut hw_device_ctx_ptr: Option<OwnedBufferRef> = None;
        let mut encoder_name_for_video: Option<String> = None;
        let mut target_h264_profile: Option<H264Profile> = None;
        let mut target_h264_level: Option<H264Level> = None;

        let is_video_stream = decode_context.codec_type == ffi::AVMEDIA_TYPE_VIDEO;
        if is_video_stream && stream.index as usize != primary_index {
            // Secondary video streams are controlled by unsupported-video policy.
            // This keeps multi-video files deterministic for direct-play targets.
            match uv_policy {
                UnsupportedVideoPolicy::Ignore => {
                    warn!(
                        "Ignoring extra video stream (index {}) due to policy 'ignore'",
                        stream.index
                    );
                    continue;
                }
                UnsupportedVideoPolicy::Fail => {
                    bail!(
                        "Encountered extra video stream (index {}). Rerun with --unsupported-video-policy=convert or ignore.",
                        stream.index
                    );
                }
                UnsupportedVideoPolicy::Convert => { /* continue */ }
            }
        }

        let mut output_stream = output_format_context.new_stream();

        let mut encoder_is_hw = false;
        let mut current_encoder_name: Option<String> = None;
        let mut active_resize_backend = ResizeBackend::Software;

        match decode_context.codec_type {
            ffi::AVMEDIA_TYPE_VIDEO => {
                // Prefer HW encoder when available and requested
                let (maybe_hw_encoder, maybe_hw_dev) =
                    find_hw_encoder(target_video_codec, hw_accel, shared_hw_device);
                // find_hw_encoder returns an owned reference, including for a shared device.
                let hw_device_owner =
                    maybe_hw_dev.map(|buffer| unsafe { OwnedBufferRef::from_raw(buffer) });
                let maybe_hw_dev = hw_device_owner.as_ref().map(OwnedBufferRef::as_ptr);
                let (encoder, using_hw_encoder) = match maybe_hw_encoder {
                    Some(enc) => (enc, true),
                    None => (
                        AVCodec::find_encoder(target_video_codec).ok_or_else(|| {
                            anyhow!(
                                "Could not find {} encoder",
                                describe_codec(target_video_codec)
                            )
                        })?,
                        false,
                    ),
                };
                if using_hw_encoder {
                    hardware_encoder_used = true;
                }
                encoder_is_hw = using_hw_encoder;
                encode_context = AVCodecContext::new(&encoder);
                // Attach hardware device if present (must be set before open())
                if let Some(buf) = maybe_hw_dev {
                    unsafe {
                        (*encode_context.as_mut_ptr()).hw_device_ctx = ffi::av_buffer_ref(buf);
                    }
                    hw_device_ctx_ptr = hw_device_owner;
                }
                media_type = ffi::AVMEDIA_TYPE_VIDEO;

                let encoder_name_owned = encoder.name().to_string_lossy().into_owned();
                let encoder_key = CString::new("encoder")
                    .map_err(|_| anyhow!("Failed to build encoder metadata key"))?;
                let encoder_value = CString::new(encoder_name_owned.clone())
                    .or_else(|_| CString::new("unknown"))
                    .map_err(|_| anyhow!("Failed to build encoder metadata value"))?;
                let video_metadata = stream
                    .metadata()
                    .as_deref()
                    .cloned()
                    .map(|dict| dict.set(&encoder_key, &encoder_value, 0))
                    .unwrap_or_else(|| AVDictionary::new(&encoder_key, &encoder_value, 0));
                output_stream.set_metadata(Some(video_metadata));
                current_encoder_name = Some(encoder_name_owned.clone());
                encoder_name_for_video = Some(encoder_name_owned.clone());
                if let Some((min_h264_profile, min_h264_level)) = h264_constraints {
                    target_h264_profile = Some(min_h264_profile);
                    target_h264_level = Some(min_h264_level);
                    desired_h264_profile = Some(min_h264_profile);
                    desired_h264_level = Some(min_h264_level);
                }
                last_video_encoder_name = Some(encoder_name_owned.clone());
                let encoder_name_lower = encoder_name_owned.to_ascii_lowercase();
                if encoder_name_lower.contains("nvenc")
                    || encoder_name_lower.contains("qsv")
                    || encoder_name_lower.contains("amf")
                    || encoder_name_lower.contains("vaapi")
                    || encoder_name_lower.contains("videotoolbox")
                    || encoder_name_lower.contains("_mf")
                {
                    hardware_encoder_used = true;
                }

                if !logged_video_encoder {
                    let encoder_name = &encoder_name_owned;
                    let is_hw = using_hw_encoder
                        || encoder_name.contains("nvenc")
                        || encoder_name.contains("qsv")
                        || encoder_name.contains("amf")
                        || encoder_name.contains("vaapi")
                        || encoder_name.contains("videotoolbox")
                        || encoder_name.contains("_mf");
                    let summary = if is_hw {
                        if maybe_hw_dev.is_some() {
                            format!("hardware (preference {:?}, {})", hw_accel, encoder_name)
                        } else {
                            format!("hardware ({})", encoder_name)
                        }
                    } else if matches!(hw_accel, HwAccel::None) {
                        format!("software ({}, hardware disabled)", encoder_name)
                    } else if matches!(hw_accel, HwAccel::Auto) {
                        format!("software ({}; auto fallback)", encoder_name)
                    } else {
                        format!("software ({}; {:?} unavailable)", encoder_name, hw_accel)
                    };
                    info!("Video encoder selected: {}", summary);
                    logged_video_encoder = true;
                }

                if let Some((min_h264_profile, min_h264_level)) = h264_constraints {
                    set_h264_video_codec_par(
                        &mut decode_context,
                        &mut encode_context,
                        &mut output_stream,
                        stream,
                        H264VideoCodecParams {
                            h264_profile: min_h264_profile,
                            h264_level: min_h264_level,
                            quality_limits,
                            device_max_resolution,
                            source_bit_rate_hint: input_stream_codecpar.bit_rate,
                            encoder_name: &encoder_name_owned,
                            is_constant_quality_mode,
                        },
                    );
                } else {
                    set_hevc_video_codec_par(
                        &mut decode_context,
                        &mut encode_context,
                        &mut output_stream,
                        stream,
                        HevcVideoCodecParams {
                            quality_limits,
                            device_max_resolution,
                            source_bit_rate_hint: input_stream_codecpar.bit_rate,
                            encoder_name: &encoder_name_owned,
                            is_constant_quality_mode,
                        },
                    );
                }

                let dimensions_change = input_stream_codecpar.width != encode_context.width
                    || input_stream_codecpar.height != encode_context.height;
                let cuda_resize_prereqs = CudaResizePrerequisites::new(
                    dimensions_change,
                    hw_decoder_active,
                    using_hw_encoder,
                    encoder_name_lower.contains("nvenc"),
                    maybe_hw_dev.is_some(),
                    cuda_resize_supported_for_quality(resize_quality),
                    scale_cuda_filter_available(),
                );
                if dimensions_change
                    || matches!(resize_backend, ResizeBackend::Cuda | ResizeBackend::Auto)
                {
                    info!(
                        "CUDA resize prerequisites: dimensions_change={}, cuda_hw_decode={}, hardware_encoder={}, nvenc_encoder={}, cuda_hw_device={}, quality_supported={}, linked_scale_cuda_filter={}",
                        cuda_resize_prereqs.dimensions_change,
                        cuda_resize_prereqs.cuda_hw_decode,
                        cuda_resize_prereqs.hardware_encoder,
                        cuda_resize_prereqs.nvenc_encoder,
                        cuda_resize_prereqs.cuda_hw_device,
                        cuda_resize_prereqs.quality_supported,
                        cuda_resize_prereqs.linked_scale_cuda_filter,
                    );
                }
                active_resize_backend =
                    select_resize_backend(resize_backend, &cuda_resize_prereqs)?;
                if matches!(active_resize_backend, ResizeBackend::Cuda) {
                    info!(
                        "Resize backend selected: cuda (scale_cuda, quality {}, {}x{} -> {}x{})",
                        resize_quality,
                        input_stream_codecpar.width,
                        input_stream_codecpar.height,
                        encode_context.width,
                        encode_context.height
                    );
                    encode_context.set_pix_fmt(ffi::AV_PIX_FMT_CUDA);
                    if let Some(device) = maybe_hw_dev {
                        attach_cuda_encoder_frames_context(
                            &mut encode_context,
                            device,
                            ffi::AV_PIX_FMT_YUV420P,
                        )?;
                    }
                } else {
                    info!("Resize backend selected: software (libswscale)");
                }

                let src_par = stream.codecpar();
                info!(
                    "Video stream {}: {}x{} {} -> {}x{} {}{}",
                    output_stream.index,
                    src_par.width,
                    src_par.height,
                    codec_name(src_par.codec_id),
                    encode_context.width,
                    encode_context.height,
                    describe_codec(target_video_codec),
                    if requested_video_quality == VideoQuality::MatchSource {
                        format!(
                            " (~{} approx)",
                            nearest_video_preset(
                                encode_context.width,
                                encode_context.height,
                                encode_context.bit_rate
                            )
                        )
                    } else {
                        String::new()
                    }
                );
                info!(
                    "Prepared video stream {} -> {}x{} (target {} bps)",
                    output_stream.index,
                    encode_context.width,
                    encode_context.height,
                    encode_context.bit_rate
                );
                _video_streams_seen += 1;
                video_streams_added += 1;
            }
            ffi::AVMEDIA_TYPE_AUDIO => {
                let metadata = stream.metadata().as_deref().cloned();
                output_stream.set_metadata(if strict_video_timing {
                    preserve_audio_name_for_mp4(metadata)
                } else {
                    metadata
                });
                let encoder = AVCodec::find_encoder(target_audio_codec).ok_or_else(|| {
                    anyhow!(
                        "Could not find {} encoder",
                        describe_codec(target_audio_codec)
                    )
                })?;

                encode_context = AVCodecContext::new(&encoder);
                media_type = ffi::AVMEDIA_TYPE_AUDIO;

                if !logged_audio_encoder {
                    let encoder_name = encoder.name().to_string_lossy().into_owned();
                    info!("Audio encoder selected: software ({})", encoder_name);
                    logged_audio_encoder = true;
                }

                set_audio_codec_par(
                    &mut decode_context,
                    &mut encode_context,
                    &mut output_stream,
                    quality_limits,
                    input_stream_codecpar.bit_rate,
                )?;
                let src_audio = stream.codecpar();
                let src_audio_channels = src_audio.ch_layout().nb_channels;
                info!(
                    "Audio stream {}: {} ch @ {} Hz {} -> {} ch @ {} Hz {}{}",
                    output_stream.index,
                    src_audio_channels,
                    src_audio.sample_rate,
                    codec_name(src_audio.codec_id),
                    encode_context.ch_layout.nb_channels,
                    encode_context.sample_rate,
                    describe_codec(target_audio_codec),
                    if requested_audio_quality == AudioQuality::MatchSource {
                        format!(
                            " (~{} approx)",
                            nearest_audio_preset(encode_context.bit_rate)
                        )
                    } else {
                        String::new()
                    }
                );
                info!(
                    "Audio stream {} target bitrate: {} bps",
                    output_stream.index, encode_context.bit_rate
                );
                // Always route decoded audio through swresample. The packet
                // loop writes the converted `AVSamples` buffer into the FIFO,
                // so continuing without a resampler would feed the encoder
                // uninitialized samples rather than valid decoded audio.
                resample_context = Some(
                    init_audio_resampler(&mut decode_context, &mut encode_context).with_context(
                        || {
                            format!(
                                "Failed to initialize audio resampler for input stream {}",
                                stream.index
                            )
                        },
                    )?,
                );

                // Initialize the FIFO buffer to store audio samples to be encoded.
                frame_buffer = Some(AVAudioFifo::new(
                    encode_context.sample_fmt,
                    encode_context.ch_layout.nb_channels,
                    1,
                ));
            }
            ffi::AVMEDIA_TYPE_SUBTITLE => {
                output_stream.set_metadata(stream.metadata().as_deref().cloned());

                let encoder = AVCodec::find_encoder(ffi::AV_CODEC_ID_MOV_TEXT)
                    .ok_or_else(|| anyhow!("Could not find MOV_TEXT encoder"))?;
                encode_context = AVCodecContext::new(&encoder);
                media_type = ffi::AVMEDIA_TYPE_SUBTITLE;
                set_subtitle_codec_par(
                    &mut decode_context,
                    &mut encode_context,
                    &mut output_stream,
                );
                info!(
                    "Subtitle stream {}: {} -> {}",
                    output_stream.index,
                    codec_name(stream.codecpar().codec_id),
                    describe_codec(ffi::AV_CODEC_ID_MOV_TEXT)
                );
            }
            unsupported_type => {
                debug!(
                    "Encountered unsupported stream type ({}). Not setting up Codec.",
                    unsupported_type
                );
                continue;
            }
        }

        let media_label = match media_type {
            ffi::AVMEDIA_TYPE_VIDEO => "video",
            ffi::AVMEDIA_TYPE_AUDIO => "audio",
            ffi::AVMEDIA_TYPE_SUBTITLE => "subtitle",
            _ => "stream",
        };

        if media_type == ffi::AVMEDIA_TYPE_VIDEO {
            if let (Some(profile), Some(level), Some(encoder_name)) = (
                target_h264_profile,
                target_h264_level,
                encoder_name_for_video.as_deref(),
            ) {
                enforce_h264_constraints(&mut encode_context, profile, level, encoder_name);
            }
        }

        if strict_video_timing && media_type == ffi::AVMEDIA_TYPE_VIDEO {
            if decode_context.time_base.num <= 0 || decode_context.time_base.den <= 0 {
                bail!("strict video decoder time base is unavailable");
            }
            encode_context.set_time_base(decode_context.time_base);
            output_stream.set_time_base(decode_context.time_base);
            unsafe {
                (*encode_context.as_mut_ptr()).flags |= ffi::AV_CODEC_FLAG_FRAME_DURATION as i32;
            }
        }
        let open_result = encode_context
            .open(None)
            .with_context(|| format!("Error opening {} encoder", media_label));
        if let Err(err) = open_result {
            if encoder_is_hw && media_type == ffi::AVMEDIA_TYPE_VIDEO {
                return Err(anyhow!(HwEncoderInitError::new(
                    current_encoder_name.unwrap_or_else(|| "unknown".to_string()),
                    err.to_string(),
                )));
            } else {
                return Err(err);
            }
        }
        if strict_video_timing && media_type == ffi::AVMEDIA_TYPE_VIDEO {
            info!("Strict video timing: stream {} decoder time base {}/{}, encoder time base {}/{}, frame rate {}/{}",
                stream.index, decode_context.time_base.num, decode_context.time_base.den,
                encode_context.time_base.num, encode_context.time_base.den,
                encode_context.framerate.num, encode_context.framerate.den);
        }
        if media_type == ffi::AVMEDIA_TYPE_SUBTITLE {
            sanitize_mov_text_encode_context_header(&mut encode_context);
        }

        output_stream.set_codecpar(encode_context.extract_codecpar());
        if media_type == ffi::AVMEDIA_TYPE_SUBTITLE {
            sanitize_mov_text_stream_header(&mut output_stream);
        }

        let stream_process_context = StreamProcessingContext {
            decode_context,
            encode_context,
            input_stream_index: InputStreamId::new(stream.index),
            output_stream_index: OutputStreamId::new(output_stream.index),
            media_type,
            strict_video_timing,
            frame_buffer,
            resample_context,
            pts: AtomicI64::new(0),
            last_written_dts: None,
            skip_stream: false,
            subtitle_failure_policy,
            audio_decode_error_limits,
            audio_decode_errors: AudioDecodeErrorTracker::default(),
            hw_device_ctx: hw_device_ctx_ptr,
            decoder_name: decoder.name().to_string_lossy().into_owned(),
            resize_quality,
            resize_backend: active_resize_backend,
            cuda_resize_filter: None,
        };

        stream_contexts.push(stream_process_context);
    }

    write_output_header(&mut output_format_context, video_streams_added)?;
    process_packets(
        &mut input_format_context,
        &mut stream_contexts,
        &mut output_format_context,
        &mut progress_tracker,
    )?;
    check_audio_decode_errors(&stream_contexts)?;
    flush_stream_contexts(&mut stream_contexts, &mut output_format_context)?;

    if let Some(progress) = progress_tracker.as_mut() {
        progress.finish();
    }

    log_output_stream_summaries(
        &stream_contexts,
        target_video_codec,
        target_audio_codec,
        requested_video_quality,
        requested_audio_quality,
    );

    output_format_context.write_trailer()?;

    let h264_verification = verify_h264_output(H264VerificationRequest {
        target_video_codec,
        skip_codec_check,
        desired_h264_profile,
        desired_h264_level,
        output_file,
        output_path,
        last_video_encoder_name: last_video_encoder_name.as_deref(),
        hardware_encoder_used,
    })?;

    Ok(ConversionOutcome { h264_verification })
}

#[derive(Clone, Copy, Debug)]
struct CudaResizePrerequisites {
    dimensions_change: bool,
    cuda_hw_decode: bool,
    hardware_encoder: bool,
    nvenc_encoder: bool,
    cuda_hw_device: bool,
    quality_supported: bool,
    linked_scale_cuda_filter: bool,
}

impl CudaResizePrerequisites {
    fn new(
        dimensions_change: bool,
        cuda_hw_decode: bool,
        hardware_encoder: bool,
        nvenc_encoder: bool,
        cuda_hw_device: bool,
        quality_supported: bool,
        linked_scale_cuda_filter: bool,
    ) -> Self {
        Self {
            dimensions_change,
            cuda_hw_decode,
            hardware_encoder,
            nvenc_encoder,
            cuda_hw_device,
            quality_supported,
            linked_scale_cuda_filter,
        }
    }

    fn available(self) -> bool {
        self.dimensions_change
            && self.cuda_hw_decode
            && self.hardware_encoder
            && self.nvenc_encoder
            && self.cuda_hw_device
            && self.quality_supported
            && self.linked_scale_cuda_filter
    }

    fn missing_reasons(self) -> Vec<&'static str> {
        let mut reasons = Vec::new();
        if !self.dimensions_change {
            reasons.push("video dimensions are unchanged");
        }
        if !self.cuda_hw_decode {
            reasons.push("CUDA hardware decode is inactive");
        }
        if !self.hardware_encoder {
            reasons.push("hardware encoder is inactive");
        }
        if !self.nvenc_encoder {
            reasons.push("selected encoder is not NVENC");
        }
        if !self.cuda_hw_device {
            reasons.push("CUDA hardware device is unavailable");
        }
        if !self.quality_supported {
            reasons.push("resize quality is not scale_cuda-compatible (supported: bilinear, bicubic, lanczos)");
        }
        if !self.linked_scale_cuda_filter {
            reasons.push("linked FFmpeg filter 'scale_cuda' is missing");
        }
        reasons
    }

    fn missing_reason_summary(self) -> String {
        self.missing_reasons().join("; ")
    }
}

fn select_resize_backend(
    requested: ResizeBackend,
    prerequisites: &CudaResizePrerequisites,
) -> Result<ResizeBackend> {
    if !prerequisites.dimensions_change {
        return Ok(ResizeBackend::Software);
    }

    match requested {
        ResizeBackend::Software => Ok(ResizeBackend::Software),
        ResizeBackend::Auto if prerequisites.available() => Ok(ResizeBackend::Cuda),
        ResizeBackend::Auto => {
            info!(
                "CUDA resize unavailable; falling back to software resize: {}",
                prerequisites.missing_reason_summary()
            );
            Ok(ResizeBackend::Software)
        }
        ResizeBackend::Cuda if prerequisites.available() => Ok(ResizeBackend::Cuda),
        ResizeBackend::Cuda => bail!(
            "--resize-backend=cuda unavailable: {}",
            prerequisites.missing_reason_summary()
        ),
    }
}

/// Writes the container header and improves the error when multi-video output is unsupported.
fn write_output_header(
    output_format_context: &mut AVFormatContextOutput,
    video_streams_added: usize,
) -> Result<()> {
    if let Err(e) = write_container_header(output_format_context) {
        if video_streams_added > 1 {
            bail!(
                "Failed to write container header ({}). The output container may not support multiple video streams. Try --unsupported-video-policy=ignore to drop extra video streams.",
                e
            );
        }
        return Err(anyhow!(e)).context("Error writing output file header");
    }
    Ok(())
}

/// Reads, routes, and processes all demuxed packets through their stream contexts.
fn process_packets(
    input_format_context: &mut AVFormatContextInput,
    stream_contexts: &mut [StreamProcessingContext],
    output_format_context: &mut AVFormatContextOutput,
    progress_tracker: &mut Option<ProgressTracker>,
) -> Result<()> {
    loop {
        let mut packet = match input_format_context.read_packet()? {
            Some(x) => x,
            None => break,
        };

        let Some(stream_processing_context) = stream_contexts
            .iter_mut()
            .find(|context| context.input_stream_index.as_i32() == packet.stream_index)
        else {
            debug!(
                "Skipping packet for stream {} with no processing context (likely attachment).",
                packet.stream_index
            );
            continue;
        };

        let input_stream: &rsmpeg::avformat::AVStreamRef<'_> =
            &input_format_context.streams()[packet.stream_index as usize];
        match stream_processing_context.media_type {
            ffi::AVMEDIA_TYPE_VIDEO => process_video_stream(
                stream_processing_context,
                input_stream,
                output_format_context,
                &mut packet,
                progress_tracker.as_mut(),
            )?,
            ffi::AVMEDIA_TYPE_AUDIO => process_audio_stream(
                stream_processing_context,
                input_stream,
                output_format_context,
                &mut packet,
            )?,
            ffi::AVMEDIA_TYPE_SUBTITLE => process_subtitle_stream(
                stream_processing_context,
                input_stream,
                output_format_context,
                &mut packet,
            )?,
            unsupported_type => {
                debug!(
                    "Encountered unsupported stream type ({}). Not setting up Codec.",
                    unsupported_type
                );
            }
        }
    }
    Ok(())
}

/// Reports dropped invalid audio packets per stream and applies the
/// end-of-stream `--audio-decode-error-max-ratio` limit.
///
/// The per-packet count limit is enforced while decoding; the ratio can only be
/// judged once every packet of the stream has been read. A ratio failure is a
/// `DecoderError` so the caller does not retry the conversion with another
/// encoder, which would hit the same damaged input.
fn check_audio_decode_errors(stream_contexts: &[StreamProcessingContext]) -> Result<()> {
    for context in stream_contexts {
        if context.media_type != ffi::AVMEDIA_TYPE_AUDIO {
            continue;
        }
        let errors = &context.audio_decode_errors;
        if errors.gap_filled_samples > 0 {
            warn!(
                "Audio stream {} (decoder='{}'): filled {} samples ({:.1}s) of missing audio with silence to keep it in sync",
                context.input_stream_index,
                context.decoder_name,
                errors.gap_filled_samples,
                errors.gap_filled_samples as f64
                    / f64::from(context.encode_context.sample_rate.max(1))
            );
        }
        if errors.dropped == 0 {
            continue;
        }
        warn!(
            "Audio stream {} (decoder='{}'): dropped {} of {} packets ({:.2}%) as invalid data; inserted {} samples of silence",
            context.input_stream_index,
            context.decoder_name,
            errors.dropped,
            errors.packets,
            errors.drop_ratio() * 100.0,
            errors.padded_samples
        );
        if errors.exceeds_ratio(&context.audio_decode_error_limits) {
            return Err(anyhow!(DecoderError::new(
                context.decoder_name.clone(),
                context.input_stream_index.as_i32(),
                format!(
                    "{} of {} packets ({:.2}%) were invalid, above --audio-decode-error-max-ratio={}",
                    errors.dropped,
                    errors.packets,
                    errors.drop_ratio() * 100.0,
                    context.audio_decode_error_limits.max_ratio
                ),
            )));
        }
    }
    Ok(())
}

/// Flushes all encoders and drains buffered audio data before container finalization.
fn flush_stream_contexts(
    stream_contexts: &mut [StreamProcessingContext],
    output_format_context: &mut AVFormatContextOutput,
) -> Result<()> {
    for context in stream_contexts {
        match context.media_type {
            ffi::AVMEDIA_TYPE_VIDEO => {
                flush_video_decoder(context, output_format_context)
                    .context("Failed to flush video decoder.")?;
                encode_and_write_frame(
                    &mut context.encode_context,
                    output_format_context,
                    context.output_stream_index.as_usize(),
                    None,
                    &mut context.last_written_dts,
                )
                .context("Failed to flush video encoder.")?;
            }
            ffi::AVMEDIA_TYPE_AUDIO => {
                if let Some(fifo) = context.frame_buffer.as_mut() {
                    while fifo.size() > 0 {
                        load_encode_and_write(
                            fifo,
                            output_format_context,
                            &mut context.encode_context,
                            context.output_stream_index.as_i32(),
                            &mut context.pts,
                            &mut context.last_written_dts,
                        )
                        .context("Failed to drain buffered audio samples.")?;
                    }
                }
                encode_and_write_frame(
                    &mut context.encode_context,
                    output_format_context,
                    context.output_stream_index.as_usize(),
                    None,
                    &mut context.last_written_dts,
                )
                .context("Failed to flush audio encoder.")?;
            }
            ffi::AVMEDIA_TYPE_SUBTITLE => {}
            unsupported_type => {
                debug!(
                    "Encountered unsupported stream type ({}). Not flushing.",
                    unsupported_type
                );
            }
        }
    }
    Ok(())
}

/// Logs final per-stream output characteristics after all data has been encoded.
fn log_output_stream_summaries(
    stream_contexts: &[StreamProcessingContext],
    target_video_codec: ffi::AVCodecID,
    target_audio_codec: ffi::AVCodecID,
    requested_video_quality: VideoQuality,
    requested_audio_quality: AudioQuality,
) {
    for context in stream_contexts {
        match context.media_type {
            ffi::AVMEDIA_TYPE_VIDEO => {
                let preset = if requested_video_quality == VideoQuality::MatchSource {
                    format!(
                        " (~{} approx)",
                        nearest_video_preset(
                            context.encode_context.width,
                            context.encode_context.height,
                            context.encode_context.bit_rate,
                        )
                    )
                } else {
                    String::new()
                };
                if target_video_codec == ffi::AV_CODEC_ID_H264 {
                    info!(
                        "Output video stream {} summary: {}x{} {}{}, bitrate {} bps, profile {}, level {}",
                        context.output_stream_index,
                        context.encode_context.width,
                        context.encode_context.height,
                        describe_codec(target_video_codec),
                        preset,
                        context.encode_context.bit_rate,
                        describe_h264_profile(context.encode_context.profile),
                        describe_h264_level(context.encode_context.level)
                    );
                } else {
                    info!(
                        "Output video stream {} summary: {}x{} {}{}, bitrate {} bps",
                        context.output_stream_index,
                        context.encode_context.width,
                        context.encode_context.height,
                        describe_codec(target_video_codec),
                        preset,
                        context.encode_context.bit_rate
                    );
                }
            }
            ffi::AVMEDIA_TYPE_AUDIO => {
                let preset = if requested_audio_quality == AudioQuality::MatchSource {
                    format!(
                        " (~{} approx)",
                        nearest_audio_preset(context.encode_context.bit_rate)
                    )
                } else {
                    String::new()
                };
                info!(
                    "Output audio stream {} summary: {} ch @ {} Hz {}{}, bitrate {} bps",
                    context.output_stream_index,
                    context.encode_context.ch_layout.nb_channels,
                    context.encode_context.sample_rate,
                    describe_codec(target_audio_codec),
                    preset,
                    context.encode_context.bit_rate
                );
            }
            ffi::AVMEDIA_TYPE_SUBTITLE => {
                info!(
                    "Output subtitle stream {} summary: {}",
                    context.output_stream_index,
                    describe_codec(ffi::AV_CODEC_ID_MOV_TEXT)
                );
            }
            _ => {}
        }
    }
}

/// Runs post-write H.264 profile/level validation when enabled and applicable.
struct H264VerificationRequest<'a> {
    target_video_codec: ffi::AVCodecID,
    skip_codec_check: bool,
    desired_h264_profile: Option<H264Profile>,
    desired_h264_level: Option<H264Level>,
    output_file: &'a CStr,
    output_path: &'a Path,
    last_video_encoder_name: Option<&'a str>,
    hardware_encoder_used: bool,
}

fn verify_h264_output(request: H264VerificationRequest<'_>) -> Result<Option<H264Verification>> {
    if request.target_video_codec != ffi::AV_CODEC_ID_H264 {
        return Ok(None);
    }
    if request.skip_codec_check {
        info!("Skipping H.264 profile/level verification (--skip-codec-check).");
        return Ok(None);
    }
    if let (Some(expected_profile), Some(expected_level)) =
        (request.desired_h264_profile, request.desired_h264_level)
    {
        let verification = verify_output_h264_profile_level(
            request.output_file,
            request.output_path,
            expected_profile,
            expected_level,
            request.last_video_encoder_name,
            request.hardware_encoder_used,
        )?;
        return Ok(Some(verification));
    }
    Ok(None)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn available_cuda_resize_prerequisites() -> CudaResizePrerequisites {
        CudaResizePrerequisites::new(true, true, true, true, true, true, true)
    }

    #[test]
    fn mp4_audio_name_is_used_only_when_title_is_absent() {
        let name = CString::new("Muzyka żółć").unwrap();
        let dict = AVDictionary::new(cstr::cstr!("name"), &name, 0).set(
            cstr::cstr!("handler_name"),
            cstr::cstr!("SoundHandler"),
            0,
        );
        let result = preserve_audio_name_for_mp4(Some(dict)).unwrap();
        assert_eq!(
            result.get(cstr::cstr!("title"), None, 0).unwrap().value(),
            name.as_c_str()
        );
        assert_eq!(
            result.get(cstr::cstr!("name"), None, 0).unwrap().value(),
            name.as_c_str()
        );
        assert_eq!(
            result
                .get(cstr::cstr!("handler_name"), None, 0)
                .unwrap()
                .value(),
            cstr::cstr!("SoundHandler")
        );
        let existing = AVDictionary::new(cstr::cstr!("name"), &name, 0).set(
            cstr::cstr!("title"),
            cstr::cstr!("Other"),
            0,
        );
        let result = preserve_audio_name_for_mp4(Some(existing)).unwrap();
        assert_eq!(
            result.get(cstr::cstr!("title"), None, 0).unwrap().value(),
            cstr::cstr!("Other")
        );
        assert_eq!(
            result.get(cstr::cstr!("name"), None, 0).unwrap().value(),
            name.as_c_str()
        );
        let empty = AVDictionary::new(cstr::cstr!("name"), cstr::cstr!(""), 0);
        assert!(preserve_audio_name_for_mp4(Some(empty))
            .unwrap()
            .get(cstr::cstr!("title"), None, 0)
            .is_none());
        assert!(preserve_audio_name_for_mp4(None).is_none());
    }

    #[test]
    fn cuda_resize_backend_is_ignored_when_dimensions_do_not_change() {
        let prerequisites =
            CudaResizePrerequisites::new(false, false, false, false, false, false, false);
        assert_eq!(
            select_resize_backend(ResizeBackend::Cuda, &prerequisites).unwrap(),
            ResizeBackend::Software
        );
    }

    #[test]
    fn auto_resize_backend_prefers_cuda_only_when_available() {
        let available = available_cuda_resize_prerequisites();
        assert_eq!(
            select_resize_backend(ResizeBackend::Auto, &available).unwrap(),
            ResizeBackend::Cuda
        );
        let unavailable = CudaResizePrerequisites::new(true, true, true, true, true, true, false);
        assert_eq!(
            select_resize_backend(ResizeBackend::Auto, &unavailable).unwrap(),
            ResizeBackend::Software
        );
    }

    #[test]
    fn required_cuda_resize_backend_fails_with_missing_reason() {
        let prerequisites = CudaResizePrerequisites::new(true, true, true, true, true, true, false);
        let err = select_resize_backend(ResizeBackend::Cuda, &prerequisites).unwrap_err();
        assert!(
            err.to_string()
                .contains("linked FFmpeg filter 'scale_cuda' is missing"),
            "unexpected error: {err}"
        );
    }
}
