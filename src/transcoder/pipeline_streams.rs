//! Stream-processing routines that execute per-stream decode/encode flows for video, audio, and subtitle data.

use anyhow::{anyhow, bail, Context, Result};
use libc::EINVAL;
use log::{debug, error, trace, warn};
use rsmpeg::avcodec::{AVCodecContext, AVPacket};
use rsmpeg::avformat::{AVFormatContextOutput, AVStreamRef};
use rsmpeg::avutil::{AVAudioFifo, AVFrame, AVSamples};
use rsmpeg::error::RsmpegError;
use rsmpeg::ffi;
use std::ffi::CStr;
use std::sync::atomic::{AtomicI64, Ordering};

use crate::ffmpeg_utils::{
    add_samples_to_fifo, encode_and_write_frame, init_output_audio_frame, is_eagain_error,
    is_invalid_data_error, ProgressTracker, StreamProcessingContext,
};
use crate::transcoder::ffmpeg_diagnostics::{av_error_to_string, pix_fmt_name};
use crate::transcoder::ffmpeg_ext::copy_payload_into_packet;
use crate::transcoder::h264::DecoderError;
use crate::transcoder::pipeline_audio_errors::{AudioDecodeErrorAction, AudioTimelineAction};
use crate::transcoder::pipeline_codec::preferred_audio_frame_size;
use crate::transcoder::pipeline_colour::colour_aware_sws_context;
use crate::transcoder::timestamp::{
    best_effort_frame_pts, enforce_monotonic_dts, rescale_timestamp, subtitle_dts, subtitle_pts,
};
use crate::types::{ResizeBackend, ResizeQuality, SubtitleFailurePolicy};

fn sws_flags_for_resize_quality(quality: ResizeQuality) -> ffi::SwsFlags {
    let kernel = match quality {
        ResizeQuality::FastBilinear => ffi::SWS_FAST_BILINEAR,
        ResizeQuality::Bilinear => ffi::SWS_BILINEAR,
        ResizeQuality::Bicubic => ffi::SWS_BICUBIC,
        ResizeQuality::Lanczos => ffi::SWS_LANCZOS,
        ResizeQuality::Spline => ffi::SWS_SPLINE,
    };
    kernel | ffi::SWS_ACCURATE_RND
}

fn sws_flags_for_frame_transform(
    quality: ResizeQuality,
    source_width: i32,
    source_height: i32,
    target_width: i32,
    target_height: i32,
) -> ffi::SwsFlags {
    if source_width == target_width && source_height == target_height {
        return ffi::SWS_FAST_BILINEAR | ffi::SWS_ACCURATE_RND;
    }
    sws_flags_for_resize_quality(quality)
}

fn ensure_software_frame(frame: AVFrame) -> Result<AVFrame> {
    if frame.format == ffi::AV_PIX_FMT_CUDA {
        let transfer_format = unsafe {
            let hw_frames_ctx = (*frame.as_ptr()).hw_frames_ctx;
            if hw_frames_ctx.is_null() {
                warn!("CUDA frame is missing hw_frames_ctx; falling back to NV12 transfer format.");
                ffi::AV_PIX_FMT_NV12
            } else {
                let frames_ctx_ptr = (*hw_frames_ctx).data as *const ffi::AVHWFramesContext;
                if frames_ctx_ptr.is_null() {
                    warn!("CUDA frame hw_frames_ctx has null data; falling back to NV12.");
                    ffi::AV_PIX_FMT_NV12
                } else {
                    let sw_format = (*frames_ctx_ptr).sw_format;
                    if sw_format == ffi::AV_PIX_FMT_NONE {
                        warn!(
                            "CUDA frame reports AV_PIX_FMT_NONE sw_format; falling back to NV12."
                        );
                        ffi::AV_PIX_FMT_NV12
                    } else {
                        sw_format
                    }
                }
            }
        };

        let mut sw_frame = AVFrame::new();
        sw_frame.set_format(transfer_format);
        sw_frame.set_width(frame.width);
        sw_frame.set_height(frame.height);
        sw_frame.set_pts(frame.pts);
        sw_frame.set_time_base(frame.time_base);
        unsafe {
            let ret = ffi::av_hwframe_transfer_data(sw_frame.as_mut_ptr(), frame.as_ptr(), 0);
            if ret < 0 {
                bail!(
                    "Failed to transfer CUDA frame to system memory: {}",
                    av_error_to_string(ret)
                );
            }
            (*sw_frame.as_mut_ptr()).best_effort_timestamp =
                (*frame.as_ptr()).best_effort_timestamp;
        }
        debug!(
            "Transferred CUDA frame {}x{} from {} to software format {}",
            frame.width,
            frame.height,
            pix_fmt_name(frame.format as ffi::AVPixelFormat),
            pix_fmt_name(transfer_format)
        );
        Ok(sw_frame)
    } else {
        Ok(frame)
    }
}

pub(crate) fn process_video_stream(
    stream_processing_context: &mut StreamProcessingContext,
    input_stream: &AVStreamRef,
    output_format_context: &mut AVFormatContextOutput,
    packet: &mut AVPacket,
    progress: Option<&mut ProgressTracker>,
) -> Result<()> {
    packet.rescale_ts(
        input_stream.time_base,
        stream_processing_context.decode_context.time_base,
    );

    match stream_processing_context
        .decode_context
        .send_packet(Some(packet))
    {
        Ok(_) | Err(RsmpegError::DecoderFlushedError) => {}
        Err(e) if is_eagain_error(&e) => return Ok(()),
        Err(e) => {
            error!(
                "Video decoder send_packet failure on stream {} (decoder='{}', pts={}, dts={}, duration={}, tb={}/{}): {}",
                stream_processing_context.input_stream_index,
                stream_processing_context.decoder_name,
                packet.pts,
                packet.dts,
                packet.duration,
                stream_processing_context.decode_context.time_base.num,
                stream_processing_context.decode_context.time_base.den,
                e
            );
            return Err(anyhow!(DecoderError::new(
                stream_processing_context.decoder_name.clone(),
                stream_processing_context.input_stream_index.as_i32(),
                e.to_string(),
            )));
        }
    }

    drain_video_decoder(
        stream_processing_context,
        output_format_context,
        progress,
        Some(packet),
    )?;
    Ok(())
}

#[derive(Debug)]
pub(crate) struct StrictVideoTimingError(pub(crate) &'static str);

impl std::fmt::Display for StrictVideoTimingError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "strict video frame duration {}", self.0)
    }
}

impl std::error::Error for StrictVideoTimingError {}

fn exact_video_frame_duration(
    duration: i64,
    source: ffi::AVRational,
    output: ffi::AVRational,
) -> std::result::Result<i64, StrictVideoTimingError> {
    if duration <= 0 || source.num <= 0 || source.den <= 0 || output.num <= 0 || output.den <= 0 {
        return Err(StrictVideoTimingError("is unavailable"));
    }
    let numerator = i128::from(duration) * i128::from(source.num) * i128::from(output.den);
    let denominator = i128::from(source.den) * i128::from(output.num);
    if numerator % denominator != 0 {
        return Err(StrictVideoTimingError("cannot be represented exactly"));
    }
    i64::try_from(numerator / denominator).map_err(|_| StrictVideoTimingError("overflow"))
}

fn drain_video_decoder(
    stream_processing_context: &mut StreamProcessingContext,
    output_format_context: &mut AVFormatContextOutput,
    mut progress: Option<&mut ProgressTracker>,
    last_packet: Option<&AVPacket>,
) -> Result<usize> {
    let mut decoded_frames = 0;
    let mut warned_drain = false;

    loop {
        let frame = match stream_processing_context.decode_context.receive_frame() {
            Ok(frame) => frame,
            Err(RsmpegError::DecoderDrainError) | Err(RsmpegError::DecoderFlushedError) => {
                if !std::mem::replace(&mut warned_drain, true) {
                    debug!(
                        "Video decoder drained/flushed for stream {}",
                        stream_processing_context.input_stream_index
                    );
                }
                break;
            }
            Err(e) if is_eagain_error(&e) => {
                debug!(
                    "Video decoder returned EAGAIN for stream {}",
                    stream_processing_context.input_stream_index
                );
                break;
            }
            Err(e) => {
                error!(
                    "Video decoder receive_frame failure on stream {} (decoder='{}', last-packet pts={}, dts={}, duration={}, tb={}/{}): {}",
                    stream_processing_context.input_stream_index,
                    stream_processing_context.decoder_name,
                    last_packet.map_or(ffi::AV_NOPTS_VALUE, |packet| packet.pts),
                    last_packet.map_or(ffi::AV_NOPTS_VALUE, |packet| packet.dts),
                    last_packet.map_or(0, |packet| packet.duration),
                    stream_processing_context.decode_context.time_base.num,
                    stream_processing_context.decode_context.time_base.den,
                    e
                );
                return Err(anyhow!(DecoderError::new(
                    stream_processing_context.decoder_name.clone(),
                    stream_processing_context.input_stream_index.as_i32(),
                    format!("receive_frame failed: {}", e),
                )));
            }
        };

        decoded_frames += 1;
        if let Some(progress) = progress.as_deref_mut() {
            progress.report(
                frame.best_effort_timestamp,
                stream_processing_context.decode_context.time_base,
            );
        }

        let rescaled_pts = rescale_timestamp(
            best_effort_frame_pts(&frame),
            stream_processing_context.decode_context.time_base,
            stream_processing_context.encode_context.time_base,
        );

        let strict_duration = if stream_processing_context.strict_video_timing {
            Some(
                exact_video_frame_duration(
                    frame.duration,
                    stream_processing_context.decode_context.time_base,
                    stream_processing_context.encode_context.time_base,
                )
                .with_context(|| {
                    format!(
                        "decoded frame duration {} in time base {}/{}; encoder time base {}/{}",
                        frame.duration,
                        stream_processing_context.decode_context.time_base.num,
                        stream_processing_context.decode_context.time_base.den,
                        stream_processing_context.encode_context.time_base.num,
                        stream_processing_context.encode_context.time_base.den,
                    )
                })?,
            )
        } else {
            None
        };
        let mut new_frame = if matches!(
            stream_processing_context.resize_backend,
            ResizeBackend::Cuda
        ) {
            resize_cuda_frame(stream_processing_context, &frame, rescaled_pts)?
        } else {
            resize_software_frame(stream_processing_context, frame, rescaled_pts)?
        };

        if let Some(duration) = strict_duration {
            unsafe {
                (*new_frame.as_mut_ptr()).duration = duration;
            }
        }
        encode_and_write_frame(
            &mut stream_processing_context.encode_context,
            output_format_context,
            stream_processing_context.output_stream_index.as_usize(),
            Some(new_frame),
            &mut stream_processing_context.last_written_dts,
        )?;
    }

    Ok(decoded_frames)
}

pub(crate) fn flush_video_decoder(
    stream_processing_context: &mut StreamProcessingContext,
    output_format_context: &mut AVFormatContextOutput,
) -> Result<()> {
    loop {
        match stream_processing_context.decode_context.send_packet(None) {
            Ok(()) | Err(RsmpegError::DecoderFlushedError) => break,
            Err(e) if is_eagain_error(&e) => {
                if drain_video_decoder(
                    stream_processing_context,
                    output_format_context,
                    None,
                    None,
                )? == 0
                {
                    bail!("Video decoder could not accept end of stream or produce a frame");
                }
            }
            Err(e) => {
                return Err(anyhow!(DecoderError::new(
                    stream_processing_context.decoder_name.clone(),
                    stream_processing_context.input_stream_index.as_i32(),
                    format!("video decoder flush failed: {}", e),
                )));
            }
        }
    }
    drain_video_decoder(stream_processing_context, output_format_context, None, None)?;
    Ok(())
}

#[derive(Debug)]
pub(crate) struct CudaResizeInputNotCuda {
    pub(crate) format: i32,
}

impl std::fmt::Display for CudaResizeInputNotCuda {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "CUDA resize requires CUDA input frames, but the decoder returned format {}",
            self.format
        )
    }
}

impl std::error::Error for CudaResizeInputNotCuda {}

fn resize_cuda_frame(
    stream_processing_context: &mut StreamProcessingContext,
    frame: &AVFrame,
    rescaled_pts: i64,
) -> Result<AVFrame> {
    if frame.format != ffi::AV_PIX_FMT_CUDA {
        return Err(CudaResizeInputNotCuda {
            format: frame.format,
        }
        .into());
    }

    let source_width = frame.width;
    let source_height = frame.height;
    let target_width = stream_processing_context.encode_context.width;
    let target_height = stream_processing_context.encode_context.height;
    let quality = stream_processing_context.resize_quality;

    let needs_new_filter = stream_processing_context
        .cuda_resize_filter
        .as_ref()
        .map(|filter| {
            !filter.is_compatible(
                source_width,
                source_height,
                target_width,
                target_height,
                quality,
            )
        })
        .unwrap_or(true);

    if needs_new_filter {
        stream_processing_context.cuda_resize_filter = Some(
            crate::transcoder::cuda_resize::CudaResizeFilter::new(
                frame,
                stream_processing_context.decode_context.time_base,
                target_width,
                target_height,
                quality,
            )
            .context("Failed to initialize CUDA resize filter")?,
        );
    }

    let filter = stream_processing_context
        .cuda_resize_filter
        .as_mut()
        .context("CUDA resize filter was not initialized")?;
    let mut new_frame = filter
        .process_frame(frame)
        .context("Failed to resize frame with CUDA filter graph")?;
    new_frame.set_time_base(stream_processing_context.encode_context.time_base);
    if rescaled_pts != ffi::AV_NOPTS_VALUE {
        new_frame.set_pts(rescaled_pts);
    }
    Ok(new_frame)
}

fn resize_software_frame(
    stream_processing_context: &mut StreamProcessingContext,
    frame: AVFrame,
    rescaled_pts: i64,
) -> Result<AVFrame> {
    let frame = ensure_software_frame(frame)?;

    let mut new_frame = AVFrame::new();
    new_frame.set_width(stream_processing_context.encode_context.width);
    new_frame.set_height(stream_processing_context.encode_context.height);
    new_frame.set_format(ffi::AV_PIX_FMT_YUV420P);
    new_frame.alloc_buffer().context("Error allocating ")?;

    let source_width = frame.width;
    let source_height = frame.height;
    let dst_matrix = stream_processing_context.encode_context.colorspace;
    let mut sws_context = colour_aware_sws_context(
        &frame,
        stream_processing_context.encode_context.width,
        stream_processing_context.encode_context.height,
        stream_processing_context.encode_context.pix_fmt,
        sws_flags_for_frame_transform(
            stream_processing_context.resize_quality,
            source_width,
            source_height,
            stream_processing_context.encode_context.width,
            stream_processing_context.encode_context.height,
        ),
        dst_matrix,
    )
    .context("Failed to create a swscale context.")?;
    unsafe {
        let out = new_frame.as_mut_ptr();
        (*out).colorspace = dst_matrix;
        (*out).color_range = ffi::AVCOL_RANGE_MPEG;
        (*out).color_primaries = stream_processing_context.encode_context.color_primaries;
        (*out).color_trc = stream_processing_context.encode_context.color_trc;
    }

    new_frame.set_time_base(stream_processing_context.encode_context.time_base);
    if rescaled_pts != ffi::AV_NOPTS_VALUE {
        new_frame.set_pts(rescaled_pts);
    }

    sws_context
        .scale_frame(&frame, 0, source_height, &mut new_frame)
        .context("Failed to scale frame.")?;
    Ok(new_frame)
}

pub(crate) fn process_audio_stream(
    stream_processing_context: &mut StreamProcessingContext,
    input_stream: &AVStreamRef,
    output_format_context: &mut AVFormatContextOutput,
    packet: &mut AVPacket,
) -> Result<()> {
    packet.rescale_ts(
        input_stream.time_base,
        stream_processing_context.decode_context.time_base,
    );

    if stream_processing_context.frame_buffer.is_none() {
        bail!(
            "Missing audio FIFO buffer for stream {}",
            stream_processing_context.input_stream_index
        );
    }

    stream_processing_context
        .audio_decode_errors
        .record_packet();

    match stream_processing_context
        .decode_context
        .send_packet(Some(packet))
    {
        Ok(_) | Err(RsmpegError::DecoderFlushedError) => {}
        Err(e) if is_eagain_error(&e) => return Ok(()),
        Err(e) if is_invalid_data_error(&e) => {
            return drop_invalid_audio_packet(
                stream_processing_context,
                output_format_context,
                packet,
                &e,
                "send_packet",
            );
        }
        Err(e) => {
            error!(
                "Audio decoder send_packet failure on stream {} (decoder='{}', pts={}, dts={}, duration={}, tb={}/{}): {}",
                stream_processing_context.input_stream_index,
                stream_processing_context.decoder_name,
                packet.pts,
                packet.dts,
                packet.duration,
                stream_processing_context.decode_context.time_base.num,
                stream_processing_context.decode_context.time_base.den,
                e
            );
            return Err(anyhow!(DecoderError::new(
                stream_processing_context.decoder_name.clone(),
                stream_processing_context.input_stream_index.as_i32(),
                e.to_string(),
            )));
        }
    }

    let mut warned_drain = false;

    loop {
        let frame = match stream_processing_context.decode_context.receive_frame() {
            Ok(frame) => frame,
            Err(RsmpegError::DecoderDrainError) | Err(RsmpegError::DecoderFlushedError) => {
                if !std::mem::replace(&mut warned_drain, true) {
                    debug!(
                        "Audio decoder drained/flushed for stream {}",
                        stream_processing_context.input_stream_index
                    );
                }
                break;
            }
            Err(e) if is_eagain_error(&e) => {
                debug!(
                    "Audio decoder returned EAGAIN for stream {}",
                    stream_processing_context.input_stream_index
                );
                break;
            }
            Err(e) if is_invalid_data_error(&e) => {
                // The decoder consumed the packet but could not produce its
                // frame; later frames may still be pending, so keep receiving.
                drop_invalid_audio_packet(
                    stream_processing_context,
                    output_format_context,
                    packet,
                    &e,
                    "receive_frame",
                )?;
                continue;
            }
            Err(e) => {
                error!(
                    "Audio decoder receive_frame failure on stream {} (decoder='{}', last-packet pts={}, dts={}, duration={}, tb={}/{}): {}",
                    stream_processing_context.input_stream_index,
                    stream_processing_context.decoder_name,
                    packet.pts,
                    packet.dts,
                    packet.duration,
                    stream_processing_context.decode_context.time_base.num,
                    stream_processing_context.decode_context.time_base.den,
                    e
                );
                return Err(anyhow!(DecoderError::new(
                    stream_processing_context.decoder_name.clone(),
                    stream_processing_context.input_stream_index.as_i32(),
                    format!("receive_frame failed: {}", e),
                )));
            }
        };

        stream_processing_context
            .audio_decode_errors
            .last_frame_samples = frame.nb_samples;
        fill_audio_timestamp_gap(stream_processing_context, output_format_context, &frame)?;

        let Some(fifo) = stream_processing_context.frame_buffer.as_mut() else {
            bail!(
                "Missing audio FIFO buffer for stream {}",
                stream_processing_context.input_stream_index
            );
        };

        let output_frame_size =
            preferred_audio_frame_size(&stream_processing_context.encode_context, fifo.size());

        debug!("OUTPUT FRAME SIZE: {}", output_frame_size);

        let mut output_samples = AVSamples::new(
            stream_processing_context
                .encode_context
                .ch_layout
                .nb_channels,
            frame.nb_samples,
            stream_processing_context.encode_context.sample_fmt,
            0,
        )
        .context("Create samples buffer failed.")?;

        if let Some(resampler) = &mut stream_processing_context.resample_context {
            unsafe {
                resampler
                    .convert(
                        output_samples.audio_data.as_mut_ptr(),
                        output_samples.nb_samples,
                        frame.extended_data as *const _,
                        frame.nb_samples,
                    )
                    .context("Could not convert input samples")?;
            }
        }

        add_samples_to_fifo(fifo, &output_samples, frame.nb_samples)?;

        debug!("FIFO SIZE: {}", fifo.size());
        debug!(
            "AUDIO STREAM INDEX: {}",
            stream_processing_context.output_stream_index
        );
        while fifo.size() >= output_frame_size {
            load_encode_and_write(
                fifo,
                output_format_context,
                &mut stream_processing_context.encode_context,
                stream_processing_context.output_stream_index.as_i32(),
                &mut stream_processing_context.pts,
                &mut stream_processing_context.last_written_dts,
            )?;
        }
    }

    Ok(())
}

/// Handles an audio packet the decoder rejected with `AVERROR_INVALIDDATA`.
///
/// Under the tolerate policy the packet is dropped and the gap is filled with
/// silence of the packet's duration, so the audio after the damage stays in
/// sync with the video (output audio timestamps come from a running sample
/// count, not from the input packets). When the packet carries no duration,
/// the size of the last decoded frame is used instead. Failures are raised as
/// `DecoderError` so the conversion is not retried with another encoder.
fn drop_invalid_audio_packet(
    stream_processing_context: &mut StreamProcessingContext,
    output_format_context: &mut AVFormatContextOutput,
    packet: &AVPacket,
    err: &RsmpegError,
    stage: &str,
) -> Result<()> {
    let limits = stream_processing_context.audio_decode_error_limits;
    let action = stream_processing_context
        .audio_decode_errors
        .record_invalid_packet(&limits);
    if let AudioDecodeErrorAction::Fail(failure) = action {
        error!(
            "Audio decoder {} failure on stream {} (decoder='{}', pts={}, dts={}, duration={}): {}",
            stage,
            stream_processing_context.input_stream_index,
            stream_processing_context.decoder_name,
            packet.pts,
            packet.dts,
            packet.duration,
            err
        );
        return Err(anyhow!(DecoderError::new(
            stream_processing_context.decoder_name.clone(),
            stream_processing_context.input_stream_index.as_i32(),
            format!("{} failed: {} ({})", stage, err, failure),
        )));
    }

    let gap_samples = dropped_packet_samples(
        packet.duration,
        stream_processing_context.decode_context.time_base,
        stream_processing_context.encode_context.sample_rate,
        stream_processing_context
            .audio_decode_errors
            .last_frame_samples,
    );
    debug!(
        "Dropped invalid audio packet on stream {} ({} failed: {}; pts={}, duration={}); padding {} samples of silence",
        stream_processing_context.input_stream_index,
        stage,
        err,
        packet.pts,
        packet.duration,
        gap_samples
    );
    queue_silence(
        stream_processing_context,
        output_format_context,
        gap_samples,
    )?;
    stream_processing_context
        .audio_decode_errors
        .record_padding(i64::from(gap_samples));
    Ok(())
}

/// Fills holes in the input audio timestamps with silence.
///
/// Damaged Matroska files can lose whole clusters in the demuxer; the decoder
/// then sees a timestamp jump but no error. Output timestamps come from a
/// running sample count, so the hole has to be filled for later audio to stay
/// aligned with the video. See `AUDIO_GAP_FILL_MIN_SECS` and
/// `AUDIO_GAP_FILL_MAX_SECS` for which jumps are filled.
fn fill_audio_timestamp_gap(
    stream_processing_context: &mut StreamProcessingContext,
    output_format_context: &mut AVFormatContextOutput,
    frame: &AVFrame,
) -> Result<()> {
    let sample_rate = stream_processing_context.encode_context.sample_rate;
    let pts = best_effort_frame_pts(frame);
    let frame_start = (pts != ffi::AV_NOPTS_VALUE && sample_rate > 0).then(|| {
        rescale_timestamp(
            pts,
            stream_processing_context.decode_context.time_base,
            ffi::AVRational {
                num: 1,
                den: sample_rate,
            },
        )
    });
    match stream_processing_context.audio_decode_errors.place_frame(
        frame_start,
        frame.nb_samples,
        sample_rate,
    ) {
        AudioTimelineAction::Continue => Ok(()),
        AudioTimelineAction::FillGap(samples) => {
            debug!(
                "Audio stream {} timestamps skip {} samples at pts {}; filling with silence",
                stream_processing_context.input_stream_index, samples, pts
            );
            queue_silence(
                stream_processing_context,
                output_format_context,
                i32::try_from(samples).unwrap_or(i32::MAX),
            )
        }
        AudioTimelineAction::Discontinuity(samples) => {
            warn!(
                "Audio stream {} timestamps jump by {} samples at pts {}; not filling the jump",
                stream_processing_context.input_stream_index, samples, pts
            );
            Ok(())
        }
    }
}

/// Queues `samples` of silence in the audio FIFO and encodes any full frames.
fn queue_silence(
    stream_processing_context: &mut StreamProcessingContext,
    output_format_context: &mut AVFormatContextOutput,
    samples: i32,
) -> Result<()> {
    if samples <= 0 {
        return Ok(());
    }
    let encode_context = &stream_processing_context.encode_context;
    let nb_channels = encode_context.ch_layout.nb_channels;
    let sample_fmt = encode_context.sample_fmt;
    let silence = AVSamples::new(nb_channels, samples, sample_fmt, 0)
        .context("Create silence buffer failed.")?;
    // AVSamples zero-fills, which is not silence for unsigned 8-bit formats.
    unsafe {
        ffi::av_samples_set_silence(
            silence.audio_data.as_ptr(),
            0,
            samples,
            nb_channels,
            sample_fmt,
        );
    }

    let Some(fifo) = stream_processing_context.frame_buffer.as_mut() else {
        bail!(
            "Missing audio FIFO buffer for stream {}",
            stream_processing_context.input_stream_index
        );
    };
    add_samples_to_fifo(fifo, &silence, samples)?;

    let output_frame_size =
        preferred_audio_frame_size(&stream_processing_context.encode_context, fifo.size());
    while fifo.size() >= output_frame_size {
        load_encode_and_write(
            fifo,
            output_format_context,
            &mut stream_processing_context.encode_context,
            stream_processing_context.output_stream_index.as_i32(),
            &mut stream_processing_context.pts,
            &mut stream_processing_context.last_written_dts,
        )?;
    }
    Ok(())
}

/// Number of output samples covered by a dropped packet.
///
/// `duration` is in the decoder time base; the result is in samples at the
/// encoder sample rate. Falls back to the last decoded frame size when the
/// packet has no usable duration.
fn dropped_packet_samples(
    duration: i64,
    decoder_time_base: ffi::AVRational,
    output_sample_rate: i32,
    last_frame_samples: i32,
) -> i32 {
    if duration > 0 && decoder_time_base.num > 0 && output_sample_rate > 0 {
        let samples = unsafe {
            ffi::av_rescale_q(
                duration,
                decoder_time_base,
                ffi::AVRational {
                    num: 1,
                    den: output_sample_rate,
                },
            )
        };
        if samples > 0 {
            return i32::try_from(samples).unwrap_or(i32::MAX);
        }
    }
    last_frame_samples.max(0)
}

pub(crate) fn process_subtitle_stream(
    stream_processing_context: &mut StreamProcessingContext,
    input_stream: &AVStreamRef,
    output_format_context: &mut AVFormatContextOutput,
    packet: &mut AVPacket,
) -> Result<()> {
    if stream_processing_context.skip_stream {
        trace!(
            "Subtitle stream {} already skipped; dropping packet.",
            stream_processing_context.input_stream_index
        );
        return Ok(());
    }

    packet.rescale_ts(
        input_stream.time_base,
        stream_processing_context.decode_context.time_base,
    );

    match stream_processing_context
        .decode_context
        .decode_subtitle(Some(packet))
    {
        Ok(sub) => {
            if let Some(mut subtitle) = sub {
                sanitize_text_subtitle_styles(&mut subtitle);
                debug!(
                    "Subtitle stream {} raw packet pts={} dts={} duration={}",
                    stream_processing_context.input_stream_index,
                    packet.pts,
                    packet.dts,
                    packet.duration
                );
                let Some(mut encoded_subtitle) = (match encode_subtitle_to_vec(
                    &mut stream_processing_context.encode_context,
                    &subtitle,
                    stream_processing_context.input_stream_index.as_i32(),
                ) {
                    Ok(encoded) => encoded,
                    Err(err) => {
                        return handle_subtitle_stream_failure(
                            stream_processing_context,
                            format!("failed to encode ({err})"),
                        );
                    }
                }) else {
                    return Ok(());
                };
                sanitize_mov_text_packet_text_and_strip_style_boxes(&mut encoded_subtitle);

                // Create a new packet for the encoded subtitle
                let mut encoded_packet = AVPacket::new();
                copy_payload_into_packet(&mut encoded_packet, &encoded_subtitle).with_context(
                    || {
                        format!(
                            "Could not allocate subtitle packet for stream {}",
                            stream_processing_context.input_stream_index
                        )
                    },
                )?;

                let pts = subtitle_pts(
                    subtitle.pts,
                    packet.pts,
                    stream_processing_context.last_written_dts,
                );
                let dts = subtitle_dts(packet.dts, pts);

                encoded_packet
                    .set_stream_index(stream_processing_context.output_stream_index.as_i32());
                encoded_packet.set_pts(pts);
                encoded_packet.set_dts(dts);
                encoded_packet.set_duration(packet.duration);
                encoded_packet.set_flags(packet.flags);

                let output_time_base = output_format_context.streams()
                    [stream_processing_context.output_stream_index.as_usize()]
                .time_base;
                encoded_packet.rescale_ts(
                    stream_processing_context.decode_context.time_base,
                    output_time_base,
                );

                if let Some((packet_dts, adjusted)) = enforce_monotonic_dts(
                    &mut encoded_packet,
                    stream_processing_context.last_written_dts,
                ) {
                    debug!(
                        "Subtitle stream {} adjusted DTS from {} to {}",
                        stream_processing_context.input_stream_index, packet_dts, adjusted
                    );
                }

                stream_processing_context.last_written_dts = Some(encoded_packet.dts);
                debug!(
                    "Subtitle stream {} final pts={} dts={} duration={} (tb={}/{})",
                    stream_processing_context.input_stream_index,
                    encoded_packet.pts,
                    encoded_packet.dts,
                    encoded_packet.duration,
                    output_time_base.num,
                    output_time_base.den
                );

                match output_format_context.interleaved_write_frame(&mut encoded_packet) {
                    Ok(()) => {}
                    Err(rsmpeg::error::RsmpegError::AVError(code)) if code == -EINVAL => {
                        return handle_subtitle_stream_failure(
                            stream_processing_context,
                            "produced invalid timestamps".to_string(),
                        );
                    }
                    Err(e) => {
                        return Err(e).context("Could not write subtitle packet");
                    }
                }
            }
        }
        Err(rsmpeg::error::RsmpegError::DecoderDrainError) => {
            return handle_subtitle_stream_failure(
                stream_processing_context,
                "decoder is drained".to_string(),
            );
        }
        Err(rsmpeg::error::RsmpegError::DecoderFlushedError) => {
            return handle_subtitle_stream_failure(
                stream_processing_context,
                "decoder is flushed".to_string(),
            );
        }
        Err(e) => {
            return handle_subtitle_stream_failure(
                stream_processing_context,
                format!("failed to decode ({e})"),
            );
        }
    }

    Ok(())
}

/// Applies the configured subtitle failure policy.
///
/// The default keeps selected subtitle stream failures isolated because many
/// media libraries prefer a playable A/V output over aborting for one malformed
/// subtitle stream. `Fail` exists for workflows that require strict subtitle
/// preservation.
fn handle_subtitle_stream_failure(
    stream_processing_context: &mut StreamProcessingContext,
    reason: String,
) -> Result<()> {
    match stream_processing_context.subtitle_failure_policy {
        SubtitleFailurePolicy::SkipStream => {
            warn!(
                "Subtitle stream {} {}; skipping the rest of this subtitle stream.",
                stream_processing_context.input_stream_index, reason
            );
            stream_processing_context.skip_stream = true;
            Ok(())
        }
        SubtitleFailurePolicy::Fail => {
            bail!(
                "Subtitle stream {} {}; failing due to --subtitle-failure-policy=fail",
                stream_processing_context.input_stream_index,
                reason
            )
        }
    }
}

/// Encodes a decoded subtitle into a right-sized byte buffer.
///
/// rsmpeg's convenience wrapper discards FFmpeg's returned byte count, which
/// makes callers guess the encoded packet length. This helper calls FFmpeg
/// directly so subtitle packets can preserve legitimate trailing zero bytes and
/// oversized text events can retry with a larger buffer before the stream is
/// skipped by policy.
fn sanitize_text_subtitle_styles(subtitle: &mut rsmpeg::avcodec::AVSubtitle) -> bool {
    if subtitle.num_rects == 0 || subtitle.rects.is_null() {
        return false;
    }

    let mut changed = false;
    for i in 0..subtitle.num_rects {
        let rect_ptr = unsafe { *subtitle.rects.add(i as usize) };
        if rect_ptr.is_null() {
            continue;
        }
        let rect = unsafe { &mut *rect_ptr };
        if rect.type_ == ffi::SUBTITLE_TEXT && !rect.text.is_null() {
            changed |= sanitize_c_string_in_place(rect.text);
        }
        if rect.type_ == ffi::SUBTITLE_ASS && !rect.ass.is_null() {
            changed |= sanitize_c_string_in_place(rect.ass);
        }
    }
    changed
}

fn sanitize_c_string_in_place(ptr: *mut std::os::raw::c_char) -> bool {
    let original = unsafe { CStr::from_ptr(ptr) };
    let original_bytes = original.to_bytes();
    let original_text = String::from_utf8_lossy(original_bytes);
    let sanitized = sanitize_subtitle_style_text(&original_text);
    if sanitized.as_bytes() == original_bytes || sanitized.len() > original_bytes.len() {
        return false;
    }

    unsafe {
        std::ptr::copy_nonoverlapping(sanitized.as_ptr(), ptr.cast::<u8>(), sanitized.len());
        *ptr.add(sanitized.len()) = 0;
    }
    true
}

fn sanitize_subtitle_style_text(input: &str) -> String {
    strip_empty_ass_override_blocks(&strip_ass_font_overrides(&strip_html_font_tags(input)))
}

fn strip_html_font_tags(input: &str) -> String {
    let mut out = String::with_capacity(input.len());
    let mut rest = input;
    while let Some(start) = rest.find('<') {
        out.push_str(&rest[..start]);
        let after_start = &rest[start..];
        let Some(end) = after_start.find('>') else {
            out.push_str(after_start);
            return out;
        };
        let tag = &after_start[1..end].trim_start();
        let tag_lower = tag.to_ascii_lowercase();
        let is_font_tag = tag_lower == "font"
            || tag_lower == "/font"
            || tag_lower.starts_with("font ")
            || tag_lower.starts_with("font\t")
            || tag_lower.starts_with("/font ")
            || tag_lower.starts_with("/font\t");
        if !is_font_tag {
            out.push_str(&after_start[..=end]);
        }
        rest = &after_start[end + 1..];
    }
    out.push_str(rest);
    out
}

fn strip_empty_ass_override_blocks(input: &str) -> String {
    input.replace("{}", "")
}

fn strip_ass_font_overrides(input: &str) -> String {
    let mut out = String::with_capacity(input.len());
    let mut chars = input.chars().peekable();
    while let Some(ch) = chars.next() {
        if ch == '\\' {
            let mut lookahead = chars.clone();
            let tag = match (lookahead.next(), lookahead.next(), lookahead.next()) {
                (Some('f') | Some('F'), Some('s') | Some('S'), Some('c') | Some('C')) => {
                    match lookahead.next() {
                        Some('x') | Some('X') => Some(("fsc", 4)),
                        Some('y') | Some('Y') => Some(("fsc", 4)),
                        _ => None,
                    }
                }
                (
                    Some('f') | Some('F'),
                    Some('s') | Some('S'),
                    Some('0'..='9' | '.' | '+' | '-'),
                ) => Some(("fs", 2)),
                (Some('f') | Some('F'), Some('n') | Some('N'), _) => Some(("fn", 2)),
                _ => None,
            };
            if let Some((tag, tag_len)) = tag {
                for _ in 0..tag_len {
                    chars.next();
                }
                if tag == "fs" || tag == "fsc" {
                    while matches!(chars.peek(), Some('0'..='9' | '.' | '+' | '-')) {
                        chars.next();
                    }
                    continue;
                }
                while let Some(next) = chars.peek().copied() {
                    if next == '\\' || next == '}' || next == '{' {
                        break;
                    }
                    chars.next();
                }
                continue;
            }
        }
        out.push(ch);
    }
    out
}

fn sanitize_mov_text_packet_text_and_strip_style_boxes(packet: &mut Vec<u8>) -> bool {
    if packet.len() < 2 {
        return false;
    }
    let text_len = u16::from_be_bytes([packet[0], packet[1]]) as usize;
    let text_end = 2usize.saturating_add(text_len);
    if text_end > packet.len() {
        return false;
    }

    let original_text = String::from_utf8_lossy(&packet[2..text_end]);
    let sanitized_text = sanitize_subtitle_style_text(&original_text);
    if sanitized_text.len() > u16::MAX as usize {
        return false;
    }

    let had_style_boxes = text_end < packet.len();
    let text_changed = sanitized_text.as_bytes() != &packet[2..text_end];
    if !had_style_boxes && !text_changed {
        return false;
    }

    packet.clear();
    packet.extend_from_slice(&(sanitized_text.len() as u16).to_be_bytes());
    packet.extend_from_slice(sanitized_text.as_bytes());
    true
}

fn encode_subtitle_to_vec(
    encode_context: &mut AVCodecContext,
    subtitle: &rsmpeg::avcodec::AVSubtitle,
    input_stream_index: i32,
) -> Result<Option<Vec<u8>>> {
    const INITIAL_SUBTITLE_PACKET_SIZE: usize = 32 * 1024;
    const MAX_SUBTITLE_PACKET_SIZE: usize = 1024 * 1024;

    let mut capacity = INITIAL_SUBTITLE_PACKET_SIZE;
    loop {
        let mut buffer = vec![0u8; capacity];
        let encoded_size = unsafe {
            ffi::avcodec_encode_subtitle(
                encode_context.as_mut_ptr(),
                buffer.as_mut_ptr(),
                buffer.len() as i32,
                subtitle.as_ptr(),
            )
        };

        if encoded_size < 0 {
            bail!(
                "FFmpeg subtitle encoder returned {}",
                av_error_to_string(encoded_size)
            );
        }

        if encoded_size == 0 {
            return Ok(None);
        }

        let encoded_size = encoded_size as usize;
        if encoded_size < buffer.len() || capacity >= MAX_SUBTITLE_PACKET_SIZE {
            buffer.truncate(encoded_size.min(buffer.len()));
            return Ok(Some(buffer));
        }

        capacity = (capacity * 2).min(MAX_SUBTITLE_PACKET_SIZE);
        debug!(
            "Subtitle stream {} filled a {} byte encode buffer; retrying with {} bytes",
            input_stream_index,
            buffer.len(),
            capacity
        );
    }
}

pub(crate) fn is_image_based_subtitle(codec_id: ffi::AVCodecID) -> bool {
    matches!(
        codec_id,
        ffi::AV_CODEC_ID_HDMV_PGS_SUBTITLE
            | ffi::AV_CODEC_ID_DVD_SUBTITLE
            | ffi::AV_CODEC_ID_DVB_SUBTITLE
            | ffi::AV_CODEC_ID_XSUB
    )
}

pub(crate) fn load_encode_and_write(
    fifo: &mut AVAudioFifo,
    output_format_context: &mut AVFormatContextOutput,
    encode_context: &mut AVCodecContext,
    stream_index: i32,
    pts: &mut AtomicI64,
    last_written_dts: &mut Option<i64>,
) -> Result<()> {
    let frame_size = preferred_audio_frame_size(encode_context, fifo.size()).min(fifo.size());
    if frame_size <= 0 {
        return Ok(());
    }

    let mut frame = init_output_audio_frame(
        frame_size,
        encode_context.ch_layout().clone().into_inner(),
        encode_context.sample_fmt,
        encode_context.sample_rate,
    )
    .context("Failed to initialize audio frame.")?;

    if unsafe {
        let read_frame_size = fifo.read(frame.data_mut().as_mut_ptr(), frame_size)?;
        debug!("Read audio frame size (bytes): {}", read_frame_size);
        read_frame_size
    } < frame_size
    {
        bail!("Could not read data from FIFO");
    }

    frame.set_pts(pts.fetch_add(frame.nb_samples as i64, Ordering::Relaxed));

    encode_and_write_frame(
        encode_context,
        output_format_context,
        stream_index as usize,
        Some(frame),
        last_written_dts,
    )
    .context("Error encoding audio frame!")?;

    Ok(())
}
#[cfg(test)]
mod resize_quality_tests {
    use super::*;

    #[test]
    fn subtitle_style_sanitizer_removes_html_font_tags() {
        let input =
            "<font face=\"Octarine\" size=\"66\"><b><font size=\"76\">What?!</font></b></font>";
        assert_eq!(sanitize_subtitle_style_text(input), "<b>What?!</b>");
    }

    #[test]
    fn subtitle_style_sanitizer_removes_ass_font_overrides() {
        let input = "Dialogue: 0,0:00:01.00,0:00:02.00,Default,,0,0,0,,{\\an8\\fs76\\fnOctarine\\fscx150\\fscy120}Hello";
        assert_eq!(
            sanitize_subtitle_style_text(input),
            "Dialogue: 0,0:00:01.00,0:00:02.00,Default,,0,0,0,,{\\an8}Hello"
        );
    }

    #[test]
    fn subtitle_style_sanitizer_preserves_non_font_tags() {
        let input = "{\\fsp2\\bord3}<i>Hello</i>";
        assert_eq!(sanitize_subtitle_style_text(input), input);
    }

    #[test]
    fn subtitle_style_sanitizer_removes_empty_ass_blocks() {
        assert_eq!(sanitize_subtitle_style_text("{}{}What?!"), "What?!");
    }

    #[test]
    fn mov_text_packet_sanitizer_strips_text_style_and_trailing_boxes() {
        let text = b"<font size=\"66\">Hello</font>";
        let mut packet = Vec::new();
        packet.extend_from_slice(&(text.len() as u16).to_be_bytes());
        packet.extend_from_slice(text);
        packet.extend_from_slice(b"styl");

        assert!(sanitize_mov_text_packet_text_and_strip_style_boxes(
            &mut packet
        ));
        assert_eq!(packet, vec![0, 5, b'H', b'e', b'l', b'l', b'o']);
    }

    #[test]
    fn same_size_transform_keeps_legacy_fast_scaler_path() {
        assert_eq!(
            sws_flags_for_frame_transform(ResizeQuality::Lanczos, 640, 360, 640, 360),
            ffi::SWS_FAST_BILINEAR | ffi::SWS_ACCURATE_RND
        );
    }

    #[test]
    fn resize_transform_uses_selected_kernel() {
        assert_eq!(
            sws_flags_for_frame_transform(ResizeQuality::Lanczos, 1280, 720, 640, 360),
            ffi::SWS_LANCZOS | ffi::SWS_ACCURATE_RND
        );
        assert_eq!(
            sws_flags_for_frame_transform(ResizeQuality::Spline, 1280, 720, 640, 360),
            ffi::SWS_SPLINE | ffi::SWS_ACCURATE_RND
        );
    }

    #[test]
    fn strict_frame_duration_requires_exact_rescaling() {
        let ms = ffi::AVRational { num: 1, den: 1000 };
        let tenth = ffi::AVRational { num: 1, den: 10 };
        assert_eq!(exact_video_frame_duration(100, ms, tenth).unwrap(), 1);
        assert!(exact_video_frame_duration(99, ms, tenth).is_err());
        assert!(exact_video_frame_duration(0, ms, tenth).is_err());
        assert!(
            exact_video_frame_duration(100, ffi::AVRational { num: 0, den: 1 }, tenth).is_err()
        );
        assert!(exact_video_frame_duration(
            i64::MAX,
            ffi::AVRational {
                num: i32::MAX,
                den: 1
            },
            ffi::AVRational {
                num: 1,
                den: i32::MAX
            }
        )
        .is_err());
    }

    #[test]
    fn dropped_packet_samples_rescales_duration_to_output_rate() {
        // 4096-sample FLAC frame at 48 kHz in a 1/1000 decoder time base.
        let ms = ffi::AVRational { num: 1, den: 1000 };
        assert_eq!(dropped_packet_samples(85, ms, 48_000, 1024), 4080);
        // Same time base as the output rate: duration is already in samples.
        let samples = ffi::AVRational {
            num: 1,
            den: 48_000,
        };
        assert_eq!(dropped_packet_samples(4096, samples, 48_000, 0), 4096);
    }

    #[test]
    fn dropped_packet_samples_falls_back_to_last_frame_size() {
        let samples = ffi::AVRational {
            num: 1,
            den: 48_000,
        };
        assert_eq!(dropped_packet_samples(0, samples, 48_000, 1024), 1024);
        assert_eq!(dropped_packet_samples(-1, samples, 48_000, 1024), 1024);
        let unset = ffi::AVRational { num: 0, den: 1 };
        assert_eq!(dropped_packet_samples(1024, unset, 48_000, 960), 960);
        assert_eq!(dropped_packet_samples(0, samples, 48_000, 0), 0);
    }
}
