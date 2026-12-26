#![cfg(feature = "ffmpeg-cli-tests")]

//! A source that opens on a solid green picture converts cleanly: the output's
//! green frames match the source's, so the visual check must not call them
//! green-screen corruption.

#[path = "common/mod.rs"]
mod common;

use std::process::Command;
use tempfile::TempDir;

#[test]
fn green_title_card_in_a_10_bit_hevc_source_is_not_corruption() {
    let dir = TempDir::new().expect("create temp dir");
    let input = dir.path().join("green.mkv");
    let output = dir.path().join("green.mp4");

    let status = Command::new("ffmpeg")
        .args(["-hide_banner", "-loglevel", "error", "-y"])
        .args(["-f", "lavfi", "-i", "color=c=0x00ff00:s=320x240:r=24:d=3"])
        .args([
            "-f",
            "lavfi",
            "-i",
            "sine=frequency=1000:sample_rate=48000:duration=3",
        ])
        .args([
            "-c:v",
            "libx265",
            "-pix_fmt",
            "yuv420p10le",
            "-x265-params",
            "log-level=error",
        ])
        .args(["-c:a", "aac", "-shortest"])
        .arg(&input)
        .status()
        .expect("run ffmpeg test generator");
    assert!(status.success(), "ffmpeg test generation failed");

    let mut cmd = Command::new(assert_cmd::cargo::cargo_bin!("direct_play_nice"));
    cmd.args([
        "--device",
        "chromecast",
        "--hw-accel",
        "none",
        "--validate-output",
        "--visual-validate-output",
    ])
    .arg(&input)
    .arg(&output);
    common::assert_cli_success(cmd);

    assert!(output.exists(), "converted output missing");
}
