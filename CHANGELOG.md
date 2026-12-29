# Changelog

All notable changes to this project will be documented in this file.

## [Unreleased]

## [1.1.0-beta.14] - 2026-12-29

### CUDA Decoding and Output Validation

- Backport the upstream FFmpeg CUVID fix so HEVC and AV1 decoding with CUDA no
  longer attaches a later picture to an earlier timestamp. (#245)
- Build FFmpeg with `scale_cuda` on Linux, so GPU downscales resize on the GPU
  instead of the CPU. (#240)
- Accept conversions of sources that open on green footage: output frames that
  look green fail validation only when the source frame isn't green. (#248)
- Leave primaries and transfer untagged on 8-bit output from BT.2020 sources,
  which validation previously rejected as 8-bit video signalling HDR. (#251)

### Subtitles

- Read English and Latin-script PGS subtitles line by line, keeping on-screen
  signs out of dialogue cues. (#254)
- With `--subtitle-failure-policy fail`, abort instead of dropping a selected
  subtitle that can't be decoded or converted. (#241)

### Language Audit Replacements

- Rotate searches through the whole library, never-searched items first. (#234)
- Treat a bare `DUAL` release tag as dual-audio evidence. (#236)
- When several audio languages are required, count only dual- or multi-audio
  evidence; an English-dub release no longer satisfies them. (#256)
- After a replacement is verified, remove downloads Arr queued for the same item
  in its automatic re-search, so they can't replace the verified file. (#258)

### Servarr Replacements

- Add opt-in safe replacements on Linux: a verified rollback copy and metadata
  manifest outside the library, with track, chapter and decoded-audio checks
  before the original is replaced. (#242)

### Benchmarks

- Fail the post-merge benchmarks, and so the release gate, when OCR, NVENC
  transcoding or CUDA resizing falls back to the CPU. (#260)
- Build the benchmark binary against FFmpeg bindings generated for Linux
  instead of the bundled macOS bindings. (#263)

## [1.1.0-beta.13] - 2026-11-25

### Video Conversion

- Avoid incorrect frames from later scenes when decoding H.264 with CUDA, and
  retain delayed video frames at the end of a conversion. (#237, #238)
- Retry automatic CUDA resizing with software resizing when the decoder returns
  software frames, while retaining the selected encoder. (#238)

### Language Audit Cooldowns

- Allow the no-candidate cooldown to double after repeated misses, up to a
  configured maximum. (#232)

## [1.1.0-beta.12] - 2026-11-13

### Bitmap Subtitle OCR

- Recognize eligible English bitmap subtitle lines directly, preserving word
  boundaries and punctuation, with a fallback to the existing detector. (#219)
- Close remux inputs before replacing the same file, including on Windows. (#219)
- Extend direct line recognition to French, Spanish and other Latin-script
  languages with the PP-OCRv5 Latin recognizer, fixing joined words and lost
  accents and inverted marks. The model is downloaded and converted for ONNX
  Runtime 1.16 automatically. (#228)

### Servarr Language Audits

- Blocklist replacements that import without the required language and search
  again; skip matching releases across indexers and continue to the next
  candidate if a grab is refused. (#221)
- Skip replacement candidates matching the release already on disk. (#223)
- Decide whether to force-import a pending download from its actual audio and
  subtitle tracks, falling back to the previous title-based decision if the
  file cannot be read. (#225)

### CI

- Lock GitHub Actions to verified commits. (#226)
- Update the locked GitHub Actions, and skip the self-hosted benchmark smoke
  test on Dependabot pull requests. (#229)
- Build the Linux x86_64 and ARM64 release binaries again; beta.9 through
  beta.11 published none. (#231)

## [1.1.0-beta.11] - 2026-11-03

### Re-encode Fidelity

- Re-encoded video keeps its display shape: the sample aspect ratio now comes
  from the container first, so Matroska and MP4 files that store it only at
  container level (for example 720x480 DVD remuxes at 8:9) no longer play at
  3:2. (#215)
- Colour is converted and tagged explicitly. Full-range `yuv420p` input is
  converted to limited range instead of passing through, the source matrix is
  honoured (untagged video is treated as BT.601 below 720 lines and BT.709
  from 720 up), and output is tagged with its matrix, range, primaries and
  transfer. HDR sources, which are not tone mapped, are left untagged rather
  than signalling HDR. (#215)
- Output validation now rejects any conversion that writes 8-bit video with
  HDR signalling or whose display aspect ratio drifts more than 1% from the
  source, on every conversion path. (#215)
- Corrupt audio packets that the decoder rejects are dropped and replaced
  with silence instead of aborting the conversion, and audio timestamp holes
  from damaged Matroska clusters are filled so audio stays in sync. Set
  `--audio-decode-error-policy fail` for the previous fail-fast behaviour;
  `--audio-decode-error-max-packets` and `--audio-decode-error-max-ratio`
  bound how much damage is tolerated. (#210)

### Sonarr Import Safety

- Sonarr language upgrades are imported with `ManualImport` before the
  current file is replaced, and only when the release resolves to the same
  series. A failed or timed-out import leaves the current file in place. (#209)
- Language audits tolerate queue items and episode files that disappear while
  they run. (#207)

### Plex

- After a refresh, the dead media version left behind by a replaced file is
  removed even when Plex does not empty trash automatically
  (`[plex] remove_replaced_versions`, default on). Whole items and section
  trash are never deleted. (#212)

### Direct-Play Contract Testing

- Added `cli_direct_play_contract`, which converts a matrix of sources for
  several devices on software and hardware paths and checks every output's
  presentation and that DPN's own assessment finds nothing left to convert.
  (#215)

## [1.1.0-beta.10] - 2026-10-22

### Subtitle OCR

- Bitmap subtitle streams (PGS, DVD, DVB, XSUB) are no longer OCR'd when the
  input already has a text subtitle stream with the same language and forced
  flag. On by default; turn it off with `--no-skip-redundant-ocr` or
  `skip_redundant_ocr = false`.
- Added an opt-in OCR language list (`--ocr-languages`, config
  `ocr_languages`). Bitmap streams in other languages are dropped from MP4
  output; untagged streams are always OCR'd, and `chi` matches every Chinese
  tag.
- A GPU run-time error while OCRing one stream (out of memory, CUDA, cuDNN,
  cuBLAS) now switches OCR to the CPU and retries that stream once instead of
  failing the conversion. A stream that still fails follows
  `--subtitle-failure-policy` (`skip-stream` by default). `DPN_OCR_REQUIRE_GPU=1`
  still disables the CPU retry.

### Build

- Fetch x264 from its GitHub mirror through a vcpkg overlay port
  (`vcpkg-overlays/ports`). Local builds set
  `VCPKG_OVERLAY_PORTS="$PWD/vcpkg-overlays/ports"` before `cargo vcpkg build`.

### Dependencies

- Updated the bundled FFmpeg from 8.1 to 8.1.2 (vcpkg
  `39ec37c17d122da0c98c3279e6a6b0f4efb75c4a`), picking up the 8.1.1 and 8.1.2
  bounds and overflow fixes in the Matroska, AVI, MPEG-TS, H.264, HEVC, and
  swscale paths. Intel Quick Sync on Windows now links through libvpl instead
  of the legacy Media SDK.

### Testing

- Added binding-independent FFmpeg layout and quality baselines
  (`tests/ffmpeg_baseline.rs`, snapshots under `tests/baselines/`). Each
  scenario is inspected with the `ffprobe` and `ffmpeg` CLIs only, so the same
  oracle gates output across bindings and FFmpeg version changes.

## [1.1.0-beta.9] - 2026-10-09

### Direct Play Reliability

- Interleaved audio, video, and subtitle packet writes consistently so early
  subtitle samples are no longer deferred until the end of MP4 output.
- Enabled fast-start finalization for seekable MP4 conversion, subtitle remux,
  and language-retagging outputs.
- Added physical-layout regressions for one, seventeen, and thirty-four sparse
  text-subtitle tracks while preserving track metadata and cue timing.

### Safety

- Added a global `--dry-run` flag and `dry_run` config key that report the
  planned conversion or Servarr replacement (paths, action, reasons) and exit
  before any file is written, renamed, or deleted. It also implies
  `servarr_language_dry_run` and makes the language cache read-only.
- Documented the file replacement policy (temporary files, atomic promotion,
  and what a failed or killed run leaves behind) in the README and the
  Sonarr/Radarr manual.
- Direct CLI conversion now stages its output through the same
  `.direct-play-nice.tmp` file Servarr replacement uses and promotes it by
  rename, so a failed run no longer leaves a partial file at the output path.

## [1.1.0-beta.8] - 2026-09-12

### Servarr

- Added Radarr replacement-safety regression tests covering remux output
  replacement during imports.
- Added a containerized Servarr end-to-end test harness and documented
  Servarr upgrade hooks.

## [1.1.0-beta.7] - 2026-07-18

### OCR Reliability

- Made PP-OCR/Tesseract fallback conservative for PP-OCR-routed languages so
  high-confidence PP-OCR output is no longer replaced by worse Tesseract text.
- Added outlined VobSub OCR fixtures covering glued and fragmented bitmap
  subtitle artifacts.
- Fixed non-monotonic encoded packet DTS handling before MP4 muxing for audio
  and video packets.

### Servarr Imports

- Fixed Radarr pending-language manual imports by hydrating movie IDs, using the
  command API path, and keeping fallback import paths parse-friendly.

## [1.1.0-beta.6] - 2026-07-09

### Servarr Language Upgrades

- Added Radarr inventory and `latest-missing` language audit scopes so movie
  libraries can use the same delayed dub/sub replacement flow as Sonarr.
- Added a dedicated no-candidate cooldown override for `latest-missing` audits,
  allowing new weekly dub/sub drops to be retried sooner than older backlog.
- Added Sonarr queue remediation for language upgrades: invalid or mismatched
  completed queue items are removed and blocklisted, completed `importPending`
  and `importBlocked` replacements can be force-imported after language
  verification, and stale zero-size torrent entries can be cleaned with a per-run
  cap.
- Sorted bad Sonarr queue cleanup candidates so parse/mismatch warnings are
  handled before stale zero-size torrents, and stale torrent cleanup proceeds
  oldest-first.
- Added Sonarr queue-health logging around cleanup and force-import stages to
  make import-pending, import-blocked, stale torrent, queued torrent, and active
  download counts visible in audit logs.

### Subtitle Handling

- Sanitized text-subtitle font styling during MP4 `mov_text` output so embedded
  font sizes and faces no longer override Plex/client subtitle-size settings.

### Reliability and Documentation

- Made Servarr language cache and no-candidate cache writes atomic and locked to
  prevent corruption when Sonarr/Radarr audits overlap.
- Documented the updated language-upgrade process with a Mermaid flowchart and
  added operator guidance for interpreting queue-health metrics.

## [1.1.0-beta.5] - 2026-07-02

### Language Audit Prioritization

- Added Sonarr `latest-missing` language audit scope to prioritize newest aired
  non-compliant episode files before older inventory backlog.
- Documented the newest-missing audit runbook and command reference.

## [1.1.0-beta.4] - 2026-06-27

### Servarr Language Audit

- Added a no-candidate cooldown for Servarr language audits so capped inventory
  runs skip recent dead-end searches and continue deeper into the library.
- Added audit summary reporting for items skipped by the no-candidate cooldown.
- Fixed Sonarr pending language-upgrade force imports to inspect the current
  media file's actual stream languages instead of trusting Sonarr's stored
  language label.
- Documented a latest-aired episode priority lane using targeted Sonarr episode
  IDs before broad inventory backlog cleanup.

### Documentation

- Documented the no-candidate cache path and override environment variable.
- Documented the quality-downgrade force-import safety check for pending
  language upgrades.

## [1.1.0-beta.3] - 2026-06-08

### 🛠️ CUDA Resize Fixes

- Fixed CUDA resize reliability on the Plex benchmark runner by requiring the
  linked FFmpeg build to expose `scale_cuda` before selecting the CUDA resize
  path.
- Reported CUDA resize prerequisites individually so missing decode, encoder,
  device, quality, or linked-filter support is visible in logs and probe output.
- Improved resize benchmark failure reporting with explicit status, failure
  reason, and log path fields, including `linked_ffmpeg_scale_cuda_unavailable`
  for FFmpeg builds without `scale_cuda`.

### 🧪 CUDA Resize Validation

- Added manual benchmark workflow validation that fails clearly when vcpkg
  FFmpeg is missing CUDA resize support.
- Validated required CUDA resize on `plexserver` with `scale_cuda` selected and
  the CUDA benchmark row completing with `status=ok`.

## [1.1.0-beta.2] - 2026-05-27

### 🛠️ Fixed

- Added OCR quality fallback handling for severely glued bitmap-subtitle text so
  PP-OCR failures can recover at cue level instead of emitting unreadable text.
- Added generic OCR word-fragment normalization for common recognition artifacts
  without media-specific replacement tables.
- Added Sonarr parity for completed pending language-upgrade force imports so
  quality-downgrade dub replacements can be manually imported after DPN verifies
  the pending file satisfies the configured language policy.
- Skipped Sonarr multi-episode and season-pack release results for automatic
  language redownloads unless the release maps to the single requested episode.

### 🧪 Validation and Tooling

- Added OCR text-quality metrics and a post-merge spacing regression benchmark
  gate to catch low-space-rate and long-token regressions.
- Added strict SRT reference comparison tooling for CER/WER validation of OCR
  recognizer candidates.
- Added gated OCR training data export and recognizer training utilities for
  continued GPU OCR improvements.

### 📚 Documentation

- Documented the bitmap-subtitle OCR flow with a Mermaid diagram covering
  PP-OCR, generic normalization, word/phrase recovery, and safety fallback.

## [1.1.0-beta.1] - 2026-05-21

### ⚙️ Benchmark Reliability

- Restored Maxwell-compatible OCR GPU benchmark execution on the Plex benchmark
  runner by using the conservative ORT 1.16 / cuDNN8 runtime profile.
- Kept CUDA safety brakes enabled with heuristic convolution search so required
  GPU OCR validation completes without falling back to CPU.
- Added manual dispatch support for the post-merge benchmark workflow so release
  candidates can be validated on `plex-bench` before merging.

### 🧪 Validation

- Validated the fixed post-merge benchmark path on `plex-bench` with GPU OCR
  required, both CUDA devices active, CPU fallback skipped, and all bitmap
  subtitle OCR streams emitted.

## [1.0.0-beta.1] - 2026-05-21

### 📌 1.0 Beta 1 Highlights

- Added opt-in Sonarr/Radarr language compliance checks that inspect imported
  media for required audio languages before conversion or replacement.
- Added safe, dry-run-first replacement workflows that grab verified language
  candidates, blocklist superseded history items, and avoid blind redownloads.
- Added periodic history and Sonarr inventory audits for delayed dubs and
  current-library backlog cleanup, including focused episode-ID batches.
- Added Radarr completed-pending force-import handling for language-better
  replacements that Radarr would otherwise leave blocked by quality hierarchy.
- Added opt-in stream-copy retagging for trusted untagged audio/subtitle streams
  so English-native libraries with `und` metadata can be fixed without
  redownloading.

### 🧪 Language Validation

- Added mocked Sonarr/Radarr API coverage for release selection, inventory
  audits, targeted audits, dry-runs, no-candidate behavior, and Radarr
  force-import side effects.
- Added FFmpeg-backed retagging tests for unknown audio language metadata and
  safeguards that explicit non-English language tags are not overwritten.

## [0.2.0-beta.1] - 2026-05-21

### 📌 Beta 4 Highlights

- Added high-quality deterministic FFmpeg resizing for direct-play constraints,
  with Lanczos as the default resize kernel and lower-cost kernels still
  available for speed-focused workflows.
- Added CUDA `scale_cuda` resizing for compatible Linux CUDA/NVENC paths, plus
  `--resize-backend auto|software|cuda` to control backend selection.
- Preserved direct-play safety by keeping output dimensions bounded by source,
  device, and quality caps while normalizing encoder-safe dimensions.

### 🧪 Benchmarks and Validation

- Added full-reference resize benchmarking with elapsed time, FPS, realtime
  factor, output size, VMAF when available, and PSNR/SSIM fallback metrics.
- Integrated software and CUDA resize candidates into the post-merge benchmark
  workflow for Plex benchmark validation.
- Validated full-video 4K → 480p downscales: default Lanczos delivered about a
  40% overall measured quality improvement versus the old fast-bilinear path,
  with the expected software CPU runtime tradeoff.

### 🧱 Reliability and Test Coverage

- Added FFmpeg CLI integration coverage for downscale and no-upscale behavior.
- Hardened resize, subtitle, and delete-source tests against CI/runtime
  variability across Linux, macOS, Windows, and nightly Rust.
- Documented resize quality/backend controls and external vcpkg build notes.

## [0.1.0-beta.3] - 2026-05-04

### ⚙️ Release Validation

- Added a release-readiness check that requires concrete `CHANGELOG.md` notes
  for the exact `Cargo.toml` version before release-impacting PRs can merge.
- Reused the GitHub release-note extraction rules in PR validation so missing,
  placeholder-only, or malformed changelog sections fail before tags are cut.
- Documented that release PRs must include matching changelog notes alongside
  version bumps.

## [0.1.0-beta.2] - 2026-04-29

### 📌 Beta 2 Highlights

- Published cargo-dist release binaries for Apple Silicon macOS, Intel macOS,
  Linux, and Windows.
- Added workflow-dispatch release reruns by tag so binary publishing can be
  recovered without creating a new source release.
- Added PR CI coverage for macOS Intel, macOS Apple Silicon, and Windows MSVC.

### ⚙️ Release Pipeline

- Pinned cargo-dist target runner labels to the current GitHub-hosted runner
  fleet, including `macos-15`, `macos-15-intel`, `windows-2022`, and
  `ubuntu-22.04`.
- Split release vcpkg caches by target and reset partial restored caches before
  building to avoid stale or malformed vcpkg workspaces.
- Skipped release-workflow benchmarks only for manual binary reruns while
  keeping the post-merge benchmark workflow as the release gate.
- Made the release benchmark path explicitly build and validate the expected
  release binary before running benchmark jobs.

### 🧱 Platform Linkage

- Added macOS framework link flags required by FFmpeg and VideoToolbox release
  builds.
- Aligned Windows CI and release builds on the `x64-windows-static` vcpkg
  triplet and static MSVC CRT.
- Passed Windows system library link flags through release workflow `RUSTFLAGS`
  so static FFmpeg Schannel and Media Foundation objects link under cargo-dist.

## [0.1.0-beta.1] - 2026-04-26

### 📌 Beta 1 Highlights

- Landed a large OCR/transcoding refactor focused on clearer module boundaries,
  better reuse, and lower maintenance overhead across the core pipeline.
- Removed vendored third-party OCR source trees from the repository and moved to
  upstream crate and runtime consumption, reducing repo size and vendoring risk.
- Added stronger benchmark and fixture-evaluation coverage for OCR quality,
  fallback behavior, and GPU execution health.
- Hardened benchmark runner orchestration so post-merge release validation is
  more deterministic on the self-hosted Plex benchmark runner.

### 🧠 OCR & Language Pipeline

- Added fixture-driven OCR evaluation (`--probe-ocr-fixtures`) with truth-backed
  CER/WER/similarity reporting for `hybrid`, `strict-gain`, and `pure-onnx`
  modes.
- Expanded OCR benchmark diagnostics with explicit fallback counts/rates and
  averaged confidence/score signals to make quality regressions visible.
- Improved fallback policy transparency by logging effective non-English
  Tesseract fallback settings and warning when forced fallback policy is enabled.

### 🧱 Architecture & Code Quality

- Split and clarified core OCR/transcoder responsibilities across dedicated
  modules (engine setup/core/pipeline/muxing/render and related entrypoints).
- Reworked broad import patterns and low-signal inline documentation toward
  clearer contracts and easier refactors.
- Performed style and cleanup passes to reduce duplication, improve naming and
  readability, and tighten idiomatic Rust usage under strict `clippy`.

### ⚙️ CI, Benchmarks, and Release Flow

- Added benchmark-runner smoke validation workflow to verify dependency/toolchain
  readiness and benchmark source availability before release-critical merges.
- Kept strict verification gates (`fmt`, strict `clippy`, docs with warnings as
  errors, targeted CLI/OCR tests, concurrency scripts) aligned with refactors.
- Confirmed post-merge benchmark execution on the self-hosted runner with
  hardware-accelerated transcode and multi-GPU OCR telemetry artifacts.

## [0.1.0-alpha.5] - 2026-04-21

### 📌 Release Highlights

- Merged major refactor and CI hardening work from recent mainline changes.
- Added strict rustdoc coverage checks for public library APIs.
- Added and validated an mdBook manual with dedicated chapters for:
  installation, command reference, quality controls, OCR/GPU setup, Plex
  refresh, Sonarr/Radarr integration, troubleshooting, and build/test flows.
- Added GitHub Pages deployment workflow for publishing the mdBook on pushes to
  `main`, and retained PR-time docs validation (`markdownlint`, link checks,
  mdBook build).
- Improved release-note generation to capture all commit styles (including
  unconventional subjects) since the previous tag.
- Refreshed README to be a concise landing page with Direct Play definition
  links and handoff to the full manual.

## [0.1.0-alpha.4] - 2026-04-07

### 📌 Release Delta Summary

- Fixed 30x duration inflation from incorrect FPS detection.
- Pinned vcpkg SHA to restore reproducible dependency builds.
- Fixed all-devices mode skipping conversion without configuration file.
- Added OCR subtitle conversion modes for flexible subtitle workflows.
- Improved OCR accuracy and unblocked broken main deployment pipeline.
- Added Roku, Apple TV, and Fire TV device support.
- Prevented corrupted output by failing fast on decoder errors.
- Added CI regression test coverage for FFmpeg corruption scenarios.

## [0.1.0-alpha.3] - 2025-11-06

### 🛠 Fixes

- Rescaled video frame timestamps during re-encode so Chromecast direct-play
  exports remain within the 200 ms duration tolerance.

### 🧪 Tests

- Synchronized configuration-loading tests with a global environment mutex to
  prevent nightly-only race conditions.

### 🧹 Maintenance

- Updated CLI integration suites to use `cargo::cargo_bin!` for compatibility
  with custom Cargo build directories.

## [0.1.0-alpha.1] - 2024-09-01

### 🚀 Features

- Handle multiple devices ([#6](https://github.com/ns-mkusper/direct-play-nice/pull/6))

### ⚙️ Miscellaneous Tasks

- Get release workflow working ([#12](https://github.com/ns-mkusper/direct-play-nice/pull/12))

<!-- generated by git-cliff -->
