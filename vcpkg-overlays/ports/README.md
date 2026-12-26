# vcpkg overlay ports

Local copies of upstream vcpkg ports with the deliberate changes listed below.
CI, the Docker image, and the documented local build set `VCPKG_OVERLAY_PORTS`
to this directory. Refresh a copy from the pinned vcpkg commit in `Cargo.toml`
when the pin moves, then re-apply the changes described here.

- `dav1d`: applies `0001-msvc-stdatomic-has-include-next.patch`. MSVC 14.52
  (Visual Studio 18) evaluates `__has_include_next` in dav1d's MSVC
  `stdatomic.h` shim even when the clang check before it is false, and fails
  to compile. Drop the patch once the pinned dav1d release guards it.
- `x264`: fetches the archive from the GitHub mirror; code.videolan.org answers
  archive downloads with an anti-bot page.
- `ffmpeg`:
  - enables `cuda-llvm` and the `scale_cuda` filter on Linux when clang is
    available, so the CUDA resize backend has its filter. Upstream never
    compiles the CUDA kernels.
  - applies `0051-cuviddec-drain-queued-output.patch`, a backport of FFmpeg
    commit `303510f9d1fe`. Without it the CUVID decoders can attach a later
    picture to an earlier timestamp. Drop the patch once the pinned FFmpeg
    release includes the fix.
