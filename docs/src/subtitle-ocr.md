# Subtitle OCR

Bitmap subtitle formats (PGS/VobSub/DVD) are not directly compatible with MP4
Direct Play in many client stacks. `direct_play_nice` can OCR bitmap subtitles
into text tracks using AI OCR backends (PP-OCR/Tesseract). This path is meant
for bitmap subtitle streams; text subtitles are muxed directly when compatible.

For official GPU architecture/provider references and compatibility links, see
[Hardware Acceleration](./hardware-acceleration.md).

## Defaults

- `--sub-mode auto`
- `--ocr-engine auto`
- `--ocr-format srt`
- `--skip-redundant-ocr`: a bitmap stream is not OCR'd when the input already
  has a text subtitle stream with the same language and forced flag. Bitmap
  streams without a language tag are always OCR'd.

## Common overrides

- `--sub-mode skip` disable subtitle processing
- `--sub-mode force` force subtitle processing
- `--ocr-engine pp-ocr-v4` force PP-OCR v4 pipeline
- `--ocr-engine pp-ocr-v3` fallback for older GPU/runtime combinations
- `--ocr-format ass` request ASS (may be downgraded in MP4)
- `--ocr-write-srt-sidecar` write `.srt` sidecars in addition to embedded output
- `--no-skip-redundant-ocr` OCR every bitmap stream, including ones a text
  stream already covers
- `--ocr-languages eng,spa,pol,chi` OCR only bitmap streams in these languages.
  `chi` covers every Chinese tag (`zh`, `zh-Hant`, `cmn`, `yue`, ...). Bitmap
  streams in other languages are dropped from MP4 output, so this trades those
  tracks for speed; untagged streams are always OCR'd. Off by default.

## PGS line pipeline

Blu-ray (PGS) subtitles in English and other Latin-script languages go through
a line pipeline instead of the text detector. It is on by default when the
PP-OCR engine is in use; set `DPN_OCR_PGS_LINES=off` to fall back to the
detector route below.

1. Each PGS composition object is recognized on its own, with its position.
2. The object is rendered to an ink image twice: once from fill luminance and
   once from fill colour, where the fill is the colour deep inside the strokes
   and the outline is the colour that touches transparency. The second render
   handles signs whose outline is brighter than their fill. When the two
   renders differ, the one that recovers at least as much text with higher
   confidence wins.
3. Spatially separate parts of an object are straightened independently when
   they sit at different angles (signs at up to ±60°).
4. Glyphs are grouped into lines by their vertical centre at the line's own
   scale, so descenders that reach into the next line no longer merge two
   lines. Punctuation and i-dots join the line of the nearest glyph. Each line
   is cut out with only its own pixels.
5. Each line is read twice by the PP-OCRv5 recognizer (English:
   `en_PP-OCRv5_rec_mobile_ir9.onnx`, other Latin-script languages:
   `latin_PP-OCRv5_rec_mobile_ir9.onnx`): once as is and once stretched
   horizontally by 1.25, which keeps double letters apart. The more confident
   reading is kept.
6. Runs of dots are counted in the image and restore ellipses that the
   recognizer shortens. In English, standalone `l`/`I` confusions (`l'm`,
   `ls`) are corrected.
7. Results are cached per worker by object bitmap, so openings, endings and
   persistent signs are read once and come out identical in every episode.

The English model is provisioned like the Latin one: the upstream file is
downloaded, checked against its pinned SHA-256, and only its IR version is
lowered for ONNX Runtime 1.16. Tesseract, word-crop segmentation and the
English de-gluing heuristics are not used on this route.

### Signs

On-screen signs (text that is rotated, off-centre, a different size, or at the
top of the screen in a different colour from the dialogue) are kept apart from
dialogue:

- The SRT sidecar has separate sign cues with their own timing. A sign that
  stays on screen across several lines of dialogue is one cue, not repeated
  inside each dialogue cue.
- An MP4 `mov_text` track shows one sample at a time, so the muxed track is
  sliced at every cue boundary. While a sign is on screen, its text is shown
  above the current dialogue.

## OCR flow

Bitmap subtitle OCR runs as a side pass after the main media streams are planned.
The default path is PP-OCR first; Tesseract is only used as a quality fallback
when enabled and when the PP-OCR result fails generic quality checks.

```mermaid
flowchart TD
    A[Input container] --> B{Subtitle stream type}
    B -->|Text subtitle| C[Copy or remux text subtitle]
    B -->|Bitmap subtitle| D[Decode subtitle packets]
    D --> E[Rasterize subtitle rectangles to OCR images]
    E --> F[Select OCR engine and runtime provider]
    F --> G[Run PP-OCR detector and recognizer]
    G --> H[Prune impossible geometry]
    H --> I[Generic text normalization]
    I --> J{Spacing or quality issue?}
    J -->|No| N[Emit OCR cue]
    J -->|Yes| K[Try PP-OCR word/phrase recovery]
    K --> L{Recovered output improves quality?}
    L -->|Yes| N
    L -->|No| M{Safety fallback enabled and useful?}
    M -->|Yes| N
    M -->|No| N
    N --> O[Write SRT/ASS track]
    O --> P[Mux output and optional sidecar]
```

Quality checks include low spacing density, long glued tokens, mixed-case glue,
low-information garbage fragments, and impossible bounding boxes. The goal is to
prefer the best AI OCR result first, then use the fallback only for residual
cue-level failures.

## GPU behavior

The OCR runtime attempts provider fallback when available (for example CUDA,
DirectML, CoreML, then CPU). You can force behavior with:

- `DPN_OCR_REQUIRE_GPU=1`
- `DPN_OCR_FORCE_CPU=1`

ONNX engines:

- `--ocr-engine pp-ocr-v4` for modern GPU/runtime stacks
- `--ocr-engine pp-ocr-v3` for legacy/older GPU compatibility cases

Linux runtime notes:

- Ensure CUDA/cuDNN and ONNX Runtime are version-compatible.
- `ORT_DYLIB_PATH=/path/to/libonnxruntime.so` can be used if ONNX Runtime is
  not discoverable on default library paths.
- For older NVIDIA stacks, `--ocr-engine pp-ocr-v3` can be more stable than
  `pp-ocr-v4`.
- Use `scripts/ocr-tools/check_gpu_env.sh` to inspect runtime/library setup.
- Containerized workloads may need NVIDIA Container Toolkit and exposed runtime
  libraries.

## Model location

Models are downloaded to a default model directory unless `DPN_OCR_MODEL_DIR`
is set.

Default model filenames:

- v4: `ch_PP-OCRv4_det_infer.onnx`, `ch_ppocr_mobile_v2.0_cls_infer.onnx`,
  `en_PP-OCRv4_rec_infer.onnx`
- v3: `ch_PP-OCRv3_det_infer.onnx`, `ch_ppocr_mobile_v2.0_cls_train.onnx`,
  `en_PP-OCRv3_rec_infer.onnx`

Optional profile rec models are also auto-provisioned (downloaded on first use
if missing in the model directory):

- `en_PP-OCRv5_rec_mobile_ir9.onnx` (PGS line pipeline, English)
- `latin_PP-OCRv5_rec_mobile_ir9.onnx` (PGS line pipeline, other Latin-script
  languages)
- `latin_PP-OCRv3_rec_mobile.onnx`
- `japan_PP-OCRv4_rec_mobile.onnx`
- `korean_PP-OCRv4_rec_mobile.onnx`
- `chinese_cht_PP-OCRv3_rec_mobile.onnx`

Override paths for these optional profiles with:

- `DPN_OCR_REC_LATIN_MODEL`
- `DPN_OCR_REC_MULTILINGUAL_MODEL`
- `DPN_OCR_REC_JAPANESE_MODEL`
- `DPN_OCR_REC_KOREAN_MODEL`
- `DPN_OCR_REC_CJK_MODEL`

`DPN_OCR_REC_MULTILINGUAL_MODEL` is local-first: if unset, OCR auto-detects a
compatible multilingual recognizer already present in the model directory
(for example `multilingual_PP-OCRv4_rec_infer.onnx`) and uses it when script
routing targets multilingual coverage. Unlike latin/japanese/korean/cjk
profiles, this profile is not downloaded automatically.

Override recognition profile routing (language -> profile) with:

- `DPN_OCR_REC_PROFILE_OVERRIDES`
  Example: `spa=latin,rus=multilingual,sr-Latn=latin`
  Script tags are also recognized automatically (for example `zh-Hant`,
  `sr-Cyrl`, `sr-Latn`).
- `DPN_OCR_LANGUAGE_SCRIPT_HINTS`
  Example: `rus=Cyrl,ara=Arab,srp=Cyrl`
- `DPN_OCR_ROUTING_MANIFEST`
  Path to custom TOML routing manifest
  (default: `config/ocr-routing.toml` in the repo source tree).

## Config-file example

```toml
sub_mode = "auto"           # auto | force | skip
ocr_default_language = "eng"
ocr_engine = "auto"         # auto | tesseract | pp-ocr-v3 | pp-ocr-v4 | external
ocr_format = "srt"          # srt | ass
ocr_write_srt_sidecar = false
skip_redundant_ocr = true   # false OCRs bitmap streams a text stream already covers
# ocr_languages = "eng,spa,pol,chi"  # unset OCRs every language
ocr_external_command = "python3 /opt/ocr/run.py"
```
