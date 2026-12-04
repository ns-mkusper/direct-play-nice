# Sonarr/Radarr Integration

`direct-play-nice` can be wired as a custom script in Sonarr/Radarr pipelines.

## High-level flow

1. Arr service imports media.
2. Custom script invokes `direct_play_nice`.
3. Successful conversion output replaces source according to configured behavior.

## Hook setup and verification

In `Settings -> Connect -> Custom Script`, enable both `On Import` (called
`On Download` in some versions) and `On Upgrade`. The first subscription covers
initial imports; the second covers replacements. With only the first enabled,
Arr can replace a converted movie or episode with a large download without
invoking DPN again.

Check the saved notification in the UI or read `/api/v3/notification`: the DPN
Custom Script should have `onDownload=true` and `onUpgrade=true`. This is a
notification setting, not the quality profile's permission to download upgrades.
Keep quality-only upgrades conservative when DPN controls output quality;
otherwise Arr may repeatedly replace a smaller converted file with a higher
quality release.

Use a disposable test item to check the initial import and a subsequent upgrade.
The upgrade should invoke DPN with `*_eventtype=Download` and `*_isupgrade=True`.
After a successful conversion, check that the final output is playable, the
replaced library original and `.direct-play-nice.bak` are gone, and Arr recognizes
the output after scanning. A failed conversion must leave the source available.
The custom script's `Test` button only checks the non-converting Test event; it
does not prove that upgrade notifications are enabled.

Enabling the hook is not retroactive. Existing unconverted media needs a
separate, deliberate conversion pass. Language audits are not a general
compression pass either. Do not delete an existing remux just because another
movie has a `.fixed.mp4`: verify a successful replacement for that exact file.
Servarr finalization replaces the imported library file; it does not recursively
delete the download client's staging or seeding directories.

## Event behavior

The binary auto-detects Sonarr/Radarr custom-script invocations:

- `sonarr_eventtype=Download` and `radarr_eventtype=Download` trigger conversion.
- Upgrades use the same `Download` event, with `sonarr_isupgrade=True` or
  `radarr_isupgrade=True`; there is no separate `Upgrade` event to configure
  in DPN.
- Non-download events (for example `Test`, `Grab`, `Rename`) exit cleanly.

## Naming and replacement notes

- DPN picks the replacement's container before naming the file. It keeps the
  source container when every selected device can play it, and otherwise uses a
  container all of them support (`mp4` for `--device all`).
- Use `--servarr-output-suffix` to control output naming.
- `--servarr-output-extension` (deprecated) forces a container: `mp4`, `m4v`,
  `mov`, `mkv`, or `match-input` to keep the source container. The forced
  container must be playable on every selected device.
- `--delete-source` applies to direct CLI usage.

### Replacement policy

For each imported file DPN resolves three paths from the original
(`<input>` below is the full original filename, `<final>` the resolved
output name):

| Path | Purpose |
| --- | --- |
| `<final>.direct-play-nice.tmp.<ext>` | Where the transcode writes. Created next to the final path. |
| `<input>.direct-play-nice.bak.<ext>` | Where the original is parked during promotion. |
| `<final>` | The file Sonarr/Radarr ends up with. |

The sequence on success is: transcode into the temporary file, validate it,
rename the original to the backup path, rename the temporary file to the final
path, delete the backup. Both renames stay on the same filesystem, so the final
path never holds a partial file. Direct CLI conversion stages through the same
`.direct-play-nice.tmp` file and promotes it by rename; only the backup step is
Servarr-specific.

On a transcode or validation failure the temporary file is removed and the
original is left where it was. If the process is killed mid-transcode the
original is untouched and the temporary file is left behind for you to delete.
If the process dies between the two renames, the original is still complete
under the `.bak` name; rename it back by hand.

Already-compatible inputs produce no output and are left in place.

### Optional strict replacement guard

On Linux, set both options to enable a more conservative replacement path:

```toml
servarr_strict_preservation = true
servarr_rollback_dir = "/mnt/data4/dpn-rollbacks"
```

You can also pass `--servarr-strict-preservation` and
`--servarr-rollback-dir DIR`. Create the directory first and ensure that it is
outside every Plex and Servarr library root. The guard does not discover library
roots. It requires a path below `/mnt/data4`, with no symlink components, and
accepts local ext4, XFS, and Btrfs filesystems only. The guard uses DPN's linked
FFmpeg libraries for inventory and decoding; it does not run `ffmpeg` or
`ffprobe`. DPN must be able to start its own executable for each inspection;
otherwise it holds the job. A hung decoder can still hold the job and its locks.
Other features, such as the bitmap OCR remux fallback, may invoke an external
`ffmpeg`.
The DPN process does not require root or `CAP_SYS_ADMIN`. Leave both options
unset for the existing replacement policy.

Before conversion, DPN locks the source inode and its directory against other
guarded DPN jobs. It also creates a rollback before checking whether an input
is already compatible, so a skipped job can leave a rollback. It copies the
original into a unique file in the rollback directory, verifies its SHA-256
hash, and syncs the copy and directory. It preserves the group, mode, access
time, and modification time on both the copy and the output. It also copies and
verifies the ACLs and extended attributes visible to the service account. It
preserves the owner when possible. If changing to the original owner is denied,
DPN may retain the service UID only when all three mode permission classes are
equal, no special mode bits or visible non-user xattrs are present, and the
original group can be preserved. The copy and output must have the same verified
UID. Otherwise the job fails. The manifest records the original and rollback UID
and the expected output UID.

Equal mode classes preserve ordinary mode-bit read, write, and execute access,
not ownership privileges: the new owner can change permissions and attributes.
Hidden attributes, external access policies, ownership-based applications, and
quota accounting can also behave differently. Review these consequences before
using this fallback. DPN records the metadata and original change time in a
synced JSON file.

Linux can hide privileged attributes such as `trusted.*` from the service
account. DPN cannot assure that those hidden attributes are preserved. It also
cannot preserve inode change time (`ctime`) or creation time (`birthtime`).

DPN rejects existing staging or output files. It creates the staging file
exclusively without following symlinks, then gives FFmpeg a path to the open file
descriptor. Before promotion, it checks that the staging path still names that
file. This requires a usable `/proc/self/fd` on Linux. DPN also compares the
container metadata, streams, and chapters. It fully decodes every source and
candidate audio and video stream with single-threaded linked FFmpeg decoders.
It rejects decoder errors, corrupt frames, and error-level
FFmpeg messages. For audio, it compares track metadata, language, channel count
and decoded duration within 100 milliseconds. It also checks decoded audio
presentation times throughout each track. Each track must have continuous,
ordered coverage within two milliseconds or twice its time-base tick, whichever
is larger. A tick larger than five milliseconds is held. The source and output
start times must be within 20 milliseconds, and their end times within 30
milliseconds. Missing or ambiguous timestamps hold the job. These limits may
hold otherwise playable files. Audio packet bytes need not match,
so DPN can accept a re-encode. These checks do not prove that the audio content
is equivalent; even a different tone can pass. Each inspection runs in a separate
DPN process, so unrelated FFmpeg errors in the main process do not affect it.
For each subtitle stream, DPN compares a SHA-256 fingerprint of the codec
configuration, time base, ordered packet bytes, timestamps, durations and flags.
Stream positions must also match. Subtitle packet side data is not supported.
For example, a SubRip-to-`mov_text` conversion is held rather than assumed to
preserve the text. Missing presentation timestamps and unknown audio packet
side data also hold the job.
DPN compares display matrices and supported
mastering-display and content-light metadata exactly. It holds unknown or
invalid stream side data rather than ignoring it. For MOV and MP4, it also
holds the job when FFmpeg reports duplicate or unsupported HDR boxes. This
warning-based check requires libavformat 62.3.100 or 62.12.102; other versions
are held. FFmpeg may discard metadata without a recognized warning, so this
check does not prove that all malformed metadata is detected. Finally,
it checks the original's identity and hash again. Source tags must be preserved
except for encoder identifiers and stream `DURATION` tags. DPN checks stream
timing separately. For Matroska audio and video streams, DPN also permits
omitting or changing a specifically marked mkvmerge statistics set: `BPS`,
`NUMBER_OF_FRAMES`, `NUMBER_OF_BYTES`, `_STATISTICS_TAGS`,
`_STATISTICS_WRITING_APP` and `_STATISTICS_WRITING_DATE_UTC`, including their
`-eng` variants. These describe the old encoding and its statistics writer,
not the new stream. The marker, writer and numeric fields must identify the
recognized set. A `DURATION-eng` tag may be omitted or changed only when it
matches the source `DURATION`. Other tags remain required. For an audio track
in the same stream position in a
recognized MP4 brand, a missing `title` can match an identical, nonempty `name`
value. For strict MP4 output, DPN supplies an audio `name` as the muxer's `title`
when no title is present, so the muxer can write the track name. An existing
title is never replaced. Libavformat 62.3.100 (FFmpeg 8.0) does not expose MP4
track `name` tags, so strict mode holds all MOV/MP4 sources with that version
before conversion. Libavformat 62.12.102 (FFmpeg 8.1.2) exposes these tags and
is the only version audited for this check. The
`handler_name`, including its absence, must be unchanged; all other
source tags must still match. Conflicting output `title` and `name` values are
rejected. This check does not establish how Plex will display a track name. DPN
retains the rollback and metadata files after
success and logs the rollback path. A `.partial` file is not a verified rollback.
DPN may leave one after a failed copy. For Matroska streams without a duration
field, DPN uses a valid `DURATION` tag only when the start time is near zero. It
rejects missing or ambiguous timing. Container-level comparisons allow 100
milliseconds for muxing precision. Each video stream's reported start time must
match exactly. DPN also compares a SHA-256 fingerprint of every demuxed video
packet's presentation timestamp and non-key flags, sorted by presentation time.
Keyframe flags may change during re-encoding. For each packet, DPN compares
durations within the sum of the source and output time-base ticks. A
video time-base tick larger than five milliseconds is held. The decoded frame
count must match the packet count in each stream, and both files must have the
same count and decoded frame presentation timestamps. DPN disables FFmpeg's
generic timestamp fill-in and packet parsing for the packet scan, then
normalizes timestamps to exact fractions. Missing or
repeated timestamps, nonpositive durations, discarded packets, and packet side
data hold the job. DPN holds a file with more than 2,000,000 video packets
across all streams to bound memory use. Demuxers may still derive timestamps;
matching packet timing and frame timestamps does not prove that decoded frame
content is equivalent or that playback stays in sync. Subtitle packet timing
must also match exactly.

A failed verification may leave a staging file and block a later run. DPN does
not automatically remove it: even with an exclusively created file, a
competing writer can replace its pathname. Strict mode does not retry failed
conversions or remove conversion intermediates by pathname. It holds Matroska conversions
that require an intermediate file instead. It does not run subtitle OCR: bitmap
subtitles are held by the guard. Stop competing writers and inspect the named
path before removing anything manually.

The guard rejects ambiguous streams, bitmap subtitles, attachments, attached
pictures, unavailable or ambiguous timing, and unsupported stream types. It also
rejects language checking, retagging, language audits, and OCR sidecar writes
when these options are enabled. Some otherwise valid jobs will therefore be
held for manual review. FFmpeg can only detect errors that its decoders report;
a successful decode does not prove that the output matches the original. Text
subtitle content is not decoded or compared semantically. Bitmap subtitles are
held rather than treated as equivalent to OCR text.

The locks are advisory and do not stop other programs. An external writer can
still change a path after the final checks. If a filesystem error occurs after
promotion, DPN may report an error even though the output was already promoted;
use the retained rollback to recover. Do not enable the guard while other programs
are writing the same files. Validate the intended filesystem and permissions
before enabling it in production.

### Dry run

`--dry-run` (or `dry_run = true` in the config file) prints the plan for each
file in the event and exits before any write, rename, or delete. It is the
quickest way to confirm the resolved paths on a new install:

```bash
sonarr_eventtype=Download sonarr_episodefile_path=/tv/Show/S01E01.mkv \
  /path/to/direct_play_nice --config-file /path/to/direct-play-nice-sonarr.toml --dry-run
```

```text
Dry run: no file will be written, renamed, or deleted.
  Mode:            Sonarr Download event
  Input:           /tv/Show/S01E01.mkv
  Action:          transcode
                   - video codec hevc is not compatible with required H.264
  Output:          /tv/Show/S01E01.fixed.mp4
  Temp output:     /tv/Show/S01E01.fixed.direct-play-nice.tmp.mp4
  Backup:          /tv/Show/S01E01.direct-play-nice.bak.mkv
  Source:          moved to the backup path, then removed once the output is promoted
  ...
```

`--dry-run` also forces `servarr_language_dry_run` on and stops DPN from
updating its language cache, so a dry run of a language-checked import or a
`--servarr-language-audit` pass grabs nothing, blocklists nothing, and writes
nothing. `--output json` switches the report to JSON.

Example command in Sonarr custom script:

```bash
/path/to/direct_play_nice --config-file /path/to/direct-play-nice-sonarr.toml
```

## Optional language mismatch replacement

Language checks are off by default. When enabled on a Sonarr/Radarr `Download`
event, `direct-play-nice` inspects the imported file before conversion. If any
configured audio or subtitle language is missing, conversion is skipped and DPN
asks Sonarr/Radarr for manual-search release results. It only grabs a specific
replacement release when the returned release metadata or configured candidate
policy indicates the required languages. Existing-file/cutoff rejections may be
overridden for language upgrades, but unrelated rejection reasons are still
honored. If no verified candidate is available, DPN leaves the current file
untouched and does not request a blind redownload.

### CLI examples

Dry-run first while tuning your matching rules. This inspects the imported file,
queries Arr for replacement candidates when requirements are missing, and reports
what would happen without grabbing or blocklisting anything:

```bash
/path/to/direct_play_nice \
  --servarr-language-check \
  --servarr-language-dry-run \
  --servarr-language-candidate-policy custom-format-or-title \
  --required-audio-languages eng \
  --servarr-api-url http://127.0.0.1:8989 \
  --servarr-api-key "$SONARR_API_KEY"
```

After dry-run output looks correct, remove `--servarr-language-dry-run` to allow
DPN to grab the selected replacement and blocklist the old history item:

```bash
/path/to/direct_play_nice \
  --servarr-language-check \
  --servarr-language-candidate-policy custom-format-or-title \
  --required-audio-languages eng \
  --servarr-api-url http://127.0.0.1:8989 \
  --servarr-api-key "$SONARR_API_KEY"
```

### Config-file example

In a Sonarr/Radarr custom script, prefer keeping the command short and putting
policy in the DPN config file:

```bash
/path/to/direct_play_nice --config-file /path/to/direct-play-nice-sonarr.toml
```

```toml
servarr_language_check = true
servarr_language_audit = true
servarr_language_audit_scope = "history"
servarr_language_audit_lookback_days = 30
servarr_language_audit_max_searches = 20
# Optional: prevent persistent no-candidate items from consuming every audit run.
servarr_language_audit_no_candidate_cooldown_days = 14
# Optional: limit a Sonarr audit to specific episode IDs.
# servarr_language_audit_episode_ids = "123,456"
required_audio_languages = "eng"
# Leave empty unless subtitle completeness is a goal.
required_subtitle_languages = ""
# Optional: for trusted English-native libraries, retag untagged audio before
# deciding the file is missing English audio.
servarr_untagged_audio_language = "eng"
servarr_api_url = "http://127.0.0.1:8989"
servarr_api_key = "..."

# Recommended while tuning rules. Logs the selected candidate but does not grab
# or blocklist anything. The global dry_run below implies this setting.
servarr_language_dry_run = true

# Optional: print the full replacement plan and exit without writing anything.
# Useful on a first run against a real library; remove once the paths look right.
# dry_run = true

# strict only trusts explicit Arr language/subtitle metadata. custom-format-or-title
# also trusts matching custom formats and strong tokens like Dual-Audio/Multi-Subs.
servarr_language_candidate_policy = "custom-format-or-title"
```

For Radarr, use the Radarr URL/key instead:

```toml
servarr_api_url = "http://127.0.0.1:7878"
servarr_api_key = "..."
```

`servarr_api_url` and `servarr_api_key` can also be supplied with CLI flags or
environment variables. Supported env names include `SONARR_URL`,
`SONARR_API_KEY`, `RADARR_URL`, and `RADARR_API_KEY`.

After grabbing a verified replacement, DPN marks the current download failed in
Arr history so the old release is blocklisted. It resolves that history item
from the Arr download id when available, or from
`DIRECT_PLAY_NICE_SONARR_HISTORY_ID` / `DIRECT_PLAY_NICE_RADARR_HISTORY_ID` if
your wrapper provides it, and marks the download's `grabbed` record failed: Arr
cannot blocklist a release from its import record.

Candidates whose title is already on the item's Arr blocklist are skipped, since
Arr matches its blocklist per indexer and would otherwise grab the same release
from another indexer. Candidates that are the release behind the current file,
identified from its Arr history and scene name, are skipped as well. If Arr
refuses a grab, DPN tries the next candidate (up to three).

Release titles do not always list every audio track, so the audit checks its own
grabs after Arr imports them. Each grab is remembered in DPN's cache next to the
no-candidate cooldown. At the start of every audit run, DPN looks for the import
of each remembered grab in Arr history and assesses the imported file against
the languages the grab was meant to provide. If a required language is still
missing, DPN marks that release's `grabbed` history record failed so Arr
blocklists it, clears the item's no-candidate cooldown, and the same run
searches the item again. Grabs that are not imported within 14 days are
forgotten. With `servarr_language_dry_run`, DPN only reports what it would
blocklist.

For Sonarr/Radarr, a language-better file can be stuck as a completed queue item
when Arr considers it a quality downgrade. Audit mode checks those pending
imports; when the pending file satisfies DPN's language policy, apply mode
deletes the old episode/movie-file entry, posts manual import, and removes the
completed queue item without deleting the downloaded replacement. DPN decides
from the audio and subtitle tracks of the downloaded file when it can read it,
and from the release title and custom formats otherwise.

The default examples above require English audio only. Extra audio languages are
allowed; a file with English plus Japanese audio still satisfies
`required_audio_languages = "eng"`. Use stricter audio requirements such as
`eng,jpn` only for libraries where preserving the original language alongside the
dub is required. Leave `required_subtitle_languages` empty if missing subtitles
are acceptable.

Untagged streams are handled conservatively. By default, `und`/empty language
metadata does not satisfy a required language. If a library is known to be
English-native, set `servarr_untagged_audio_language = "eng"` or pass
`--servarr-untagged-audio-language eng` to remux unknown audio streams with an
English tag before DPN searches for replacement releases. The remux uses stream
copy, writes through a temporary file, and never overwrites an explicit
non-unknown language tag. `servarr_language_dry_run = true` only reports the
retag action. Use `servarr_untagged_subtitle_language` only for trusted subtitle
streams; DPN does not run speech recognition or globally infer `und = eng`.

Candidate policies control how much DPN infers before a replacement is grabbed:

- `strict`: only explicit Arr language/subtitle metadata.
- `custom-format`: explicit metadata plus matching Arr custom format names such
  as `Anime-multi-audio` or `anime-multi-sub`.
- `custom-format-or-title`: custom formats plus strong title tokens such as
  `Dual-Audio`, `Multi-Audio`, `Multi-Subs`, or `MSubs`.
- `title-guess`: looser title matching. Use dry-run first.

DPN always treats the already-imported file differently from candidate releases:
actual file compliance is based on FFmpeg stream metadata, then cached by DPN.
The best-effort cache defaults to
`$XDG_CACHE_HOME/direct-play-nice/servarr-language-cache.json` or
`~/.cache/direct-play-nice/servarr-language-cache.json`; override it with
`DIRECT_PLAY_NICE_LANGUAGE_CACHE`.

## Periodic language audit

The Download-event hook only runs when Arr imports a file. To catch delayed dubs
or subtitles that appear days later, run an audit from cron/systemd/launchd with
no Arr custom-script environment variables.

### Language upgrade process

The periodic audit is language-first. It treats queue remediation, delayed
dub/sub searches, and conservative torrent cleanup as separate stages so a bad
or blocked queue item does not permanently prevent a better language candidate
from importing.

```mermaid
flowchart TD
    A[Start periodic Servarr language audit] --> B[Fetch current Arr queue]
    B --> C[Log Sonarr queue health before cleanup]
    C --> D{Bad queue item?}
    D -->|Invalid/wrong episode or multi-episode pack| E[Remove and blocklist]
    D -->|Completed importPending/importBlocked language upgrade| F[Manual import if candidate satisfies language policy]
    D -->|Stale zero-size torrent older than configured days| G{Within stale cleanup cap?}
    G -->|Yes| H[Remove, blocklist, and search replacement]
    G -->|No| I[Leave queued torrent for later run]
    D -->|No| I
    E --> J[Fetch queue again]
    F --> J
    H --> J
    I --> J
    J --> K[Log queue health after cleanup/import]
    K --> L{Audit scope}
    L -->|latest-missing| M[Scan inventory, filter non-compliant items, newest first]
    L -->|inventory| N[Scan inventory backlog]
    L -->|history| O[Scan recent import history]
    M --> P{Required languages present?}
    N --> P
    O --> P
    P -->|Yes| Q[Cache compliant language report]
    P -->|No and cooldown active| R[Skip search this run]
    P -->|No and cooldown expired| S[Search Arr releases]
    S --> T{Verified language candidate?}
    T -->|Yes| U[Grab replacement and blocklist old history item]
    T -->|No| V[Record no-candidate cooldown]
    U --> W[Next run imports or force-imports pending replacement]
    Q --> X[Log audit summary]
    R --> X
    V --> X
    W --> X
```

Queue health is logged at the start of Sonarr audits and after cleanup/import
stages. The log includes total queue items, completed import-pending/import-blocked
items, stale zero-size torrents, queued nonzero torrents, active downloads, and
invalid/mismatch warning counts. Use those counters to distinguish genuine bad
queue entries from a saturated torrent client. For example, many old zero-size
queued torrents may indicate Deluge's active download queue is too small rather
than a bad release.

Run an audit with:

```bash
/path/to/direct_play_nice \
  --config-file /path/to/direct-play-nice-sonarr.toml \
  --servarr-language-audit \
  --servarr-language-audit-lookback-days 30 \
  --servarr-language-audit-max-searches 20 \
  --servarr-language-dry-run
```

By default, audit mode uses `--servarr-language-audit-scope history`: it queries
recent Sonarr/Radarr imports, inspects the actual imported file language
metadata, updates DPN's cache, and release-searches only missing-language items
up to `--servarr-language-audit-max-searches`. Use
`--servarr-language-audit-scope inventory` with Sonarr to inspect the current
library inventory instead of only recent import history. Inventory scope walks
series episode files, checks current media metadata, then uses each missing
item's latest import history entry before any apply-mode grab/blocklist action.
Use `--servarr-language-audit-scope latest-missing` to inspect inventory, keep
only currently non-compliant files, sort those by newest air/release date first,
and spend the search budget on recent delayed dubs/subs before older backlog.

If early inventory items repeatedly return no approved replacement, set
`--servarr-language-audit-no-candidate-cooldown-days` (or
`servarr_language_audit_no_candidate_cooldown_days`) so those no-candidate items
are not release-searched again until the cooldown expires. For weekly delayed
sub/dub drops, use
`--servarr-language-audit-latest-missing-no-candidate-cooldown-days` (or
`servarr_language_audit_latest_missing_no_candidate_cooldown_days`) to give
`latest-missing` a shorter retry window than broad backlog sweeps. Each
consecutive no-candidate result for the same item doubles its cooldown (for
example 2, 4, 8, then 14 days) up to
`--servarr-language-audit-no-candidate-max-cooldown-days` (or
`servarr_language_audit_no_candidate_max_cooldown_days`, default `14`), so items
that never find a release stop costing an indexer search every few days. Set it
at or below the cooldown to keep a fixed retry window. DPN stores
this best-effort state in
`$XDG_CACHE_HOME/direct-play-nice/servarr-language-no-candidate-cache.json` or
`~/.cache/direct-play-nice/servarr-language-no-candidate-cache.json`; override it
with `DIRECT_PLAY_NICE_LANGUAGE_NO_CANDIDATE_CACHE`. This lets later inventory
items get searched on subsequent capped audit runs instead of reprocessing the
same no-candidate edge every day.

For focused Sonarr batches, pass `--servarr-language-audit-episode-ids` with a
comma-separated episode ID list.

DPN also checks completed pending imports that Sonarr/Radarr refused for quality
hierarchy reasons. When deciding whether to force-import a pending language
upgrade, DPN inspects the existing media file's actual stream metadata instead of
trusting Arr's language label. This lets a lower-quality pending file replace a
higher-quality current file only when the current file is missing a required
language and the pending file satisfies the language policy.

Sonarr auto-grabs are limited to releases that map back to the single requested
episode; multi-episode and season-pack results are skipped even when their titles
contain strong language hints. During audits, DPN can also clean up hopeless
queue entries: completed warning items with invalid season/episode or wrong
multi-episode mappings are removed and blocklisted, while quality-only warnings
are left for possible force-import. Set
`--servarr-language-audit-stale-queue-days` to also remove and blocklist
zero-size torrent queue items that have not acquired metadata after the given
number of days. DPN immediately searches for a replacement after stale cleanup,
preferring non-torrent candidates when possible; use
`--servarr-language-audit-stale-queue-max-removals` to cap churn per run. Keep
dry-run enabled while reviewing reports; remove
`--servarr-language-dry-run` only when you want DPN to grab selected
language-upgrade candidates, blocklist the old history item, force-import
eligible pending replacements, and clean bad queue entries.

This feature assumes DPN is the authority for language upgrades. To avoid Arr
and DPN fighting each other, keep ordinary Arr quality-only upgrades conservative
or disabled for libraries where DPN should make language-first replacement
decisions.

## Safe language upgrade runbook

Language replacement is intentionally opt-in and should be rolled out in small,
observable batches. A safe operator workflow is:

1. **Start with a dry-run history audit.** This catches delayed dubs/subs for
   recent imports without scanning the whole library:

   ```bash
   /path/to/direct_play_nice \
     --config-file /path/to/direct-play-nice-sonarr.toml \
     --servarr-language-audit \
     --servarr-language-audit-scope history \
     --servarr-language-audit-lookback-days 30 \
     --servarr-language-audit-max-searches 20 \
     --servarr-language-dry-run
   ```

2. **Use `latest-missing` dry-run for delayed dub/sub follow-up.** This
   prioritizes newest aired/released non-compliant files before older backlog:

   ```bash
   /path/to/direct_play_nice \
     --config-file /path/to/direct-play-nice-sonarr.toml \
     --servarr-language-audit \
     --servarr-language-audit-scope latest-missing \
     --servarr-language-audit-max-searches 25 \
     --servarr-language-audit-latest-missing-no-candidate-cooldown-days 2 \
     --servarr-language-dry-run
   ```

3. **Use inventory dry-run for backlog discovery.** This can be slow on large
   libraries, so keep the search cap low while tuning:

   ```bash
   /path/to/direct_play_nice \
     --config-file /path/to/direct-play-nice-sonarr.toml \
     --servarr-language-audit \
     --servarr-language-audit-scope inventory \
     --servarr-language-audit-max-searches 25 \
     --servarr-language-dry-run
   ```

4. **Review candidate evidence before apply mode.** Prefer candidates with
   explicit Arr language metadata or strong custom-format/title evidence such as
   `Anime-multi-audio`, `anime-multi-sub`, `Dual-Audio`, `Multi-Audio`, or
   `Multi-Subs`. Treat unrelated rejections such as blocked indexers, unknown
   series, or seed/availability failures as blockers. Do not add subtitle
   requirements unless missing subtitles should trigger redownloads.

5. **Apply only a focused batch.** Use Sonarr episode IDs from the dry-run logs
   to constrain the destructive run. Keep `--servarr-language-audit-max-searches`
   at or below the number of intended items:

   ```bash
   /path/to/direct_play_nice \
     --config-file /path/to/direct-play-nice-sonarr.toml \
     --servarr-language-audit \
     --servarr-language-audit-scope inventory \
     --servarr-language-audit-episode-ids "12345,12346,12347" \
     --servarr-language-audit-max-searches 3
   ```

6. **Watch Arr's queue and history.** A successful Sonarr language replacement
   usually goes `grabbed` → `downloadFolderImported`; the imported file should
   then show the required audio/subtitle languages in Arr media info. Some
   candidates may remain queued/downloading for a while, and failed alternates in
   history do not necessarily mean the current queued candidate failed.

7. **Prioritize recent items when needed.** Prefer `latest-missing` for a
   built-in newest-missing priority lane. DPN can also target a caller-supplied
   list of Sonarr episode IDs with `--servarr-language-audit-episode-ids` for
   fully custom Sonarr batches.

8. **Verify and repeat.** Re-run the same command with
   `--servarr-language-dry-run`. Completed items should no longer be searched;
   remaining missing items should either show a queued candidate, no candidate,
   or a rejection reason to fix before another apply batch.

For Sonarr/Radarr, keep the same dry-run-first workflow. In apply mode, DPN may
force-import completed pending replacements that satisfy the language policy by
deleting the old episode/movie-file entry, posting manual import, and removing
the stale completed queue item.

## Practical wrapper pattern

For GPU OCR environments, keep a stable wrapper script as the command Sonarr
or Radarr calls. This keeps runtime paths and OCR flags centralized.

Example wrapper:

```bash
#!/usr/bin/env bash
set -euo pipefail

export ORT_DYLIB_PATH=\"/opt/onnxruntime/lib/libonnxruntime.so\"
export LD_LIBRARY_PATH=\"/opt/onnxruntime/lib:${LD_LIBRARY_PATH:-}\"

exec /path/to/direct_play_nice --config-file /path/to/direct-play-nice-sonarr.toml
```

This avoids drift between manual shell runs and Arr-triggered runs.

For service-specific script setup, see the Servarr docs:

- <https://wiki.servarr.com/sonarr/custom-scripts>
- <https://wiki.servarr.com/radarr/custom-scripts>
