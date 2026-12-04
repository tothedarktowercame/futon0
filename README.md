# futon0 — Stack Instrumentation, Reporting, and Capability Observation

> **New to FUTON? Start with [INSTALL.md](INSTALL.md)**: what FUTON is for, and
> how to install and run the shared core (evidence store + Agency) on your own
> machine. Verified on a fresh machine 2026-09-26.

`futon0` is the local instrumentation layer of the futon stack. It gathers
derivative signals from work that is already happening, turns them into usable
reports, and keeps the Stack HUD live. In practice that means git/activity
rollups, recording ingest, vitality scans, quarterly reflection reports, and
adjacent observer tools like FutonZero.

`futon0` should stay read-mostly and derivative. It is not the main store of
truth, and it should not create parallel life-logging. Its job is to read the
stack's existing traces and make them inspectable.

## What futon0 is for

- Keep the Stack HUD supplied with local operational state.
- Produce derivative reporting from existing traces rather than new manual logging.
- Host local-first observer tooling that can read the stack and emit auditable artifacts.
- Provide utility scripts that other futons depend on.

## Next steps

- Improve the reporting mechanism that now has a working end-to-end demo:
  - backfill or regenerate missing HUD summary history
  - make quarterly sections line up with the protocol attestation targets
  - switch from git-log fallback to richer Evidence Landscape / `futon1a` sources as they become reliable
- Advance [M-futonzero-capability](/home/joe/code/futon0/holes/missions/M-futonzero-capability.md):
  - treat FutonZero as the adjacent read-only observer mission
  - use `scripts/futonzero.clj` and `scripts/futon0/futonzero/*` as the implementation surface
  - keep it aligned with the same derivative-only discipline as the reporting pipeline

## The Futon Stack

```mermaid
flowchart TB
    subgraph F0["futon0 — Utilities & HUD"]
        direction LR
        scripts["Scripts<br/>(git vitality, Zoom, voice)"]
        hud["Stack HUD<br/>(boundary gaps, reminders)"]
    end

    subgraph F1["futon1 — Storage"]
        direction LR
        xtdb["XTDB<br/>(entities, relations)"]
        api["HTTP API<br/>(:8080)"]
    end

    subgraph F2["futon2 — AIF Lab"]
        direction LR
        ants["Ant Simulation<br/>(pattern experiments)"]
    end

    subgraph F3["futon3 — Interface Layer"]
        direction LR
        musn["MUSN<br/>(sessions, transport)"]
        patterns["Pattern Library<br/>(flexiargs, sigils)"]
        agency["Agency<br/>(agent coordination)"]
    end

    subgraph F3A["futon3a — Sidecar"]
        direction LR
        portal["Portal<br/>(Drawbridge queries)"]
    end

    subgraph F4["futon4 — Arxana"]
        direction LR
        arxana["Hypertext Client<br/>(scholia, links)"]
    end

    subgraph F5["futon5 — Meta-Patterns"]
        direction LR
        mmca["MMCA<br/>(cellular automata)"]
    end

    F0 --> F3
    F1 --> F3
    F2 --> F3
    F3A --> F3
    F4 --> F1
    F5 --> F3
```

| Layer | Purpose | Key Entry Points |
|-------|---------|------------------|
| **futon0** | Data collection, utilities, Stack HUD | `scripts/git_vitality_sync.sh`, `scripts/zoom_sync.py` |
| **futon1** | Persistent storage (XTDB), knowledge graph | `clojure -M:api` → `:8080` |
| **futon2** | AIF ant simulation, pattern experiments | `clj -M:run`, `clj -M:viz` |
| **futon3** | Interface layer: MUSN, patterns, Agency | `make dev` → `:5050/:6060/:6065` |
| **futon3a** | Sidecar queries via Drawbridge | `scripts/portal` |
| **futon4** | Arxana hypertext client (Emacs) | `dev/bootstrap.el` |
| **futon5** | Meta-pattern operators, MMCA | `bb -m futon5.mmca.metaevolve` |

## README Map

Each futon has a main README plus specialized docs. Use this to find what you need:

For a new collaborator's installation, start with
[Public installation readiness](README-public-install.md): the current public
repository inventory, Ubuntu prerequisites, Apollo isolation constraints, and
remaining installer work.

```mermaid
flowchart LR
    subgraph F0["futon0"]
        F0M["README.md<br/>(this file)"]
        F0B["README-boundary.md"]
        F0S["README-setup.md"]
        F0K["README-kimi.md"]
    end

    subgraph F1["futon1"]
        F1M["README.md"]
        F1A["README-archivist.md"]
        F1C["README-charon.md"]
        F1S["README-storage.md"]
    end

    subgraph F2["futon2"]
        F2M["README.md"]
        F2W["README-war.md"]
    end

    subgraph F3["futon3"]
        F3M["README.md"]
        F3AFF["README-affect.md"]
        F3AG["README-agency.md"]
        F3DB["README-drawbridge.md"]
        F3ERC["README-erc.md"]
        F3FOR["README-forum.md"]
        F3IRC["README-irc.md"]
        F3LAB["README-lab.md"]
        F3MUSN["README-musn-transport.md"]
        F3PAR["README-par.md"]
        F3PAT["README-patterns.md"]
        F3PER["README-peripherals.md"]
        F3PROOF["README-proofwork.md"]
        F3TAT["README-tatami.md"]
    end

    subgraph F4["futon4"]
        F4M["README.md"]
        F4V["README-validation.md"]
    end

    subgraph F5["futon5"]
        F5M["README.md"]
        F5C["README-cyber-mmca.md"]
        F5E["README-exotic-mode.md"]
        F5R["README-ratchet.md"]
    end
```

| Repo | README | Purpose |
|------|--------|---------|
| **futon0** | `README.md` | Stack overview, utility scripts |
| | `CHANGELOG.md` | Reporting and reflection surface changes over time |
| | `README-boundary.md` | Boundary gap tracking |
| | `README-setup.md` | Prerequisites for full stack |
| **futon1** | `README.md` | Storage layer overview |
| | `README-archivist.md` | Client usage patterns |
| | `README-charon.md` | Model invariant guardrails |
| | `README-storage.md` | XTDB internals |
| **futon2** | `README.md` | AIF ant simulation |
| | `README-war.md` | Biology-inspired extensions |
| **futon3** | `README.md` | Interface layer overview + quickstart |
| | `README-affect.md` | Affect signal wiring |
| | `README-agency.md` | Multi-agent coordination |
| | `README-forum.md` | Real-time collaboration |
| | `README-irc.md` | IRC bridge for agents |
| | `README-lab.md` | Lab notebook system |
| | `README-musn-transport.md` | IRC bridge, WebSocket, Drawbridge, HTTP ingest |
| | `README-par.md` | Post-Action Review workflow |
| | `README-patterns.md` | Sigil builder, embeddings CLI, pattern ingestion |
| | `README-peripherals.md` | Peripheral agent contract |
| | `README-proofwork.md` | Transport contract, check DSL, workday bridge |
| | `README-tatami.md` | Tatami HUD, cue embeddings, intent lifecycle |
| **futon4** | `README.md` | Arxana hypertext client |
| | `README-validation.md` | Reazon-backed validators |
| **futon5** | `README.md` | Meta-pattern operators |
| | `README-cyber-mmca.md` | MMCA controller framework |
| | `README-ratchet.md` | Windowed ratchet scoring |

## Devmap

The prototype roadmap lives in `../futon3/holes/futon0.devmap`. This README
tracks the concrete scripts and operational notes that back those entries.

`CHANGELOG.md` tracks improvements in the reporting surface itself so new
derivative capabilities, evidence sources, and attestation sections can be
reviewed over time rather than inferred from scattered commits.

---

## Git activity manifest
1. Run `scripts/git_vitality_sync.sh` to regenerate `git_activity.json` and the downstream `git_summary.edn` HUD feed in `../futon3/resources/vitality/`.
2. The helper script wraps `python3 scripts/git_activity.py` (configurable via `data/git_sources.json`) followed by `clojure -M:vitality/git-summary` inside the `futon3` repo, so one call refreshes the entire pipeline.
3. Optional automation: copy `systemd/user-git-vitality.service` and `systemd/user-git-vitality.timer` into `~/.config/systemd/user/` as `git-vitality.service`/`git-vitality.timer`, then run `systemctl --user daemon-reload && systemctl --user enable --now git-vitality.timer` for an hourly refresh.

## Zoom R4 ingest
- **The Zoom can also be read from phone1 over USB**, through the ssh tunnel with no laptop: see `README-zoom.md`.
- `scripts/zoom_sync.py --source /media/$USER/ZOOMR4 --dest ~/code/storage/zoomr4` copies WAV recordings off the Zoom R4, converts to MP3 when `ffmpeg` is present, and now normalizes `~/code/storage/zoomr4/meta/zoom_sync_index.json` as the single catalog (schema fields include SHA, recorder project, derived tags, mp3 path, duration/channel counts via `ffprobe`, and the curation status). The helper still regenerates `~/code/storage/zoomr4/meta/zoom_titles.json` for legacy callers but every edit flows through the catalog. Override the locations with `ZOOM_SYNC_META_DIR` or `ZOOM_SYNC_INDEX`/`ZOOM_SYNC_TITLES`.
- Add `--delete-from-recorder` to remove recorder files whose catalog status is `archive` or `trash` and clean up any empty recorder project directories. This honors `--dry-run`, so you can see the deletion list without touching the SD card.
- Add `--rename-hold` to rename recorder files for `hold` entries using the catalog title (sanitized, extension preserved). This also respects `--dry-run`.
- Update metadata inline via `python3 scripts/zoom_sync.py --title SHA=MySong` and `--status SHA=hold|archive|trash`. Each edit persists to the catalog, rewrites per-project `TITLES.TXT` entries on the recorder (`TRACK1_01.WAV :: My Chorus`), and keeps `~/code/storage/zoomr4` in sync with the recorder library; use `hold` for “Zoom + disk”, `archive` for “disk only”, and `trash` once you’re ready to delete from both.
- `python3 scripts/zoom_sync.py --list` (plus `--list-status hold` or `--list-limit 20`) prints the library sorted by recorded date so you can skim takes from the terminal. `--list-missing-titles` and `--auto-title-missing` still help fill friendly timestamp titles for recorder files that haven’t been curated yet.
- Enable automatic ingest via the sample `systemd/zoom-sync.path` + `.service` units documented in `systemd/README.md`.

## Zoom R4 transcription (on demand)
- `python3 scripts/zoom_transcribe.py ../storage/zoomr4/incoming/2025/12-30/20251230_105836_track1-01.wav` splits the file into 5-minute 16 kHz mono chunks, runs faster-whisper, and writes per-chunk transcripts plus a stitched full transcript under `data/zoomr4_transcripts/<stem>/`.
- Set `--output-dir` to control the output location and `--chunk-seconds 0` to skip chunking.
- The script uses `$FASTER_WHISPER_MODEL` or `/home/joe/opt/voice-typing-linux/faster-whisper-small` when present; pass `--model` to override.

## Transcript commentary (LLM + TTS)
- `python3 scripts/transcript_commentary.py /path/to/transcript.txt` chunks a transcript, gathers producer notes across all chunks, then requests a podcast-style commentary using the full conversation context. Outputs land under `<transcript_dir>/commentary`.
- Defaults: `--chunk-words 1200`, `--overlap-words 0`, `--model gpt-5.2-chat-latest`, `--words-ratio 1.0`, `--min-words 800`, `--max-words 8000`, `--commentary-segments 1`.
- Add `--commentary-segments N` to request multiple commentary turns (the script appends `continue` between turns).
- Add `--tts` plus `--piper-model`/`--piper-config` (or `PIPER_MODEL`/`PIPER_CONFIG`) to synthesize audio output.
- The producer-notes prompt defaults to `resources/prompts/commentary_system.prompt`; the commentary prompt defaults to `resources/prompts/commentary_followup.prompt`.
- For an end-to-end run (commentary + TTS + stitched mp3), use `python3 scripts/transcript_to_podcast.py /path/to/transcript.txt`. Defaults: `--commentary-segments 1`, `--pause-seconds 1.0`, `--model gpt-5.2-chat-latest`.
- See `README-podcast.md` for the full transcription -> commentary -> TTS -> stitching workflow and the relationship between the prompt files and helper scripts.

## Paper read-aloud (LLM + TTS)
- `python3 scripts/paper_to_readaloud.py /path/to/paper.txt` chunks plain-text or markdown paper input and renders it into spoken prose under `<paper_dir>/readaloud`.
- Add `--tts` plus `--piper-model`/`--piper-config` (or `PIPER_MODEL`/`PIPER_CONFIG`) to synthesize `paper_readaloud_segment_*.mp3` and stitch a final MP3.
- Defaults: `--chunk-words 1600`, `--overlap-words 120`, `--pause-seconds 0.6`, `--model gpt-5.2-chat-latest`.
- The narration prompt defaults to `resources/prompts/paper_readaloud_system.prompt`.
- See `README-paper-readaloud.md` for the full workflow.

## Vitality scanner stub
- `clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' -M -m futon0.vitality.scanner` (source: `scripts/futon0/vitality/scanner.clj`) inspects directories listed in `~/code/storage/futon0/vitality/vitality_scanner.json`, counts files touched during the current lookback window, optionally parses Tatami logs, and writes a summary JSON payload (default `~/code/storage/futon0/vitality/latest_scan.json`).
- Adjust `~/code/storage/futon0/vitality/vitality_scanner.json` to point at the directories/Tatami export you want to monitor, then call the scanner from cron/systemd alongside `git_vitality_sync.sh` to start the 30–45 day baseline run mentioned in the devmap.
- The sample `systemd/user-vitality-scanner.service` + `.timer` units run the scanner hourly and write straight into `../futon3/resources/vitality/latest_scan.json`, so Futon3’s Stack HUD stays live without manual copies. For more responsive updates, enable `systemd/user-vitality-scanner.path` to trigger scans on futon directory changes (throttled); details live in `systemd/README.md`.
- Each filesystem entry now supports an optional `import_index`/`import_limit`. Point `import_index` at `~/code/storage/zoomr4/meta/zoom_sync_index.json` (or any JSON index with `entries`) and the Stack HUD will report how many assets were already imported even if the drive is offline; this is how `zoomr4` shows “| 57 imported” along with the latest track titles.
- The vitality JSON data stores are a practical prototype for now; revisit this later for real-time, concurrent state management instead of periodic JSON snapshots.
- `~/code/storage/futon0/vitality/vitality_scanner.json` advertises `storage_status` so the futon0 vitality HUD raises a warning (“storage not backed up”) until the storage roots in `~/code/storage` are mirrored to offline media.
- Until the dedicated Stack HUD surface lands, Futon3 renders this telemetry inside the
  Tatami context pane (to keep the data visible); treat that integration as a preview
  rather than the final UI.
- **How to read the HUD:**
  - *Vitality* rows summarize how many files changed inside each watched directory during the scanner’s 24‑hour lookback window. A zero means “no edits today”, while a ⚠️ after “Tatami” warns that no sessions were logged during the configured gap window.
  - *Boundary gaps* come from `resources/boundary.edn` and report “missing evidence” counts per futon layer. These numbers increase when devmap entries go stale and shrink when you land corresponding artifacts; treat them as “proof debt” gauges for each layer.
  - *Reminders* are simple countdowns generated by `stack/status.clj` (weekly review, Tai Chi, etc.) so the HUD keeps both operational and calendar nudges in one place.

## Backup summary snapshots
- `clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' -M -m futon0.backup.snapshot --write` writes a snapshot under `~/code/backups/` with `summary.json` (+ `summary.md` by default). It pulls vitality data, recording ingest stats, and git summary when available. Run with `--validate <path>` to check a summary file against the minimal schema.

## Rhythm envelope aggregation
- `clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' -M -m futon0.rhythm.envelope --write` reads Stack HUD `YYYY-MM-DD.summary.json` files from `~/code/storage/futon0/vitality/stack-hud`, emits `envelopes.jsonl`, plus weekly/monthly aggregates, and can optionally write an EDN payload for FUTON1 via `--futon1-out <path>`.

## Weekly salients snapshot
- `clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' -M -m futon0.rhythm.salients --org ~/code/futon3/holes/aob.org --write` merges Org headlines with optional FUTON1 tag summaries into `salients.json`. Use `--futon1-tags <path>` to include a tags summary (EDN/JSON), and `--futon1-out`/`--futon3-out` to publish a handoff payload.

## Rhythm dry run (boundary checks)
- `clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' -M -m futon0.rhythm.dry-run` creates a temporary HUD summary, validates the backup cadence/report examples, runs envelope aggregation, and writes a salients snapshot to ensure M1→M2→M3 transitions stay coherent.

## Experiment harness + leaderboard
- `clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' -M -m futon0.rhythm.experiments --write` reads `envelopes.jsonl`, applies `data/backup_experiments.json`, and writes `experiments.json` plus a Markdown leaderboard into `~/code/backups/`.

## Quarterly rhythm analysis
- `clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' -M -m futon0.rhythm.quarterly --write` rolls up envelope summaries plus affect markers (see `data/affect_markers.json`) and writes both `quarterly.json` and a readable `quarterly.md` into `~/code/backups/`.
- Provide `--affect <path>` to point at a local `affect.jsonl`. The report groups affect events by quarter, surfaces top markers and source breakdowns, and includes recent trigger examples instead of placeholder cross-quarter averages.

## Affect transitions ingest (Evidence Landscape)
- `clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' -M -m futon0.rhythm.affect --entries-file /path/to/evidence-export.json --write` scans Evidence Landscape turns, detects affect-laden language plus novel follow-on terms, and emits `~/code/storage/futon0/vitality/affect.jsonl` (or `--output`) for quarterly correlation.
- For live querying, use `--evidence-url http://localhost:7070/api/alpha/evidence` when a local futon3c Agency is serving the Evidence Landscape.
- For demo or retrospective use before the Evidence Landscape is fully wired, pass one or more `--git-repo /path/to/repo` arguments. Commit messages and bodies are treated as fallback evidence and emitted into the same `affect.jsonl` format.
- Use `--lookback-hours`, `--since`, or `--until` to control the window, `--author` / `--session-id` to narrow the input set, and `--append` for incremental runs.
- This scanner is deliberately local and Evidence-Landscape-first; it no longer depends on the old FUTON1 affect-transition endpoint.

### Demo: quarterly report from Stack HUD summaries + Git logs
```bash
clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' \
  -M -m futon0.rhythm.affect \
  --git-repo ~/code/futon0 \
  --git-repo ~/code/futon3c \
  --git-repo ~/code/futon4 \
  --since 2026-01-01T00:00:00Z \
  --until 2026-03-10T23:59:59Z \
  --output /tmp/futon0-q1-affect.jsonl \
  --write

clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' \
  -M -m futon0.rhythm.envelope \
  --input-dir ~/code/storage/futon0/vitality/stack-hud \
  --output-dir /tmp/futon0-q1-envelope \
  --write

clojure -Sdeps '{:paths ["scripts"] :deps {org.clojure/data.json {:mvn/version "2.5.0"}}}' \
  -M -m futon0.rhythm.quarterly \
  --envelopes /tmp/futon0-q1-envelope/envelopes.jsonl \
  --affect /tmp/futon0-q1-affect.jsonl \
  --output-root /tmp/futon0-q1-quarterly \
  --write
```

## Voice typing bridge

- `opt/voice-typing-linux/voice` launches `enhanced-voice-typing.py`, a faster-whisper + VAD loop tuned for this stack. Pass `--layout dvorak` (or keep the default `qwerty`) and optional `--enter-key KEYWORD` to control how transcripts are mapped and when Enter is sent.
- The script prefers a per-user ydotool socket (`/run/user/$UID/ydotoold/socket`) and advertises that path via `YDOTOOL_SOCKET`. Make sure the `ydotoold` binary can access `/dev/uinput` (either join the `uinput` group or apply the udev rule in `docs/systemd/README.md`).
- Futon3’s Stack HUD exposes “Voice typing: Start/Stop” buttons that launch both `ydotoold` (using `my-chatgpt-shell-ydotoold-command`) and the voice client, so you can toggle dictation without touching a terminal. Output lands in the `*Stack Voice Typing*` buffer for debugging.
- When the HUD reports “Voice typing: ON | pid …” it means both `ydotoold` and the recognizer are live; if it shows “unconfigured” double‑check `my-chatgpt-shell-voice-command` or the udev permissions on `/dev/uinput`. The hot reload block above it works the same way for Emacs auto‑eval.
- TODO: Trace why toggling voice typing sometimes opens `*Tatami Context*` and log the initiating command so it can be suppressed.

## Elisp tests

Run the futon0 contrib ERT tests:
```bash
emacs -Q --batch \
  -L ~/code/futon0/contrib \
  -L ~/code/futon0/contrib/test \
  -l ~/code/futon0/contrib/test/stack-hud-test.el \
  -l ~/code/futon0/contrib/test/stack-doc-test.el \
  -l ~/code/futon0/contrib/test/voice-typing-test.el \
  --eval "(ert-run-tests-batch-and-exit t)"
```
