# tt-mirror parity rerun

Rerun on 2026-12-20 against the private `tt-mirror-emu-host` daemon after the
residual repairs through `1fb20a9d`. Paired
artifacts are in `~/storage/tt-mirror-emu/parity/` as
`NN-name-mirror.png` and `NN-name-tty.txt`; tty captures retain ANSI SGR.
`host-state.tsv` records a host-state readback taken before each scripted
capture; additional readbacks for corrected captures are quoted below. A
driver failure at step 11 was stopped and the affected steps were reset and
rerun rather than inferred from the image.

The parity host loads only the inert visual subset of Joe's `graph` Chemacs
profile: Vertico, Orderless, Marginalia, Consult, Corfu, cyberpunk theme,
line-number settings and faces, show-paren, hl-line, font lock, and the
separable mode-line face colors.  It deliberately omits server startup,
Straight installation/bootstrap, secrets, Agency and chat clients, CRDT and
other network packages, compilation-history persistence, Org exporters, and
configuration advice/timers which write files or create side windows.

| Step | Mirror result | Tty result | Verdict |
|---|---|---|---|
| 1 find-file completion | `uni` produced one structured candidate, `unicode.txt`, visible below the prompt; host readback was index 0, total 1. | Vertico candidates occupy ordinary tty rows and remain selectable. | same |
| 2 buffer/M-x/describe completion | Structured Vertico candidates, selection, counts and Marginalia annotations draw and track host movement. | Vertico/Orderless/Marginalia list and annotations draw. | same |
| 3 ordinary editing | Insertion, deletion, line/word motion, kill/yank, yank-pop and undo reached the host in order in bounded trials. | Same commands behave normally. | same |
| 4 region | Active region is visibly highlighted across lines; kill/yank work. | Region is highlighted with the terminal theme. | same |
| 5 isearch/query replace | Current match and lazy matches are visible and repeated `C-s` works. Query-replace single answers worked; a full `y/n/!` sweep was not independently driven. | Current/lazy highlights and query prompt are visible. | same for observed path; full sweep not driven |
| 6 scrolling | Page/line movement and beginning/end movement redraw correctly, but each page is a whole snapshot and visibly trails the tty. | Immediate local redisplay. | **worse** — routine scrolling has snapshot latency; `tt-mirror-host.el`, `tt-mirror--send`, sends the changed screen after host redisplay. |
| 7 long lines | Truncation, wrapping, visual-line movement and horizontal scrolling follow the host. Tty fringe/continuation indicators have no faithful graphical equivalent. | `$`, continuation and fringe-equivalent tty indicators remain stable. | **worse** — fringe bitmap indicators are reduced to row markers by `tt-mirror-host.el` row serialization. |
| 8 windows | Host split topology projects into real Android windows. One cursor is solid in the selected leaf and inactive mode lines differ; selection ordering is correct. | Same topology and selected-window cues. | same |
| 9 minibuffer | Cursor follows the host into and within the minibuffer, including above completion rows; local status is held in the mode-line and does not cover the host prompt. Password text is masked on Emacs 29 and omitted from `:input-region`. | Cursor and prompts behave normally. | same |
| 10 prefix feedback | Prefixes execute, but paused `C-x-` feedback is late or absent in captures. No which-key package is configured in Joe's active profile. | Prefix echo appears immediately. | **worse** — prefix feedback waits for host snapshot/echo serialization. |
| 11 help/special buffers | Basic Help, Dired, Messages and Org text/faces render. Org folding is represented. Magit section text renders, but graphical section/fringe cues are reduced. Dired RET and every Magit fold transition were not exhaustively driven. | All tested special buffers use their normal tty faces and indicators. | **worse** — usable text, reduced margins/fringes and overlay UI. |
| 12 faces | Resolved cyberpunk foreground/background, font-lock, bold, underline, hl-line, line numbers and selected mode-line faces draw. | The same faces draw in the tty palette. | same, subject to terminal palette differences |
| 13 non-ASCII | Accented Latin, CJK, box drawing and private-use/Nerd symbols draw with configured fallbacks and stable widths. Colour emoji remains a missing glyph. | CJK and box drawing align; emoji/private-use availability follows the terminal font. | **worse** — Android Emacs 31's sfnt backend cannot load the tested colour-emoji font. |
| 14 overlays/properties | Face spans, `display`, before/after strings and invisibility are represented in ordinary text cases. Composition/ligature fidelity was not independently driven. Images are absent. | Text properties work; images are also absent in this tmux baseline. | same for text properties; composition not driven |
| 15 2,000-character paste | Ten 200-character Android text injections produced exactly 2,000 `p` characters, in order; host remained responsive. | tmux paste-buffer is immediate and intact. | same result; mirror path is slower |
| 16 screen use | 165×37 frame, 35 body rows, no Emacs tool bar and no unused bottom strip. | Tty uses its whole pane. | same usable layout; Android system chrome remains outside Emacs |
| 17 touch | Tap selected the projected window and moved host point to line 11, column 32 (point 373). Drag and long-press were not driven. | Mosh/tty has no touch. | better for tap; extras not driven |
| 18 other | Reconnect status stays in the mode-line and persistent silence/disconnect state remains visible there without replacing host echo text. | Tty has no client-local status. | same host content; mirror adds explicit transport status |

## Latency

`parity-latency.py` timestamps adb injection and polls the host's acknowledged
snapshot sequence; acknowledgement follows terminal snapshot application.  It
also records the host's `tt-mirror-last-wire-size`.  Keys were sent at about
8/s into a 400-line font-locked Elisp buffer.  The 150 ms condition puts 75 ms
in the private input relay and 75 ms before the private host snapshot send;
this was necessary because emulator network shaping does not affect
`adb reverse`.

| Surface | n | Median | p90 | Max | Mean snapshot bytes/key |
|---|---:|---:|---:|---:|---:|
| Mirror, local forwarding | 50 | 141.5 ms | 297.4 ms | 351.0 ms | 152.1 |
| Mirror, shaped 150 ms | 50 | 260.0 ms | 456.2 ms | 527.3 ms | 348.2 |
| 135×24 tty pane | 50 | 21.9 ms | 30.5 ms | 70.4 ms | n/a |

Raw samples are in `~/storage/tt-mirror-emu/parity/latency.tsv`.  Snapshot
byte size rises in the shaped run because delayed acknowledgement causes more
updates to be sent as larger deltas/full refreshes.

## Gaps in ordinary-session order

1. Printable direct-key display latency is about 6.5 times the tty median locally and
   exceeds a quarter second at p90; scrolling and prefixes feel delayed too.
2. Prefix and scrolling feedback still waits for a host redisplay and snapshot.
3. Colour emoji is unavailable in Android Emacs 31's sfnt backend.
4. Bitmap fringe cues are reduced to textual row markers.
5. Composition/ligatures, drag, long-press, exhaustive Magit folding and the
   full query-replace answer sequence remain not driven.

The earlier completion, minibuffer cursor/status, theme, line-number, CJK,
screen-use, paste and tap-placement gaps are closed by the captures and
readbacks in this rerun. Granted line mode separately measured 21.7 ms median
at 150 ms shaped RTT. It is now on by default for eligible input regions; the
table above retains the earlier direct-key latency measurement for comparison.
