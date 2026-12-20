# tt-mirror parity discovery

> **Review note (claude-67, 2026-12-20).** Read this table with these
> corrections, found by checking the captures and rerunning parts by hand:
>
> - **Step 15 (paste) is not established.** The host did not hang on the
>   paste. Its backtrace showed `dired` looping on a directory named
>   `escribe-function`: in step 11 the harness sent `C-x`, `C-g`, `M-x`,
>   `describe-function`, the `C-g` and `M-x` did not take effect, and
>   `C-x d` ran. Paste is untested.
> - **Keys are lost.** `emu-key --no-tap C-x C-g M-x`, 15 attempts: the host's
>   `recent-keys` showed `C-g` missing in 4 and `M-x` missing in 1. Whether
>   adb injection or the mirror drops them is not yet known. Until that is
>   settled, any step driven by several modified keys may have run with a key
>   missing, and `parity-capture` does not check host state per step.
> - **Captures 01, 02, 05 and 09 do not show the state their rows describe**
>   (no minibuffer prompt or isearch is visible in them), so those rows rest
>   on the author's unrecorded trials. Step 1's finding is confirmed
>   separately: with `M-x desc` the host minibuffer was 11 rows tall and the
>   mirror drew one line, `1/51 M-x desc`, with no candidates.
> - **Step 12:** line numbers are on in the parity host and are absent from
>   every mirror capture; the row says they are visible.
> - **Step 4 (region) is confirmed** by its capture.

Run on 2026-12-20 against the private `tt-mirror-emu-host` daemon.  Paired
artifacts are in `~/storage/tt-mirror-emu/parity/` as
`NN-name-mirror.png` and `NN-name-tty.txt`; tty captures retain ANSI SGR.
The host mirror frame and tmux pane were both 135 columns by 24 rows.

The parity host loads only the inert visual subset of Joe's `graph` Chemacs
profile: Vertico, Orderless, Marginalia, Consult, Corfu, cyberpunk theme,
line-number settings and faces, show-paren, hl-line, font lock, and the
separable mode-line face colors.  It deliberately omits server startup,
Straight installation/bootstrap, secrets, Agency and chat clients, CRDT and
other network packages, compilation-history persistence, Org exporters, and
configuration advice/timers which write files or create side windows.

| Step | Mirror result | Tty result | Verdict |
|---|---|---|---|
| 1 find-file completion | Prompt and typed partial name draw, but the Vertico candidate list is absent; choosing the third candidate was not drivable because no candidate rows appeared. | Vertico candidates occupy ordinary tty rows and remain selectable. | **broken** — completion rows are not present in the serialized minibuffer picture; `tt-mirror-host.el`, `tt-mirror-snapshot`, serializes the minibuffer but not Vertico's completion window. |
| 2 buffer/M-x/describe completion | Prompts and typed text travel, but candidate annotations/list are missing. | Vertico/Orderless/Marginalia list and annotations draw. | **worse** — the most common completion workflow is blind for ambiguous input; same snapshot omission as step 1. |
| 3 ordinary editing | Insertion, deletion, line/word motion, kill/yank, yank-pop and undo reached the host in order in bounded trials. | Same commands behave normally. | same |
| 4 region | Active region is visibly highlighted across lines; kill/yank work. | Region is highlighted with the terminal theme. | same |
| 5 isearch/query replace | Current match and lazy matches are visible and repeated `C-s` works. Query-replace single answers worked; a full `y/n/!` sweep was not independently driven. | Current/lazy highlights and query prompt are visible. | same for observed path; full sweep not driven |
| 6 scrolling | Page/line movement and beginning/end movement redraw correctly, but each page is a whole snapshot and visibly trails the tty. | Immediate local redisplay. | **worse** — routine scrolling has snapshot latency; `tt-mirror-host.el`, `tt-mirror--send`, sends the changed screen after host redisplay. |
| 7 long lines | Truncation and wrapping work; horizontal motion works. Tty fringe/continuation indicators have no faithful graphical equivalent. Visual-line-mode was not separately driven after the paste failure. | `$`, continuation and fringe-equivalent tty indicators remain stable. | **worse** — fringe/margin indicators are reduced or absent in `tt-mirror-host.el` row serialization. |
| 8 windows | Host split topology projects into real Android windows. One cursor is solid in the selected leaf and inactive mode lines differ; selection ordering is correct. | Same topology and selected-window cues. | same |
| 9 minibuffer | Prompt text draws, but the block cursor remains in the main window rather than moving to the minibuffer. Immediately after reconnect, `tt-mirror: connected` can occupy the echo line until another host snapshot. | Cursor is in the active minibuffer and the host prompt is never replaced by a client-local connection message. | **broken** — confirmed both reported observations; `tt-mirror-native-frame.el`, `tt-mirror-native-apply-frame`, paints minibuffer contents without moving the frame cursor there, while `tt-mirror-terminal.el`, `tt-mirror--filter`, emits the local connected message. |
| 10 prefix feedback | Prefixes execute, but paused `C-x-` feedback is late or absent in captures. No which-key package is configured in Joe's active profile. | Prefix echo appears immediately. | **worse** — prefix feedback waits for host snapshot/echo serialization. |
| 11 help/special buffers | Basic Help, Dired, Messages and Org text/faces render. Org folding is represented. Magit section text renders, but graphical section/fringe cues are reduced. Dired RET and every Magit fold transition were not exhaustively driven. | All tested special buffers use their normal tty faces and indicators. | **worse** — usable text, reduced margins/fringes and overlay UI. |
| 12 faces | Font-lock foreground colors, bold, underline, hl-line, line numbers and selected mode line are visible. Cyberpunk background colors do not survive: Android projection buffers retain the local light background. | Cyberpunk foreground and background colors, mode-line faces and line-number faces all draw. | **broken** — theme background/foreground parity is lost; snapshot face spans carry named faces but the Android Emacs has no matching loaded theme, and frame/default background is not serialized. |
| 13 non-ASCII | Accented Latin draws. CJK, emoji, box drawing and powerline/private-use glyphs show missing-glyph boxes or wrong widths. | CJK and box drawing align in the tty; availability of emoji/private-use glyphs follows the terminal font. | **broken** — Android font fallback/width differs, visible in `13-non-ascii-mirror.png`. |
| 14 overlays/properties | Face spans, `display`, before/after strings and invisibility are represented in ordinary text cases. Composition/ligature fidelity was not independently driven. Images are absent. | Text properties work; images are also absent in this tmux baseline. | same for text properties; composition not driven |
| 15 2,000-character paste | The characters began arriving in order, then the private host stopped answering both mirror and `emacsclient` for more than 180 seconds. No final mirror capture could be refreshed. | tmux paste-buffer is immediate and intact in the baseline. | **broken** — ordinary large paste can wedge the host; the input arrives as thousands of Android key events through `phoneclient`, while tty paste is a bulk terminal write. |
| 16 screen use | 135×24 host cells. Android status bar and Emacs tool bar consume about 137 vertical pixels; large unused white areas occur when the host has little content. | Same 135×24 cells fill the tmux pane with no Android/tool-bar chrome. | **worse** — less physical screen is available despite equal character geometry. |
| 17 touch | A tap in another projected window selects that host window. A tap within the selected native projection does not reliably move the host point. Drag scrolling and long-press were not driven reliably through adb. | Mosh/tty has no touch. | better for cross-window selection; **broken extra** for point placement |
| 18 other | Android reconnect and snapshot state can leave a stale local message or cursor cue on an otherwise current picture. | Tty state is one host redisplay stream, so no client-local stale cue exists. | **worse** |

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

1. A 2,000-character paste can make the host unresponsive.
2. Vertico completion candidates and annotations are absent, making file,
   buffer, command and describe completion blind when input is ambiguous.
3. Printable-key display latency is about 6.5 times the tty median locally and
   exceeds a quarter second at p90; scrolling and prefixes feel delayed too.
4. The active minibuffer has no cursor and can retain the client-local
   connection message over the host prompt.
5. CJK, emoji, box drawing and private-use/powerline glyphs are missing or
   width-inaccurate.
6. Joe's dark theme background and several mode-line/fringe cues do not reach
   the Android projection.
7. Android/tool-bar chrome wastes screen area.
8. Touch can choose a window but cannot reliably place point within it.
9. Composition/ligatures, drag, long-press, exhaustive Magit folding and the
   full query-replace answer sequence remain not driven.
