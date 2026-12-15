# E-tt-mirror-review: findings from the 2026-12-14 review, as packets

Status: complete with Q14 recorded as a residual. Review of `contrib/teletype/tt-mirror.el` at 21b88e7c by a Fable
subagent (findings reproduced in private `emacs -Q` daemons; scripts were in
`/tmp/tt-review/`). Spot-checked by claude-29 against the code: port defaults,
no authentication, no error handling in tick/filter, no `BatchMode`,
`mouse-event-p` nil for `wheel-up` all confirmed. The full report follows the
packet list. Joe (2026-12-14): work through it later, as packets for Kimi or
similar.

## Decision gate after Q13 (2026-12-15)

All packets that fit the current phone2/futon0 authority are complete through
Q13. Three remaining edges deliberately need Joe rather than an inferred scope
expansion:

- **Q10a, completed:** Joe's continuation mandate approved the recommended
  implementation. `phoneclient` now owns an `emacsclient -t` child, P3's
  kill-terminal advice is gone, and the lifecycle gates pass; see its handoff
  record and progress entry below.
- **Q14, residual:** Joe deferred this on 2026-12-15 because phone1 is out of
  charge. Agreement with the two-monitor design is not claimed until phone1 is
  charged, both phones are present, and the cross-screen send/take-keyboard
  checks run on the real displays.
- **Q15, authorized:** Joe explicitly asked codex-24 to work on the Agency
  websocket transport. It is split below into a server relay contract and
  Emacs host/terminal adoption so the prior “server work, unsized” item has
  bounded gates.

Joe explicitly deferred Q14, and Q15 passed its implementation gates below.
The Excursion therefore closes with Q14 as a named residual rather than an
unqualified claim about the unavailable two-phone display arrangement.

## INSTANTIATE: recorded handoffs

Handoff: Q15a-agency-mirror-relay
Spec: Add a bounded, authenticated tt-mirror relay to Agency's existing
`/agency/ws` connection lifecycle, routing typed mirror frames only between one
host and joined terminals without entering social dispatch or evidence logs.
Acceptance: Pre-join traffic is rejected; wrong tokens and duplicate hosts are
rejected; joined peers exchange bounded snapshot/control/input frames; close
removes the room; existing WS tests pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q15a
Bell-back: futon3c commits 55a970ba and ac95d3f32 implement the relay and peer
lifecycle. Verdict: accepted at the Q15 gate: protocol + relay ran 48 tests / 150
assertions with no failures or errors; clj-kondo reported no errors (one existing
unused-require warning). The broader WS baseline still has two pre-existing
durable-evidence-store setup errors, so agreement is claimed for the isolated
mirror/protocol contract, not for that unrelated fixture configuration.

Handoff: Q15b-agency-mirror-client
Spec: Add replaceable Agency websocket transports to the split tt-mirror host
and terminal packages while retaining TCP/SSH as the default and preserving
P1-P13/D1 semantics.
Acceptance: Two private Emacs daemons mirror and type through a private Agency
relay; reconnect, exact acks, roles, C-g and cleanup hold; existing tt-mirror
and Agency gates pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q15b
Bell-back: futon0 commit 7b9f0a07 implements the two bridges and adoption.
Verdict: accepted at the Q15 gate: the private Agency end-to-end test passed 6/6,
relay 196/196, mirror 7/7 and phoneclient 9/9; check-parens, byte compilation,
Python compilation and diff checks passed. The transport reductions are declared
in README-teletype.md: bytes and per-WebSocket order are preserved, chunk and
cross-channel order are not, and confidentiality requires a trusted Agency over
loopback ws or authenticated wss.

Handoff: Q10a-emacsclient-tty-adoption
Spec: Have phoneclient start `emacsclient -t` on its owned pty slave, track the
ordinary client frame without selecting it, and remove P3's host-wide
kill-terminal interception while preserving lifecycle cleanup.
Acceptance: The frame has a real client owner; C-x C-c detaches terminals but
leaves the daemon alive; start/stop, rollback, busy C-g, parent death and all
prior gates pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q10a
Bell-back: f99cf7a2 implemented Q10a. Verdict: accepted after the pre-change
ordinary-client and no-advice assertions failed, the first integration run
exposed and fixed client-close notification, selected-frame restoration and
asynchronous rollback sampling, and the final gates passed relay 196/196,
mirror 7/7, phoneclient 9/9, check-parens on all three Elisp files,
warning-free byte compilation and Python compilation. Reviewer continuity
exception: codex-24 is completing Joe's transferred Excursion after claude-29
exhausted usage. The implementation commit carries
`Mission: E-tt-mirror-review`.

Handoff: Q11-split-host-terminal-packages
Spec: Give host and phone independent packages, keep the old name as a
compatibility loader, and make all host resources belong to a reversible minor
mode.
Acceptance: Each package lacks the other side's entry points, disabling host
mode tears down resources, compatibility and all prior gates pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q11
Bell-back: d4f23172 implemented Q11. Verdict: accepted after the split checks
were absent/failing on the prior tree and post-fix gates passed relay 196/196,
mirror 7/7, phoneclient 9/9, check-parens and warning-free compilation of all
three Elisp entry files. Reviewer continuity exception: codex-24 is completing
Joe's transferred Excursion after claude-29 exhausted usage. The commit carries
`Mission: E-tt-mirror-review`.

Handoff: Q13-single-keyboard-viewers
Spec: Let several authenticated terminals view snapshots while phoneclient
accepts KEY/SIZE from exactly one leased client id; requests require an explicit
host grant.
Acceptance: A viewer receives pictures but cannot type or resize, requesting
does not transfer control, granting does, and all prior gates pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q13
Bell-back: 3f3734bd implemented Q13. Verdict: accepted after all four pre-fix
checks failed and post-fix gates passed relay 192/192, mirror 7/7,
phoneclient 9/9, check-parens, warning-free byte compilation and Python
compilation. Reviewer continuity exception: codex-24 is completing Joe's
transferred Excursion after claude-29 exhausted usage. The commit carries
`Mission: E-tt-mirror-review`.

Handoff: Q12-snapshot-recording-replay
Spec: Explicitly record display-sanitized full snapshots in private files and
replay them through the ordinary terminal renderer, without tokens or hidden
password text.
Acceptance: A masked-password recording has mode 600, contains stars but not
plaintext, replays its final picture, and all prior gates pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q12
Bell-back: 7f1064c0 implemented Q12. Verdict: accepted after the pre-fix check
failed and post-fix gates passed relay 188/188, mirror 7/7, phoneclient 9/9,
check-parens and warning-free byte compilation. Reviewer continuity exception:
codex-24 is completing Joe's transferred Excursion after claude-29 exhausted
usage. The commit carries `Mission: E-tt-mirror-review`.

Handoff: Q10-emacsclient-tty-discovery
Spec: In a private daemon, attach `emacsclient -t` to a helper-owned pty slave;
check its frame ownership, C-x C-c lifecycle and concurrent selected-frame
behavior without changing tt-mirror production code.
Acceptance: Record observed commands/results, integration risks and a clear
recommendation.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q10
Bell-back: recorded in this file. Verdict: accepted as discovery; no production
files or live daemon changed. Reviewer continuity exception: codex-24 is
completing Joe's transferred Excursion after claude-29 exhausted usage.

Handoff: Q9-touch-to-tty-mouse
Spec: Translate phone taps at mirror-window cells into xterm SGR mouse bytes
on phoneclient's authenticated input path, without changing desk terminals.
Acceptance: Encoding is exact, a tap moves point in the private mirror frame,
tracking is terminal-local and cleaned up, and all prior gates pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q9
Bell-back: c21ff083 implemented Q9. Verdict: accepted after all three pre-fix
checks failed and the post-fix gates passed relay 187/187, mirror 7/7,
phoneclient 9/9, check-parens and warning-free byte compilation. Reviewer
continuity exception: codex-24 is completing Joe's transferred Excursion after
claude-29 exhausted usage. The commit carries `Mission: E-tt-mirror-review`.

Handoff: Q7-terminal-line-mode
Spec: Edit an advertised single-line prompt locally on the terminal; hand the
whole line to the host after idle or on RET, retain it until exact ack, and let
an external host revision win before handover.
Acceptance: Insertion/motion/deletion/yank/undo repaint locally without early
host input, idle and RET use numbered tty input, conflicts reconcile, and all
prior gates pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q7
Bell-back: 1095a8b5 implemented Q7. Verdict: accepted after all four pre-fix
line-mode checks failed and the post-fix gates passed relay 183/183, mirror
7/7, phoneclient 9/9, check-parens and warning-free byte compilation. Host
handover deletes backward from input end, preserving the host kill ring.
Reviewer continuity exception: codex-24 is completing Joe's transferred
Excursion after claude-29 exhausted usage. The commit carries
`Mission: E-tt-mirror-review`.

Handoff: Q6-host-prompt-regions
Spec: Describe the selected editable agent-chat, comint or minibuffer input in
snapshots, with authoritative bounds, text, relative point and revision; never
advertise a password or read-only input.
Acceptance: All three prompt families have an exact descriptor on the wire,
password minibuffers have none, and all prior gates pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q6
Bell-back: d9859dea implemented Q6. Verdict: accepted after the pre-fix relay
failed both initial descriptor checks and the post-fix gates passed relay
178/178, mirror 7/7, phoneclient 9/9, check-parens and warning-free byte
compilation. Reviewer continuity exception: codex-24 is completing Joe's
transferred Excursion after claude-29 exhausted usage. The commit carries
`Mission: E-tt-mirror-review`.

Handoff: Q5-acknowledged-row-deltas
Spec: Send row-level deltas only against the last snapshot that terminal
explicitly acknowledged; reconstruct a full picture before rendering and
request a full resync when the base is absent or stale.
Acceptance: A one-row edit is smaller than its full snapshot and reconstructs
exactly, a wrong base requests a full snapshot, and all prior gates pass.
Worker: codex-24
Job: codex-24-takeover-2026-12-15/Q5
Bell-back: 3fd26add implemented Q5. Verdict: accepted after the pre-fix relay
failed both new checks and the post-fix gates passed relay 173/173, mirror 7/7,
phoneclient 9/9, check-parens and warning-free byte compilation. Reviewer
continuity exception: Joe transferred the Excursion after claude-29 exhausted
usage, so codex-24 inspected the final diff and re-ran every gate. The commit
carries `Mission: E-tt-mirror-review`.

Handoff: P12-terminal-connection-UX
Spec: Queue keys while the terminal is connecting; make connection and input
ownership visible; make the public input-mode command target `*tt-mirror*`.
Acceptance: Delayed-host input arrives in order without local echo, inactive
input is visibly marked without changing geometry, and all prior gates pass.
Worker: codex-24
Job: invoke-1797290254278-55280-e70d21a8
Bell-back: 8f33bfd0 implemented P12; 6d23f2f5 is the review fix (free private
test port, explicit overflow gate, and one-window phone startup). Verdict:
accepted after relay 148/148, mirror 7/7, phoneclient 9/9, check-parens and
warning-free byte compilation. Reviewer continuity exception: claude-29 ran
out of usage after dispatch, so codex-24 re-ran the gates and fixed findings;
Joe explicitly transferred the Excursion to codex-24. The review-fix commit
carries `Mission: E-tt-mirror-review`; the already-returned worker commit
predates that requirement and is recorded here rather than rewritten.

## Packets

One behaviour each. Every packet: add a check to `test-relay.sh` that fails on
the bad case before the fix, run `test-relay.sh` and `test-mirror.sh`, and
`futon4/dev/check-parens.el` on `tt-mirror.el`. The host side runs in
emacs-graph, so reload there only after review.

| # | Finding | Change | Acceptance check |
|---|---------|--------|------------------|
| P1 | H2 | Shared secret: host writes a random token (mode 600) at start; the first line from a client must be `(:hello TOKEN)`, anything else is closed; terminal fetches the token over ssh | the review's `curl` POST types nothing; a client with the token works |
| P2 | H1 | No blocking send from the timer: one pending snapshot per client (latest wins), drop a client whose socket is not draining; heartbeat so stale clients go in seconds | a client that never reads does not stop a second client's keys from running |
| P3 | M4 | `C-x C-c` in the mirrored frame detaches instead of offering to kill the daemon; accepted connections no-query | `C-x C-c` from the terminal leaves the host alive |
| P4 | M5 | `condition-case` round the tick (stop the timer after N failures), shape checks in the host filter, store `partial` before dispatch, guard the terminal filter; fix the `tt-mirror--wrap` infinite loop | `(:key [1 2])` and a malformed line are ignored and later keys still work; `(tt-mirror--wrap "日本語" 2)` returns |
| P5 | M6, low | One default port (7097) everywhere; `tt-mirror-start` reads it interactively; ssh with `BatchMode=yes` | interactive start and host-start agree |
| P6 | M2 | Per-connection key numbers; ack advanced from `post-command-hook` in the mirror frame; `:self-insert` nil mid key sequence; don't send unreadable events (`wheel-up`) | `C-x` then `b` is not echoed as text; a second connection does not stop the first one's echo |
| P7 | H4 (password) | Apply `display` properties when building rows | a `read-passwd` prompt shows no plaintext in `*tt-mirror*` or on the wire |
| P8 | H4 (invisible) | Skip `invisible` text when building rows | a folded outline keeps the mirror at the frame's height |
| P9 | low | Header and tab lines drawn | a window with a header line keeps its rows aligned |
| D1 | H3, M1, M3 | **Discovery first, no code:** can a small helper own the pty master (copy keys in, drain frame output) so delivery needs no `select-frame` in a filter, `C-g` reaches a busy host, and the pty cannot fill? Write up the design and risks; implementation is a separate packet after review | a design note |

Order: P1, P2, P3, P4, P5, then P6, D1, P7, P8, P9.

**Progress (claude-29 reviewing codex-24).**
- Q11 done: d4f23172. `tt-mirror-host.el` owns snapshots, server, pty helper and
  their reversible global minor mode; `tt-mirror-terminal.el` owns rendering,
  transport and phone UX, with only the small shared protocol helpers copied.
  Loading either leaves the other side's entry points undefined. The old
  `tt-mirror.el` is a compatibility loader. Disabling host mode runs the same
  complete detach/frame/helper cleanup as explicit stop. After: relay 196/196,
  mirror 7/7, phoneclient 9/9; all three files pass parens and compilation.
- Q13 done: 3f3734bd. The first client id gets the keyboard lease; all clients
  still receive snapshots, but phoneclient itself rejects KEY and SIZE from a
  viewer. `tt-mirror-request-keyboard` records a request and
  `tt-mirror-grant-keyboard` is the explicit host consent edge; transfer purges
  queued bytes from the former owner. A disconnected owner is not silently
  replaced. All four initial checks failed on 8752b5cd. After: relay 192/192,
  mirror 7/7, phoneclient 9/9; parens and both compilations clean.
- Q12 done: 7f1064c0. Explicit `tt-mirror-record-start` writes changed full
  display-sanitized snapshots and relative timings to a mode-600 file under
  `~/storage/tt-mirror-recordings`; stop-serving ends an active recording.
  `tt-mirror-replay` uses the ordinary renderer immediately or at recorded
  intervals. The acceptance recording contained P7's stars and final picture,
  but not `hunter2`. Before Q12 the check failed. After: relay 188/188, mirror
  7/7, phoneclient 9/9; parens and compilation clean.
- Q10 done (discovery below): `emacsclient -t` successfully used a pty slave
  whose master was continuously drained by the prototype helper. The frame had
  a non-nil client process; C-x C-c removed only it and its client while the
  daemon stayed alive. Client-frame creation did not change the selected frame
  inside a concurrent waiting eval. Recommendation: adopt it in a separate
  lifecycle packet, then remove P3's kill-terminal interception after the
  existing C-x C-c/busy-C-g/parent-death gates pass unchanged.
- Q10a done (f99cf7a2): `phoneclient` starts and owns an
  `emacsclient -t` child on its pty slave. Host startup is a timer transaction
  so nested startup also works from `emacsclient --eval`; it restores the
  previously selected frame after discovering the client-owned tty frame.
  Natural client-frame deletion stops serving early enough to send `:bye`, and
  P3's `save-buffers-kill-terminal` advice is removed. Before the change the
  ordinary-client and no-advice checks failed. After: relay 196/196, mirror
  7/7, phoneclient 9/9; check-parens, warning-free byte compilation and Python
  compilation clean.
- Q9 done: c21ff083. Mouse buttons 1--3, vertical wheel events and touchscreen
  taps become xterm SGR bytes at the mirror window's cell and use the same
  authenticated numbered phoneclient input path as keys. `xt-mouse` decoding
  is installed only in the private mirror tty's terminal-local input map and
  removed before that frame dies; desk ttys are untouched. All three initial
  checks failed on 1ad3063d. After: relay 187/187, mirror 7/7, phoneclient 9/9;
  parens and compilation clean.
- Q7 done: 1095a8b5. On an advertised single-line prompt the terminal edits a
  local copy with insert, DEL, character/word/line motion, yank and undo. After
  0.6 seconds idle, or immediately on RET, it sends C-e, one DEL per old input
  character, the replacement and optional RET through the numbered phoneclient
  path; the local picture stays until the final exact ack. An external host
  revision cancels an uncommitted edit, and multiline inputs retain ordinary
  per-key mirroring. All four initial checks failed on 1839cbeb. After: relay
  183/183, mirror 7/7, phoneclient 9/9; parens and compilation clean.
- Q6 done: d9859dea. The selected writable prompt advertises exact host bounds,
  underlying text, relative point and a SHA-1 content revision. Agent-chat uses
  `agent-chat--input-start`, live comint uses its process mark, and an active
  minibuffer starts after `minibuffer-prompt-end`; read-only and password
  minibuffers advertise nothing. The descriptor travels on the selected window
  or top-level minibuffer snapshot. Before Q6 both initial checks failed.
  After: relay 178/178, mirror 7/7, phoneclient 9/9; parens and compilation clean.
- Q5 done: 3fd26add. A client gets a compact delta only from the full snapshot
  it explicitly acknowledged; same-height row lists carry tagged indexed
  changes, while structural row changes carry the complete list. The terminal
  validates the base sequence, rebuilds a full snapshot before rendering and
  requests a full resync rather than acknowledging a stale delta.
  The pre-fix relay failed both reconstruction/resync checks. After: relay
  173/173, mirror 7/7, phoneclient 9/9; parens and compilation clean.
- Q8 done (advanced after Q4 per Q1): 7d3dbf61. Each snapshot advertises
  DEL, C-b/C-f plus arrows, C-a/C-e and M-b/M-f only when the current host
  binding resolves to its known editing primitive (and deletion is writable).
  The terminal replays those operations with pending inserts and reconciles by
  the existing exact per-connection ack; unknown/remapped keys retain the hold.
  On 8a20f4b3 the probe returned `(nil nil 1)` (no map, no prediction, hold
  raised). After, a stalled-host DEL + left + `X` displays `abXc` immediately
  and confirmation replaces all guesses. Relay 170/170, mirror 7/7,
  phoneclient 9/9; parens and compilation clean.
- Q4 done: 3948986e. Each visual row now prepends the string-valued buffer or
  character `line-prefix` (non-continuation) or `wrap-prefix` (continuation),
  retaining faces and adding its display width to the cursor column;
  `vertical-motion` still supplies the host's exact row boundary. Before Q4
  both prefixes/faces were absent and the cursor was two columns short. After:
  relay 167/167, mirror 7/7, phoneclient 9/9; parens and compilation clean.
- Q3 done: b83cb879. Row construction now composes text-property faces,
  overlay faces whose optional `window` matches the host window, and the active
  region using the captured window point (not the row walk's moving buffer
  point). Tests pin isearch/hl-line spans, region bounds and two views of one
  buffer with a window-restricted overlay; the pre-Q3 row had no overlay faces.
  The repeatedly flaky tmux host-start check was also made prompt/completion
  driven and given a free port. Relay 164/164, mirror 7/7, phoneclient 9/9;
  parens and compilation clean.
- Q17 done: b39443b3. While serving, frame-scoped `browse-url` advice sends a
  bounded `(:browse URL)` line only to authenticated terminals when
  `last-event-frame` is the mirror; desk calls invoke the original unchanged.
  The terminal leaves its process filter before calling configurable
  `tt-mirror-browse-url-function` (ordinary `browse-url` by default,
  `eww-browse-url` if desired), validates the control shape, and the host
  removes its advice on stop. On 9ae26f8c the advice/handoff/desk-wrapper
  checks failed; malformed control was already harmless. After: relay
  161/161, mirror 7/7, phoneclient 9/9; parens and compilation clean.
- Q16 done: 840ce101. The catch-all host keymap remains buffer-local; a
  temporary global C-] navigation command selects the most recent phone-local
  window/buffer and returns to the existing mirror window without replacing a
  side-by-side layout. In a minibuffer it invokes the binding C-] had before
  mirroring, and the navigation mode is removed on quit. The command consults
  the selected window rather than `current-buffer`, because an operator call
  through `emacsclient --eval` runs in `" *server*"`. All five navigation
  checks failed on 88ab5d62. The pre-fix run also found the relay's main
  PID-derived port could collide; all private daemon ports now come from the
  OS. After: relay 156/156, mirror 7/7, phoneclient 9/9; parens and compilation
  clean.
- Q16 follow-up observed live on phone2, 2026-12-15. The phone frame had two
  local windows, `*eww*` above `*tt-mirror*`, while the hidden Zone mirror
  frame had only `*codex-repl:codex-24*`. With the mirror window selected,
  `C-x 1` correctly travelled to Zone and reported "No other windows to
  delete"; it could not remove phone2's local `*eww*` window. Joe set the
  general rule: window/frame operations and explicitly phone-local processes
  such as `eww` belong to a local carve-out even while the mirror owns ordinary
  input. This is narrower than making `C-x` or `M-x` local: host editing,
  buffer switching and REPL commands must continue to Zone. A follow-up packet
  should define an explicit command allowlist, keep its minibuffer interactions
  local, and test that carved-out commands emit no host input while ordinary
  commands still do. Live repair selected phone2's `*tt-mirror*` window and
  deleted its other local window; no production code changed.
- Q16 window-layout carve-out implemented 2026-12-15. `C-x 0/1/2/3` now bind
  explicitly in the mirror input map to phone-local delete/split commands, so
  they cannot enter the host byte stream. The gate checks all four bindings and
  proves `C-x 1` removes a companion phone window while leaving the numbered
  host-key count unchanged. Relay: 198/198; terminal byte compilation,
  check-parens and diff checks pass. Process-oriented `M-x` routing remains a
  separate follow-up because it needs command selection and its minibuffer to
  stay local, not a blanket local `M-x`.
- Q7 live repair, 2026-12-15. Once the current host was deployed, Joe observed
  every local line edit underlined and words multiplying after an idle pause.
  Two defects composed: `tt-mirror--line-edit-refresh` styled authoritative
  local text with the late-prediction underline, and a key arriving while the
  prior handover awaited acknowledgement could replace its state from a stale
  snapshot and flush against the wrong base. Local line text is now unadorned;
  while a handover is pending, keys take the ordinary exact numbered path until
  its ack arrives. Tests pin both properties. Relay: 199/199; terminal byte
  compilation, check-parens and diff checks pass.
- Q7 containment, same live session. The first repair was insufficient: Joe's
  next input arrived as `not baa noto al.` and he reported the whole line was
  corrupted. Expected was ordinary unmultipled prose; observed was reordered
  and duplicated characters. Line replacement is therefore experimental and
  disabled by default behind `tt-mirror-line-mode-enabled`; exact numbered
  per-key delivery remains available. Its focused tests opt in explicitly.
  Re-enable only after a deterministic delayed-ack reproducer proves insertion,
  deletion, idle handover and continued typing preserve the exact source text.
- Q2 done: e76cd2df. The minibuffer snapshot compositor now inserts
  string-valued overlay `before-string`/`after-string` affixes at their buffer
  boundaries, retains their faces and embedded candidate-row newlines, honors
  an overlay's `window` restriction, and maps point after a before-string but
  before an after-string. Three deterministic acceptance checks (both affix
  directions/faces, cursor boundary, multiline terminal rows) all failed on
  a2108d4e before the change. After: relay 151/151, mirror 7/7, phoneclient
  9/9; parens and byte compilation clean. Buffer overlay faces remain Q3.
- Q1 done (codex-24 takeover discovery, phone2 and the deployed 09be376f
  terminal, 2026-12-14): local insert + forced redisplay was 0.51 ms median;
  a mirrored printable prediction was visible after 5.32 ms; confirmed host
  output arrived after 236 ms. The snapshot round trip itself was 230 ms
  median, while the host spent 0.33 ms building a snapshot and 5.45 ms from
  post-command to its scheduled send; terminal rendering was 6.50 ms median.
  Thus network latency dominates for interactive keys; Q5 row deltas will
  save bytes but not the ordinary key delay at today's roughly 0.55 KB
  snapshots. Prefer Q8 prediction and then Q6/Q7 line mode after the already
  agreed Q2/Q16/Q17 sequence. Full method and distributions are below.
- P12 done: 8f33bfd0 (connecting/connected messages; up to 256 typed events
  retained without prediction until both channels are ready; input-off header
  and dim face without changing advertised geometry; the public mode command
  always targets `*tt-mirror*`). Takeover review by codex-24 first found the
  delayed-host acceptance check could collide at `PORT+7`; 6d23f2f5 uses an
  OS-selected private port, pins the documented reject-newest overflow policy,
  and replaces the current phone window instead of allowing `pop-to-buffer` to
  split its frame (observed by claude-29 on phone2). Relay 148/148, mirror 7/7,
  phoneclient 9/9; parens and byte compilation clean. Not deployed because the
  live 7097 mirror still had a connected terminal at handoff.
- P1 done: 8de17d71, review fix e352da0a (token fetch no longer blocks on ssh).
- P10 done: 09be376f (line-number gutter: width = line-number-display-width
  + 2, per-row numbers for absolute/relative/visual, blank on continuation
  rows, line-number faces; cursor column includes the gutter). Reviewed on
  a private 53-column host with six 72-column lines and numbers on: terminal
  rows equal the host's vertical-motion rows (48 chars + `\`) after a
  4-column gutter, continuation gutters blank, cursor at host column 60 shown
  at terminal column 16 of row 5 (12 + 4). Cost: at the end of a 7 MB
  buffer a snapshot takes about 9 ms with numbers on, 1 ms off. claude-29
  tried counting lines from the window's first row instead of per row; it
  measured slower (about 20 ms), so it was not kept. No changes.
- P11 done: 46f69915 (live findings 3 and 4: suspend-frame/suspend-tty
  advised while serving, so C-z in the mirror frame shows a message;
  control keys with no tty byte go as xterm modifyOtherKeys
  `ESC [27;MOD;CODE~`, Hyper/Super/Alt keep `C-x @`). Reviewed on a private
  host: C-x then C-- from a terminal ran text-scale-adjust (the host's
  recent keys show the decoded bytes) with no "@c-" inserted; C-/ ran undo;
  C-z left phoneclient and the client connected with the message shown; no
  advice left after stop. Three scripts pass. Known limit: a Hyper/Super/Alt
  key after a prefix key still fails, as before.
- D1e done: f68952f7 (hello timeouts on both sockets; staged host-start
  with rollback naming the failed stage; phoneclient exits on stdin EOF or
  parent death and removes sockets, acks and token; control socket is SIZE
  only; `tt-mirror-cache-directory`, tests use temp dirs; M1 check has its
  own daemon). Reviewed on a private host: after SIGKILL of the host Emacs
  no phoneclient and no files remained; five starts with a missing helper
  each failed "at phoneclient executable" and left pts, frames, processes
  and files unchanged; all three scripts passed with ~/.cache/tt-mirror
  unchanged. claude-29 then removed 296 stale test files from it (299 less the live 7097.*). D1
  complete.
- D1d done: 285af8f0 (the host filter ignores (:key ...), never selects a
  frame, writes no keys; a lost input channel drops both channels and
  reconnects; D1c's after-command resync and the global
  `multiple-terminals-merge-keyboards` override removed, so phone and desk
  prompts stay separate). Reviewed: no select-frame/select-window/key write
  in `tt-mirror--host-line`; a raw authenticated (:key 112) typed nothing
  while direct input typed "ok". Review commit: live finding (1) ported
  (`tt-mirror--new-client-id`, pure Elisp, with a check that fails if it
  calls a program). test-relay 122: one run failed the tmux host-start check
  and the M1 check together again (load ~16), two reruns passed; the pair
  shares daemon L, so the M1 failure follows the first. To fix in D1e.
- Live findings, 2026-12-14 evening (deployed from pinned copies under
  ~/storage/tt-mirror-deploy/, not the working checkout, after a version skew
  between loaded Lisp and the checkout's phoneclient broke a restart):
  (1) D1c makes the terminal's client id with `tt-mirror--new-token`, i.e.
  `openssl`, which Android Emacs cannot find; the error escaped after the
  connection was open, so every retry left an open connection with no hello
  on both sides. Hotfixed in ea78c858-cid with a pure-Elisp
  `tt-mirror--new-client-id`; to be ported to main after D1d. (2) The host
  never drops a connection that sends no hello: needs a hello timeout.
  (3) C-z typed on the phone suspends the mirror's tty frame, which closes
  phoneclient's pty and ends mirroring; needs the P3 treatment. (4) C--,
  C-/, C-2 are encoded as `C-x @ c`, which fails after a prefix key (`C-x
  C--` inserted "@c-"); use xterm modifyOtherKeys (`ESC [27;5;45~`).
  (5) The test scripts leave hundreds of token/socket/acks files in
  ~/.cache/tt-mirror; tests should use a private directory.
- D1c done: 0ca79381 (snapshot hello carries a random client id; the
  terminal sends KEY n hex and SIZE over phoneclient's input socket, through
  a second ssh forward to the Unix socket; the host advances :acked from
  PORT.acks; Lisp key path kept as fallback, reported once). Reviewed on a
  private host: typing "hello" sent no (:key ...) lines to the host filter
  and was acked 5; after killing the input channel "XY" arrived by the
  Lisp path with one message. No changes kept. Two concerns passed to D1d:
  (a) `tt-mirror--after-command` puts `(current-buffer)` into the mirror's
  window whenever `last-event-frame` is the mirror, so a phone command that
  leaves a desk frame selected could put the desk's buffer there; guarding
  it on the selected frame broke three fallback checks (the test daemon
  runs direct-pty commands with another frame selected), so it is left for
  D1d, which removes the Lisp key path this resync exists for; (b) serving
  sets `multiple-terminals-merge-keyboards` to t globally, so phone keys can
  reach a prompt left open at the desk.
- D1c dispatched. Checked first by claude-29: phone2's OpenSSH (10.6p2)
  forwards a local TCP port to a mode-600 Unix socket on Zone
  (`ssh -L 7399:/tmp/....sock zone`); bytes went both ways. This was the
  untested assumption in the D1 note's wire shape.
- D1b done: 8cca1d17 (phoneclient's mode-600 `PORT.input.sock`: HELLO
  token+client id first, token checked with `hmac.compare_digest`, numbered
  keys strictly increasing, per-client 32 KiB and global 64 KiB queue
  limits, `PORT.acks` rewritten atomically after each key's bytes reach the
  master; new `test-phoneclient.sh`, 5 checks, 0/5 before). Review fix in the
  next commit: the acks file was fsynced per key, about 2 ms each on Zone
  and more under disk load, stalling the drain through a paste; the rename
  alone makes it atomic. One test-relay run at load ~9 failed the tmux
  host-start check and the M1 check's 25 s bound together; two reruns passed.
- D1a done: code in ef99d8ec + 8c3af4ba (`phoneclient` owns and drains the
  pty; keys and SIZE go over a mode-600 control socket; old `sleep` pty
  removed). Note: ef99d8ec was claude-29's queue-table commit, made with
  `git commit -a` while codex-24 was mid-packet, so it swept codex-24's
  uncommitted tt-mirror.el/README edits into origin before `phoneclient`
  itself existed; main was broken on origin until 8c3af4ba. Lesson: never
  `commit -a` in a checkout where a dispatched agent is working. Reviewed:
  60,000-redisplay M1 workload at 250x80 completes `(59999 t)` through
  `tt-mirror-host-start`; socket 600 in a 700 directory; no phoneclient
  left after stop. Review fix in the next commit: the control connection had
  no sentinel, so when phoneclient closed it (key-queue overflow, e.g. a big
  paste) keys would be dropped silently while snapshots continued; now the
  host stops mirroring with a message.
- D1 approved by Joe (2026-12-14), all five packets; the helper is to be
  called `phoneclient`, after emacsclient. D1a dispatched.
- P9 done: fac5e9e0 (tab lines, header lines and mode-line presence drawn
  per window; cursor offset by the top rows). Reviewed with side-by-side
  windows in a private host, left with header-line-format "HDR", right with
  tab-line-mode and mode-line-format nil: the mirror showed HDR + 11 rows +
  mode line on the left and the tab line + 12 rows on the right, matching
  the host's window-body-height (11, 12); snapshots did not change the
  desk's selected frame and took 0.7 ms. No changes needed. With P9 all
  nine review packets are done; D1a and the extensions wait for Joe.
- P8 done: 68f22383 (invisible text skipped, overlays included; one "..."
  per folded run; no newline in any row). Reviewed with an outline-mode fold
  (overlays) in a private host: 13 mirror lines folded, unfolded and refolded,
  no body text, heading "* A...". Review fix in the next commit: the walker
  stepped one character at a time, so a 540 KB folded section cost 0.42 s per
  snapshot inside emacs-graph; it now jumps between `invisible`/`display`
  boundaries (0.01 s). Plain runs no longer take the face of their first
  character's overlay, which with whole-run steps would have painted e.g. a
  region face over a whole line.
- P7 done: 7c7d911e (string `display` properties replace the text they
  cover in buffer rows and the minibuffer row; cursor columns follow). Review
  fix in the next commit: the host still reported `:self-insert t` at a
  read-passwd prompt, so with a slow host the phone's local echo drew
  "hunter2" in `*tt-mirror*` until the snapshot replaced it (seen by
  SIGSTOPping a private host). Now no local echo under `read-passwd-mode` or
  next to a `display` string at point.
- D1 done (design note only): 3bc47aec, `holes/D1-tt-mirror-pty-helper.md`.
  Recommends a helper process that owns and drains the pty, in five packets
  D1a-D1e. Reviewed by rerunning its experiments: the 60,000-redisplay M1
  workload hangs in `wait_woken` with Emacs owning the pty and finishes
  `(59999 t)` with the helper draining it; a C-g experiment of claude-29's
  own (`M-: (while t)` typed through the helper, then byte 07) interrupted
  the busy daemon. Waiting for Joe's decision before D1a. Side finding: a
  daemon stuck this way also ignores SIGTERM (its shutdown writes to the
  same full pty), so cleanup needs SIGKILL.
- P6 done: 1c5fdf7f (keys numbered per connection; ack from post-command-hook
  in the mirror frame; :self-insert nil while this-command-keys-vector is
  non-empty; unreadable events not sent). Reviewed with a raw client: after
  C-x alone acked 0 and :self-insert nil; an undefined C-c C-q still acked;
  a second client joining left the first one's acks advancing.
- P5 done: 035da1a0 (default port 7097 everywhere; tunnel ssh BatchMode,
  one failure message per streak). Reviewed: no 7099 left in the file or README.
- P4 done: 8305a483, review fix in the next commit (after 20 failed ticks in
  a row the host now stops mirroring with (:bye) rather than only cancelling
  the timer, which left terminals frozen while their keys still ran).
  Reviewed by sending (:key [1 2]), a broken line, bad sizes, then "ok" in
  one write: P3 lost the "ok" and its wrap of "日本語x" at width 2 hung; P4
  typed "ok" and wrapped at widths 1-4.
- P3 done: f5922728 (C-x C-c in the mirror frame stops mirroring; reviewed by
  sending C-x C-c then "yes" from a client: the P2 host died, the P3 host
  lived and removed its advice).
- P2 done: 6d80f9c3, review fix in the next commit (snapshots may overtake an
  unanswered heartbeat). Neither codex-24 nor claude-29 could reproduce H1's
  stall directly: at 120x30 with 20 snapshots/s, a never-reading client did
  not block the old code within 60 s (socket buffers absorb it). At 250x80 the
  host hung with *one healthy* client on both old and new code, in
  `wait_woken`, which is M1 (the pty filling), not H1. So the review's H1
  reproduction may have been M1. P2's guarantee rests on its construction (at
  most one snapshot in flight per client) and on its eviction check. Input
  for D1: reproduce with `/tmp/tt-handoff/stall/probe.sh` (scratch). Extensions (E1-E13 in the
report) come after.

## Queue after D1 (Joe, 2026-12-14: "queue those up")

Deploy P1-P9 plus D1a to the phone and emacs-graph together once D1a is
reviewed. Then D1b-D1e, then this queue, one packet at a time, each reviewed
by claude-29 before the next is sent. Already done: E1 (= D1), E2 (P1), E3
(P2), E4 (P6), most of E5 (P7-P9).

| # | Packet | From | Why here |
|---|--------|------|----------|
| Q1 | Measure key-to-screen latency, local Emacs and through the mirror, on the phone; split network time from redraw time | L-section note | Discovery only; decides whether L1/L2 or E7 helps most |
| Q2 | Minibuffer overlays: `before-string`/`after-string`, so vertico/icomplete candidates show | E6, first half | Completion is unusable on the phone without it |
| Q3 | Region, isearch and hl-line overlay faces as face spans | E6, second half | What you see when selecting or searching |
| Q4 | `line-prefix`/`wrap-prefix` | rest of E5 | org-indent and visual-line buffers |
| Q5 | Row-level deltas against the last acknowledged snapshot | E7 | Kilobytes to tens of bytes per key on the phone link |
| Q6 | Line mode, host half: report the input region's bounds and whether it is a prompt | L2 | Local typing speed at REPL prompts |
| Q7 | Line mode, terminal half: local edit area over that line, handover when the host changes it | L2 | as Q6 |
| Q8 | Predict DEL and motion keys | L1 = E8 | Fewer round trips while typing a line elsewhere |
| Q9 | Mouse and touch: taps to host row/column as xterm mouse sequences | E11 | Use the mirror without the keyboard |
| Q10 | Try `emacsclient -t` on phoneclient's tty instead of `make-frame` (discovery) | claude-29, D1a dispatch | An ordinary client frame: C-x C-c closes only it; P3's advice could go |
| Q11 | Split into host and terminal packages; host as a minor mode that undoes itself | E13 | The phone loads no host code |
| Q12 | Recording and replay of snapshots under ~/storage | E10 | Layout regression fixtures; safe only after P7 |
| Q13 | Several viewers, one holding the keyboard | E9 | Needed for L4 |
| Q14 | L4: two phones on two monitors as terminals onto one Zone daemon; "send buffer to the other screen", "take the keyboard" | Joe's window-manager idea | Waits for phone1's screen |
| Q15 | Agency websocket transport | E12 | Server work, unsized; ask Joe before starting |
| Q16 | Keys go to the host only while the `*tt-mirror*` window is selected (today `tt-mirror-input-mode` is global, with a `[t]` binding), plus a phone-side key to move between the mirror and the phone's own windows | Joe: "a carve-out so eww, which doesn't need Zone at all, just runs locally" | Lets local apps sit beside the mirror |
| Q17 | The host hands URLs to the phone: `browse-url` called from the mirror frame sends `(:browse URL)`, and the phone opens it in its own eww (or Android's browser) | as Q16 | Links in notmuch mail, REPLs and org open on the phone; the same message can later carry other "open it locally" cases |

Order with Joe's additions (2026-12-14): Q1, Q2, Q16, Q17, then Q3 onward.
After deploying, try `M-x notmuch` through the mirror as the first real
case: notmuch runs in emacs-graph already, so it should work as it stands;
expect images in HTML mail and overlay highlighting (Q3) to be missing.
Also after deploying, not a packet: program the Kinesis to send Hyper and
Super, which the phone's Emacs passes through (`C-x @` today).

Not queued: L3 (a local copy of the whole buffer). Commands would run on
the phone, which breaks for process buffers, and TRAMP already covers files.

### Q1 latency discovery (phone2, 2026-12-14)

This measured the application path on the real phone display and live tunnel,
without changing or restarting the deployed 7097 mirror. Phone-side intervals
use the phone Emacs's own `float-time`, and Zone-side intervals use Zone's;
wall clocks were deliberately not subtracted because an SSH clock probe includes
seconds of command latency. Each phone measurement ended with `(redisplay t)`,
so it covers Emacs producing the displayed glyph, but not a separately filmed
Android compositor interval.

- **Local baseline, observed:** while `*tt-q1-local*` occupied phone2's selected
  window, 30 repetitions of `(insert "x")` plus `(redisplay t)` took median
  0.510 ms, p90 1.122 ms, mean 0.659 ms, range 0.449--2.445 ms. The command was
  evaluated with `/tmp/emacs-apk/pe.sh`; the mirror window was restored after
  the loop.
- **Wire round trip, observed:** `(tt-mirror-ping 20)` on phone2 produced median
  230 ms, p90 289 ms, mean 237 ms, range 173--405 ms.
- **Printable local echo, observed:** advice around `tt-mirror-render`, plus a
  start time immediately before each of 20 `tt-mirror-send-event` calls spaced
  600 ms apart, measured the local predicted glyph after forced redisplay at
  median 5.325 ms, p90 7.267 ms, mean 4.819 ms, range 2.083--7.728 ms.
- **Confirmed glyph, observed:** those same 20 keys were matched by their exact
  per-connection `:acked` numbers to the first rendered host snapshot. Median
  was 236.233 ms, p90 304.892 ms, mean 250.081 ms, range 200.290--456.893 ms.
  Snapshot sizes in this small `*tt-qa*` case were 539--559 printed bytes.
  Terminal rendering itself was median 6.496 ms and p90 15.357 ms; one 195.679
  ms outlier (consistent with a pause such as GC) made its mean 17.086 ms.
- **Host split, observed:** temporary advice in the live daemon, removed after
  the run, measured 20 command-triggered sends. Post-command to the 5 ms
  scheduled tick/send was median 5.448 ms (p90 6.178 ms; one 10.312 ms outlier),
  and `process-send-string` took median 0.072 ms. Across 192 periodic and
  command snapshots, `tt-mirror-snapshot` took median 0.327 ms, p90 0.434 ms,
  maximum 0.763 ms.

**Reasoning from the observations:** the confirmed-glyph median is accounted
for by the 230 ms network round trip plus roughly 5 ms host scheduling and 6 ms
terminal rendering. Snapshot construction and sending are below 1 ms here, and
the payload is already small, so Q5 row deltas are not the first latency lever.
L1/Q8 removes the round trip from common editing keys at moderate complexity;
L2/Q6-Q7 removes it from whole REPL input lines and therefore has the larger
eventual payoff. After Q2, Q16 and Q17, do Q8, then Q6/Q7; retain Q5 as a
bandwidth and large-frame optimization rather than a prerequisite for local
typing speed.

### Q10 `emacsclient -t` on a helper pty (2026-12-15)

**Observed setup.** `/tmp/tt-q10/probe.py` opens a pty, sets 80x20 with
`TIOCSWINSZ`, forks, calls `setsid`/`TIOCSCTTY` in the child, duplicates the
slave onto fd 0/1/2, sets `TERM=xterm-256color`, and execs
`emacsclient -s tt-q10-probe -t`. The parent continuously reads the nonblocking
master, exactly the output ownership `phoneclient` already has. The private
daemon was started with `emacs -Q --daemon=tt-q10-probe`; no live socket or
port was used.

**Observed frame ownership.** While the helper drained the master,
`emacsclient -s tt-q10-probe -e '(mapcar ... (frame-list))'` returned a frame
whose terminal was the published `/dev/pts/6` and whose `client` parameter was
an Emacs process, alongside the daemon's initial frame. Thus Emacs accepts an
ordinary client tty on a slave it did not open and the helper can remain master
owner/drainer.

**Observed lifecycle.** Writing the bytes for C-x C-c to the master removed
the tty frame and made the emacsclient child exit; a subsequent daemon eval
still answered. This is the ordinary client-frame behavior P3 emulates with
advice today. Master output showed normal alternate-screen teardown before
hangup.

**Observed frame isolation.** One eval saved `(selected-frame)`, called
`accept-process-output` every 10 ms for four seconds, and recorded every
selected frame. Starting the client during that interval returned
`(nil ("F1") "F1")`: selection never left the original frame. This tests the
specific H3 shape that motivated the current `make-frame` path; ordinary input
through the pty remains routed by Emacs's tty event frame as D1 already proved.

**Reasoning and recommendation.** Adopt this in a separate implementation
packet. `phoneclient` should fork/exec the matching `emacsclient`, passing the
host's explicit server name and `TERM`; the host can identify the new frame by
slave terminal name plus non-nil `client`. Stop should delete that frame, wait
for the child and then close helper stdin. Unexpected emacsclient exit naturally
hangs up the master and follows the existing helper-death detach path. Startup
must also cover a missing client executable, server connection failure, child
exit before frame publication and rollback. Once the existing lifecycle,
C-x C-c and busy-C-g gates pass, P3's global advice can be removed. The added
subprocess/startup states are real costs, but ordinary Emacs ownership is less
policy to maintain than permanently emulating client-frame semantics.

## Extensions: typing at local speed (Joe and claude-29, 2026-12-14)

Joe noticed he types noticeably faster in the phone's own Emacs than in mosh
Termux, and asked whether the mirror could keep that "bare metal" feel.

**Why local is faster.** Locally a key runs a command and redisplay is local.
Through mosh or the mirror the screen changes only when the host answers
(about 250 ms phone to Zone); local echo hides that for printable keys only.

**Why mosh stops there.** Mosh cannot see the application, only bytes and a
character grid, so the only safe guess is "a printable character appears at the
cursor", and it backs off at the first surprise. That is the price of being a
general terminal. Both ends here are Emacs, so the host can tell the terminal
what keys mean in the current buffer (`:self-insert` already does this for one
case).

Three levels, cheapest first:

| # | Extension | What it gives | Cost and dependencies |
|---|-----------|---------------|-----------------------|
| L1 | Predict more keys: the host sends what DEL, C-f/C-b/C-a/C-e, the arrows and M-f/M-b do in the current buffer; the terminal applies them to the mirrored line | Most of the keys used while typing a line, without waiting | Moderate; needs P6 (per-connection key numbers), because every guess must be dropped exactly when the host's answer arrives |
| L2 | Line mode for input areas: when the cursor is in a REPL input region (claude-repl, a shell, the minibuffer) the terminal opens a local editing area over that line; typing, deleting, word motion, yank and undo run in the local Emacs; on RET (or after a pause) the text goes to the host | Local speed for most of what Joe types on the phone, which is REPL prompts (telnet had a line mode for the same reason; mosh cannot tell where an input area is, the host can) | A few days; one packet for the host reporting the input region's bounds and whether it is a prompt, one for the terminal's local edit area, including the handover when the host changes the line underneath; after P1-P6 |
| L3 | Local copy of the whole buffer: run commands on the terminal and send edits (as crdt.el does) | Local speed everywhere | Large, and commands then run on the phone, which breaks for process buffers and anything depending on host state; for ordinary files TRAMP plus local editing already gives this |

Suggested: L2 for REPL input first, after P1-P6. Before building, measure
keystroke-to-glyph time on the phone, local and through the mirror, to see how
much of the difference is the network and how much is redraw.

# tt-mirror.el review (HEAD 21b88e7c, 2026-12-14)

**Read:** `/home/joe/code/futon0/contrib/teletype/tt-mirror.el` (all), `test-relay.sh`, `test-mirror.sh`, the "Teletype as a terminal" section of `/home/joe/code/futon0/README-teletype.md`, and the commit history. I did not read `teletype.el`; it was listed as context only.

**Ran:** `test-relay.sh` once: 55 of 55 pass on Emacs 32.0.50 (log in `/tmp/tt-review/relay.log`). I did not run `test-mirror.sh`. Findings marked "reproduced" were reproduced with private `emacs -Q` daemons (`/tmp/tt-review/e*.sh`, sharing `lib.sh`). Nothing touched the live daemons, no repo file was changed, and no private daemons are left running.

Line numbers refer to `tt-mirror.el`.

## 1. Findings, by severity

### High

**H1. A terminal that stops reading blocks the host's command loop.** Lines 197-205, 214-221. Reproduced.
- **What goes wrong:** `tt-mirror--tick` calls `process-send-string` for every client from a timer. When a client's socket buffer is full, the send does not return until it drains.
- **Experiment:** a client that connects and never reads, a 250x80 frame, content changing. The host got stuck after 118 snapshots, about 2.4 MB.
- **While stuck:** other timers ran and `emacsclient --eval` was answered, but keys written to the pty were not executed (`C-x b zzz RET` from a second, healthy terminal made no buffer). The desk terminals would lose keyboard input by the same mechanism.
- **Scenario:** the phone sleeps or loses its network while a REPL in the mirrored frame is streaming output. sshd on Zone keeps the forwarded connection until it notices the dead client, which can take minutes without `ClientAliveInterval`. Every changed snapshot is a full frame, and a reconnect adds a second client while the stale one stays in `tt-mirror--clients`.
- **Not resolved:** after I killed the stalled client, the host did not answer an eval for over 20 s. That may be my own 100 Hz test timer catching up; I did not separate the two.
- **Fix direction:** never do a blocking send from the timer. Keep at most one pending snapshot per client, drop a client whose queue is not draining, and add a heartbeat so stale clients go in seconds.

**H2. Anything that can reach the port can type into emacs-graph, including a web page.** Lines 259-263, 369-394. Reproduced.
- **What goes wrong:** the filter accepts any line that reads as `(:key N)`; there is no handshake.
- **Experiment:** `curl -X POST --data-binary $'(:key 112)\n(:key 119)\n(:key 110)\n' http://127.0.0.1:PORT/` typed "pwn" into the host buffer. The HTTP header lines are ignored and the body lines are executed.
- **Scenario:** a plain-text POST is a "simple" cross-origin request, so a page open in a browser on Zone can send `M-:` followed by a form. The same holds on the phone, because the `-L` tunnel listens on the phone's localhost, which any Android app or page can reach. Other local uids on Zone can do it with `nc`.
- **Fix direction:** a shared secret as the first line (generated by `tt-mirror-host-start`, mode 600, fetched over ssh), closing on anything else. A Unix socket with `ssh -L port:/path/to/socket` removes the Zone-side port, but the phone-side listener still needs the secret.

**H3. `select-frame` in the host filter changes the selected frame under code that is already running.** Line 384. Reproduced for the eval case; the type-ahead case is by reasoning.
- **What goes wrong:** process filters run whenever Emacs waits, including inside a command or an `emacsclient --eval` that calls `accept-process-output` or `sit-for`.
- **Experiment:** an eval that records `(selected-frame)`, waits 3 s and compares. One key from the terminal during the wait gave `(:same-frame nil :now-mirror t)`.
- **Scenario:** on emacs-graph, an agent's eval waits on a process and then uses `selected-window`, `pop-to-buffer` or `display-buffer`. If Joe types on the phone meanwhile, it acts on the phone's frame.
- **Second consequence (medium confidence):** Emacs inserts a switch-frame only when a key's frame differs from both the last event's frame and the selected frame. If desk keys are queued during a slow command and the filter selects the mirror frame before they are read, those desk keys run in the phone's frame.
- **Fix direction:** queue keys and select only when no command is running (tracked with `pre-command-hook`/`post-command-hook`), and skip the select when `last-event-frame` is already the mirror frame. That does not cover evals arriving through the server filter; a full fix probably needs the key path outside Lisp (E1).

**H4. Text properties other than `face` are dropped, so the mirror shows buffer text, not what the host displays.** Lines 59-70, 114, 176-177. Reproduced, two cases.
- **Passwords:** `read-passwd` hides characters with a `display` property. Typing `hunter2` at a host `read-passwd` prompt showed `pw: hunter2` in `*tt-mirror*`. The plaintext is in every snapshot on the wire, which matters once the transport is the Agency websocket or snapshots are recorded.
- **Invisible text** (org or outline folding, magit sections, hideshow): `vertical-motion` treats a folded region as one row, but `buffer-substring` returns the hidden text with its newlines. One folded heading gave a 16-line mirror for a 14-line host frame. The extra lines also break the changed-lines redraw, which walks the buffer by line number (lines 596-603).
- **Fix direction:** build each row from what is visible (skip `invisible` text, apply `display` strings), and strip newlines from a row as a guard.

### Medium

**M1. The pty can fill with the frame's own output and hang the host.** Lines 408-412. Confidence medium-high.
- **What goes wrong:** the frame's redisplay output goes to the pty, and the only reader is Emacs itself, in the `sleep` process's filter, which runs only while Emacs waits.
- **Experiment:** a loop of 60,000 `message` calls with the mirror frame selected did not finish in 25 s. The process was sleeping in the kernel at `wait_woken` (consistent with a blocked tty write), not running. I could not get a gdb backtrace, so the blocked write is inferred from that state.
- **Scenario:** a long command run from the phone that reports progress with `message` or calls `redisplay` many times without reading process output. Nothing inside Emacs can break the state.
- **Fix direction:** drain the master outside Emacs (E1).

**M2. `:acked` means "no input pending", not "the command has run", and the counter is shared.** Lines 212-213, 192-194, 244, 387; terminal side 874-899.
- **Prefix keys (reproduced):** after `C-x` the host is waiting for the next key, yet the tick sets acked to written and reports `:self-insert t`. The terminal had `(:sent 13 :hold 13 :acked 13 :self-insert t)`, and the next `b` was drawn as inserted text ("hib") until the host's answer replaced it. At a 250 ms round trip this happens on every `C-x b`, `C-x o` or `M-g g` typed at normal speed.
- **A second connection (reproduced):** `tt-mirror--accept` zeroes `keys-written` and `acked` for everyone. After any other connection (a viewer, the curl above), the first terminal had `(:sent 17 :hold 17 :acked 3)` and stopped echoing; the gap never closes. With two terminals typing, acked instead runs ahead of each one's own count.
- **Unreadable events (by reasoning):** `mouse-event-p` returns nil for `wheel-up` (checked), so `tt-mirror-type` sends it. Its printed form contains `#<window ...>`, which the host cannot read and does not count. Local echo is then off until reconnect.
- **Fix direction:** number each key on the terminal, keep the last number per connection on the host, advance the ack only from `post-command-hook` in the mirror frame, and report `:self-insert` nil while a key sequence is in progress.

**M3. `C-g` from the phone cannot interrupt a busy host.** Line 385. Reproduced.
- The byte reaches the pty only when the Lisp filter runs, and filters do not run in a busy loop. `M-: (while ...)` for 8 s followed by `C-g` ran to the end.
- The README's "`C-g` ... behave as on any tty" holds only while Emacs is waiting.

**M4. `C-x C-c` on the phone is one "yes" away from killing the daemon.** Lines 417-420. Reproduced with `-Q`.
- The frame comes from `make-frame`, so it has no `client` parameter and `save-buffers-kill-terminal` calls `save-buffers-kill-emacs`.
- The only prompt was "Active processes exist; kill them and exit anyway?", and the process it listed was the tt-mirror client connection itself. Answering yes killed the host. The earlier `emacsclient -t` frame would only have closed itself.
- **Fix:** make that key detach when the mirror frame is selected, and set no-query on accepted connections.

**M5. Errors in timers and filters are not contained.**
- **Line 207:** an error anywhere in `tt-mirror--tick` is reported on every run, ten times a second, in emacs-graph's echo area and `*Messages*`, until someone stops the timer.
- **Lines 371-394 (reproduced):** `(:key [1 2])` signals in `tt-mirror-encode` ("error in process filter" in `*Messages*`). Line 394 is skipped, so the rest of that chunk is lost. `:size` values are passed unchecked to `set-process-window-size`.
- **Line 814:** the terminal's `read-from-string` and `tt-mirror-render` have no handler in the filter.
- **Lines 546-550 (reproduced, a hang):** `tt-mirror--wrap` loops forever when the first character is wider than `width - 1` (`"日本語"` at width 2). Not reachable at phone widths, but it runs in a filter.
- **Fix:** a `condition-case` around the tick with a failure count that stops the timer; shape checks in the host filter; store `partial` before dispatching each line.

**M6. Port defaults disagree.** Lines 406, 844, 958, 1006-1008.
- `M-x tt-mirror-host-start` offers 7097. `M-x tt-mirror-start` takes no argument interactively and uses 7099. The file header says 7099 and the README 7097.
- Used interactively, the terminal tunnels to a port nobody serves and retries every 2 s with no message.

### Low

- **Completion candidates (lines 176-177, by reasoning):** UIs that draw with overlays (vertico on emacs-graph, icomplete) send only the prompt and input, while `:mini-rows` reserves the grown window, so `M-x` shows blank rows where the candidates are.
- **Header lines (lines 479-490, by reasoning):** a window's header or tab line is not drawn; rows shift up by one and the last text row is blank. A window with no mode line loses its last row. Not in "Not yet".
- **The 5 ms timer (lines 228-235):** it can fire before redisplay when other `post-command-hook` functions are slow. The snapshot then has the old `window-start` plus the ack, so a predicted character disappears until the 0.1 s poll.
- **Globals left behind:** line 928 adds `window-size-change-functions` at load time in every Emacs that loads the file, host included, and never removes it. Line 255 sets `menu-bar-lines` to 0 on a frame passed to `tt-mirror-serve` and never restores it.
- **ssh (lines 973-978):** it runs without `BatchMode=yes`, so a passphrase or host-key prompt waits in `*tt-tunnel*` with no retry and no message.
- **Idle cost (lines 207-221):** with any client connected, including a stale one, the host runs `format-mode-line`, `window-end ... t` and a full copy of the visible text ten times a second.
- **Wide characters:** `tt-mirror--fit` and `tt-mirror--cut` cut and padded CJK text to the right width in spot checks, and the column arithmetic in `tt-mirror--compose` uses display width. The remaining risks are width tables differing between Emacs 31 and 32 and GUI glyph widths on the phone, both cosmetic.

## 2. Test adequacy

The suite pins the main path well: typing, prompts, layout arithmetic, reconnect, detach. It does not cover:

- **A displayed mirror.** The terminal daemon is headless, so `*tt-mirror*` is never in a window. `tt-mirror-type`, the `[t]` keymap, `tt-mirror-send-size` from a real window, the `graphic` setting of `tt-mirror-own-minibuffer` and `tt-mirror--place-point` are not exercised. "point stays at column 0" checks buffer point, not a window, so the hscroll fix is not pinned.
- **Prediction after an ack during a prefix (M2).** The existing check sends both keys in one eval and cannot fail for it.
- **More than one connection:** counters, size contention, both typing.
- **A slow or silent client (H1)** and **malformed input (M5).**
- **Content that is not plain text:** invisible text, `display` properties, `read-passwd`, wide and combining characters (only `é` is typed), header lines, overlay completion.
- **Other activity in the daemon while keys arrive:** an eval waiting on a process (H3), desk type-ahead. The desk test covers snapshots only.
- **The ssh tunnel path**, `C-x C-c`, `C-g` under load, and a port already in use.
- **Timing:** every check depends on fixed sleeps, so a loaded box can give false failures. `test-relay.sh` leaves its tmux sessions and third daemon behind if interrupted.

## 3. Extensions

| | Extension | Value | Rough cost |
|---|---|---|---|
| E1 | Move the key path and pty drain out of Lisp: a small helper owns the pty master, copies key bytes in and discards frame output | `C-g` works during a busy loop, the pty cannot fill, and delivery no longer needs `select-frame` in a filter (H3 in part, M1, M3) | 1-2 days |
| E2 | Authentication and a Unix socket | Closes H2 | Half a day |
| E3 | Per-client send queue with heartbeat: latest snapshot wins, drop on stall | Closes H1; base for multiple viewers | Half a day |
| E4 | Sequence-numbered acks per connection | Closes M2 | A few hours |
| E5 | Rows built from what is displayed: invisible text, `display` strings, header and tab lines, prefixes | Closes H4 and the header-line gap | A day |
| E6 | Overlays, minibuffer first (`before-string`/`after-string`), then region, isearch, hl-line as face spans | Restores vertico; then the author's overlay item | A day each |
| E7 | Row-level deltas against the last snapshot the client acknowledged | A keystroke drops from kilobytes to tens of bytes on the 250 ms link | Half a day after E3 |
| E8 | Local echo for DEL and motion (author's list) | Less waiting; only sensible after E4 | A day |
| E9 | Multiple viewers with roles: one holds the keyboard, others are read-only and send no `:size`; agents ask for the keyboard | This is the consent mechanism from the author's list | A day after E3 and E4 |
| E10 | Recording and replay: timestamped snapshots under `~/storage`, replayed through `tt-mirror-render` | Regression fixtures for layout; must follow E5 or it records passwords | A few hours |
| E11 | Mouse and touch: map a tap to host row and column, send xterm mouse sequences | Author's mouse item; drag-scroll is a natural second step | Half a day |
| E12 | Agency websocket transport (author's list) | Needs client-to-client routing on the server; do after E2 and E5, since snapshots would pass through a logged channel | Server work, unsized |
| E13 | Split into host and terminal packages, host as a minor mode that restores everything on disable | The phone loads no host code; the host gets no global hook from loading | Half a day |

Suggested order: E2, E3, the M4 and M5 fixes, E4, E1, E5; the rest as wanted.
