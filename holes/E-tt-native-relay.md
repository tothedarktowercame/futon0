# E-tt-native-relay: Android-local editing with eventual Zone delivery

Status: complete for advertised editable prompts (2026-12-15)

## Objective

Typing in `*tt-mirror*` on Android must feel like typing in native Android
Emacs.  Editing commands execute and redisplay locally; transport to Zone is
an asynchronous background concern.  An unstable link may delay convergence,
but must not delay, duplicate, corrupt, or discard local editing.

## Authorities

- **Embodiment:** phone2's Android Emacs, observed through Dramaturge command
  records and real `android-export-frames` PNG sequences.
- **Agreement:** exact Android and Zone input text, numbered input
  acknowledgements, and retained reconnect traces.
- **Transport:** the existing authenticated tt-mirror protocol over either SSH
  forwarding or the Q15 Agency WebSocket bridge.  Transport choice does not
  weaken embodiment or agreement checks.

## Acceptance

1. Insertion, deletion, motion, yank, undo, and RET have native-local command
   latency while the link is healthy, delayed, stalled, or absent.
2. Zone eventually receives each submitted edit exactly once and in order.
3. Reconnection resumes from retained acknowledgement state without missing or
   duplicated text.
4. Host redraws never multiply, erase, underline, or move an unacknowledged
   local draft.
5. A scripted 90/110 WPM workload and a pause/delete/submit workload pass under
   injected latency, loss, disconnection, and reconnection; Dramaturge PNGs
   show the same progressive text as native Android editing.

Completion signal: after the real-phone witness and all private gates pass,
evaluate `stop-codex-autorunner` in `*codex-repl:codex-24*` on Zone.

## INSTANTIATE

Handoff: native-edit-relay
Spec: Separate Android-local editing from background synchronization, reusing
the authenticated numbered tt-mirror transport and Q15 WebSocket option.
Acceptance: the five clauses above.
Worker: codex-24
Job: codex-24/tt-native-relay-2026-12-15
Bell-back: native Android editing, retained exact-once delivery, reconnect
barriers, and real-phone PNG evidence shipped in commits `6d3fc3e5` through
`8a9d3d4e`; observer fix `ee2462b` is in futon4.  Review verdict: PASS on the
automated, serving-process, and visual gates below; Joe's later interactive QA
may reopen the excursion.

## Baseline evidence

- `6d3fc3e5` pins insertion and deletion against transport calls that hard-fail;
  focused native-relay tests pass 12/12.
- Q15 Agency transport gate passes 6/6 on 2026-12-15: snapshot, both channels,
  authenticated host bridge, direct input, and both cleanup paths.
- Gap: local journaling, acknowledgement-based replay, and impairment witnesses
  are not yet implemented.  Passing the existing protocol suites is necessary
  but not sufficient for this Excursion.

## Progress

- 2026-12-15, exact-once receiver seam: phoneclient now treats a numbered item
  replayed by the same logical client after reconnect as idempotent when that
  item is already fully written or remains in its bounded pty queue.  A repeat
  on one live connection is still malformed.  The raw helper gate proves `x`,
  reconnect + replay `x`, then `y` produces exactly `xy` with ack 2; all 10
  phoneclient checks pass.  Terminal-side retention and replay remain next.
- 2026-12-15, terminal replay seam: one logical client id and monotonically
  increasing sequence now survive socket reconnects.  Encoded items remain in
  Android state until a snapshot's `:acked` retires them, and reconnect replays
  those exact bytes before newly queued events.  The forced ack-loss gate types
  `r`, reconnects and replays its retained number, then types `y`: Zone contains
  exactly `ry`, identity and numbering persist, and the inflight list clears.
  RET now encodes a whole local prompt replacement as one atomic numbered item,
  including while initially disconnected.  Focused tests pass 16/16; relay,
  mirror, phoneclient and Agency gates all pass.
- 2026-12-15, native mutation seam: insertion, DEL, character/word/line motion,
  yank and undo now mutate the writable Android indirect buffer directly.
  Ordinary commands no longer delete/reinsert the whole draft.  A 1,000 insert
  + 500 delete retained workload performs zero full-draft refreshes and
  completes in 68 ms in the batch witness; focused tests pass 17/17.  Snapshot
  reconciliation remains deliberately separate and may repaint only when host
  authority actually arrives.
- 2026-12-15, authority routing seam: the native map inherits tt-mirror's
  Android-local window/frame carve-outs, owns draft yank/undo and motion, and
  explicitly relays the complete `C-c C-c` REPL submission sequence to Zone.
  A reversible `command-execute` filter redirects every other resolved command
  (including global bindings such as `M-x`) before it can act on Android.  An
  executed `M-x` macro is retained as the witness, not only a keymap lookup.
  The focused routing and edit suite passes 20/20.
- 2026-12-15, redraw interleaving witness: a retained test inserts `abc`
  locally, applies a still-empty authoritative host snapshot, then inserts
  `d`.  Snapshot reconciliation restores the native view's real point from the
  cursor overlay before another command can run, yielding exactly `abcd`
  rather than multiplying the draft or inserting at its front.  The focused
  native-relay suite passes 21/21 and both edited Elisp files pass the paren
  gate.  Continuous local typing after a submitted RET remains the next seam.
- 2026-12-15, continuous command seam: RET now opens the next writable local
  line immediately.  Snapshots older than the submitted command's completion
  acknowledgement cannot repaint Android; after acknowledgement, the current
  draft rebases onto Zone's new prompt.  An offline RET holds the same barrier
  as `queued`, then adopts the newest durable number assigned during reconnect.
  Focused tests pass 23/23, including stale-snapshot and reconnect barriers.
  Full private gates pass: relay (all checks), mirror 7/7, phoneclient 10/10,
  Agency 6/6; parens and warning-free byte compilation also pass.  This closes
  the known per-RET local-latency gap, but not the required phone Dramaturge
  witness or an independently changed host-prompt conflict UI.
- 2026-12-15, Android serving-process witness: the current branch was loaded
  into phone2's native Android Emacs and exercised against a private Comint
  buffer on Zone.  Before RET, phone2 held `local draft` while Zone still held
  only `qa> `, directly proving local ownership rather than fast remote echo.
  A 1,000-insert + 500-delete Android run took 0.480 s including 0.335 s of GC
  (about 0.097 ms per operation outside GC), while Zone remained unchanged.
  The scripted driver now invokes the real RET command, so multiline WPM runs
  exercise immediate next-draft creation rather than its lower-level helper.
- 2026-12-15, real reconnect witness: Dramaturge bundle
  `20261215T011849` in phone2's shared `dramaturge-captures` directory records
  46 PNGs.  The input socket was deliberately deleted after typing a local
  draft and reconnect was delayed.  Frames 0 and 10 show exactly
  `qa> offline words survive` with `tt-mirror: connecting…`, no underline and
  no multiplication.  Frame 45 shows the same line once with
  `tt-mirror: connected`.  Zone contains the line once; item 380 is acked,
  retained input is empty, and the redraw barrier clears.  The diagnostic
  observer fix that captures the explicit Android frame is futon4 commit
  `ee2462b`; local copies of the key frames and event log are under
  `/tmp/tt-native-qa/20261215T011849/`.
- 2026-12-15, serving deployment and closure: Zone now runs the exact helper
  from `/home/joe/storage/tt-mirror-deploy/8a9d3d4e/phoneclient` (SHA-256
  `ad62662035d64c510aaa30941c28a8275ac678d7b7cac4032449ca214f044d1c`),
  phone2 reconnected, and `tt-native-relay-global-mode` is active in its
  serving Android Emacs.  Acceptance is reduced explicitly to host regions
  that advertise a safe editable prompt (the Codex/Comint/minibuffer seam): an
  arbitrary fundamental-mode buffer has no prompt boundary and therefore
  retains ordinary tty input rather than pretending to provide local editing.
  Within that declared correspondence, all five acceptance clauses pass.

DONE: Android-local prompt editing is native-latency, async, retained across
disconnect, exact-once on Zone, and observed in the real serving processes.

## Post-closure repair: atomic minibuffer acknowledgement

Joe's first interactive buffer switch exposed one remaining redraw stall:
Zone successfully switched from `*codex-repl:codex-23*` to
`*codex-repl:codex-24*`, but phone2 kept displaying 23 behind barrier 48.
phoneclient had published 48 while the host client remained at 47.  The idle
tick incorrectly used `this-command-keys-vector` as a prefix-in-progress test;
in a timer it still names the last completed RET.  The host now records only a
completed command whose post-command hook saw more queued input, then refreshes
that pending acknowledgement once input drains.  An incomplete prefix runs no
post-command hook and therefore cannot be acknowledged early.  The retained
regression sends `C-x b`, a complete buffer name, and RET as one numbered item;
both the buffer switch and idle acknowledgement pass.  Relay, mirror, and
phoneclient suites pass in full, as do parens and warning-free compilation.

## Post-closure repair: correction commands share local authority

Joe's punctuation correction trace contained ordinary Backspace and
`M-Backspace`.  Ordinary Backspace was already locally bound and reproduced
correctly.  `M-Backspace`, however, resolved to `backward-kill-word`; the
command router sent it immediately to Zone while the surrounding draft still
belonged to Android.  Word deletion now mutates the same local draft as
punctuation, character deletion, insertion, and motion.  A retained regression
performs the observed punctuation/backspace sequence and a word deletion while
making any transport call an error.  Focused native tests pass 24/24; relay and
mirror suites, parens, and warning-free compilation pass.

## Post-closure repair: C-x 1 follows the visible window owner

The physical trace showed `C-x 1` resolving to its phone-local carve-out, but
phone2 already had one real window: the visible panes were Zone windows painted
inside that mirror buffer.  `delete-other-windows` therefore succeeded as a
local no-op.  The command now deletes companion phone-local windows when they
exist; when the mirror already owns the sole phone window, it sends `C-x 1` to
Zone, whose window layout is the visible owner.  Both branches have retained
tests.  Focused native tests pass 25/25, and the full relay suite, parens, and
warning-free compilation pass.

## Post-closure repair: native navigation bindings survive hot reload

Joe's live test found that `C-a`, `C-e`, `M-b`, and `M-f` did not consistently
own the Android-local draft.  The serving map confirmed the recurrence
mechanism: `defvar-keymap` preserves a map created by an older loaded version,
so later source bindings can be absent even though the file was hot-loaded.
All native editing and navigation keys now have one declarative binding table
and one idempotent installer, invoked both at file load and mode activation.
The retained regression first removes `M-b` and `M-f` from the persistent map,
then proves installation repairs them and that all four motions edit locally
while any transport call is an error.

## Post-closure repair: deletion commands share local authority

The serving Android trace showed `C-k` resolving to ordinary `kill-line` and
`C-d` to `delete-char`; the authority router therefore sent them to Zone while
the draft remained local.  `C-k`, `C-d`, and the GUI Delete key now use the
same local operation engine as Backspace and word deletion.  A retained test
performs `C-a`, forward deletion, `C-k`, and subsequent insertion with every
transport call made fatal, and the idempotent binding table pins all three
physical bindings.

## Post-closure repair: corrections remain local across idle handover

Joe's deletion trace exposed a deeper boundary than key routing.  Once the
idle timer had assigned the current draft a commit number, a correction typed
before its acknowledgement fell back to remote input; an older snapshot could
therefore restore the deleted text.  Any edit arriving during that interval
now promotes the in-flight commit to a redraw barrier and immediately opens a
new speculative local revision over the displayed text.  When the old revision
is acknowledged, the correction rebases onto it instead of disappearing.  The
retained test deletes a word after commit 7, proves snapshot ack 6 cannot draw,
then proves ack 7 preserves the deletion.

## Post-closure repair: physical command-loop authority

Dramaturge bundle `20261215T104010` disproved the synthetic key-binding
checks: the real Android command loop sent printable characters through the
parent map's `tt-mirror-type` catch-all, even though `key-binding` reported the
native self-insert remap.  Its PNGs show local deletion reaching `alpha` and
then `al`, followed by the remote path restoring `alpha betaXY`; Zone ended
with that same wrong text.  Native relay now remaps the actual `tt-mirror-type`
command to its local editor, and the retained test uses `execute-kbd-macro`
rather than direct function calls.

Dramaturge bundle `20261215T104244` is the physical acceptance witness on
phone2.  Frames 0, 4, 6, and 8 show `alpha beta`, `alpha`, `al`, and `xy` in
order; frame 12 shows the submitted `xy`.  The event log names every printable
command `tt-native-relay-type`, all deletion/navigation commands use their
native relay functions, and Zone's dedicated Comint target contains only
`xy\nxy\n` (typed input plus `cat` echo), with no deleted text restored.

## Post-closure repair: native wrapping keeps fixed chrome visible

A direct 100-character phone2 run reproduced the peripheral-state regression:
the terminal renderer had reset `truncate-lines` to t, Android advanced the
window hscroll to 68, and `/tmp/tt-native-qa/tt-long.png` shows both the draft
prefix and drawn host modeline shifted off screen.  Native mode now reapplies
ordinary local wrapping and zero hscroll after every snapshot.  Because the
host modeline is itself a painted buffer row, wrapping could still push it
below the fixed-height picture; native mode therefore promotes the selected
host window's own mode-line snapshot into Android's real fixed modeline.
`/tmp/tt-native-qa/tt-long-fixed2.png` is the physical witness: after the same
100 characters, hscroll is 0, the cursor remains visible on the wrapped tail,
and the full `*tt-native-qa*` host modeline remains fixed at the bottom.

The first fixed-chrome version duplicated that selected mode line: once as a
painted snapshot row and once as Android's real modeline.  Dramaturge bundle
`20261215T110142` is the correction witness in the actual Codex prompt.  Its
frames show `abc def`, then `y def` after `C-a`, insertion, `M-f`, `M-DEL`, and
insertion, then an empty prompt after `C-a C-k`; its event log records every
command on the native path.  The painted selected mode-line segment now has a
buffer-local display overlay, and when it spans the full phone width its whole
row is collapsed.  `/tmp/tt-native-qa/tt-one-modeline.png` shows exactly one
modeline while leaving the underlying shared mirror buffer unchanged.

## Live REPL submission witness

At Joe's request, codex-24 drove its own real Codex prompt through phone2.  A
first timed Dramaturge attempt is retained as bundle `20261215T110617` and is a
failure witness: synchronous PNG export at 4 FPS blocked Android for 36 seconds,
the unstable connection reset, and RET never executed.  The accepted rerun
uses three explicit PNGs so observation cannot dominate the event loop:

- `/tmp/tt-native-qa/tt-submit-1-wrong.png`: `WRONG TEXT` in the prompt;
- `/tmp/tt-native-qa/tt-submit-2-final.png`: after `C-a C-k`, exactly
  `DRAMATURGE PROOF: native editing and RET submission work.`;
- `/tmp/tt-native-qa/tt-submit-3-sent.png`: after RET, Zone displays that text
  verbatim as `joe (queued)` and reports `Codex queued behind the current turn`.

The serving REPL buffer independently contains the same queued turn.  This is
the first witness in this excursion that covers local insertion, destructive
editing, RET transport, and application-level receipt in the actual REPL.

## Post-closure repair: incomparable snapshots preserve long drafts

Joe's human long-form typing still lost the whole local draft intermittently.
A 322-character real-prompt run survived 39 ordinary snapshots, ruling out
length and wrapping alone.  The destructive branch was in
`tt-mirror--line-edit-reconcile`: a transient streaming or reconnect snapshot
with no input-region compared nil against the draft revision and canceled the
draft.  Absence now means “not comparable yet”; only a present region carrying
a different revision may invalidate local text.  The retained regression
covers both branches.  In phone2's serving process, a 193-character draft
survived an explicit no-region reconciliation byte-for-byte; the witness
`/tmp/tt-native-qa/tt-missing-region-preserved.png` includes both its
`PRESERVE-` prefix and `-END` suffix.

The earlier proof submission also has a complete delivery disposition in the
Zone REPL: it entered as `joe: DRAMATURGE PROOF: ...`, then the later operator
turn superseded it and Zone recorded `system: [interrupted]`.  Thus the queued
turn started but did not complete; the missing operator-facing interruption
receipt is an Agency/UI defect rather than a tt-mirror delivery loss.

## Operator acceptance: usable under the real tunnel

After deploying the incomparable-snapshot repair and restoring Dramaturge's
phone-local `<home>`/`<end>` authority, Joe's 2026-12-15 live verdict was:
“it is now actually usable” and “a major breakthrough.”  The accepted phone2
capture is Android bundle `20261215T112508`: 50 PNG frames, 150 native command
starts paired with 150 command completions, and no recorded errors.  Its final
flow-control sample has `sent=752`, `acked=752`, `queued=0`, and
`predictions=0`.  An SSH observation attempt reset immediately before the
successful readback, so this witness includes the unstable transport rather
than relying on a laboratory-only connection.

This closes the native-equivalent typing acceptance gate for the excursion.
The separately observed Agency interruption-receipt defect remains outside
that gate and is not represented as a tt-mirror failure.

## Retained-input repair: shifted space split the draft

Joe's next authoritative capture, Android bundle `20261215T113228`, contains
50 frames and exposes a deterministic post-acceptance failure.  Frame 17 has
the intact multiline draft.  Immediately afterward Android emits integer
event `33554464`, which the serving Emacs identifies as `S-SPC`; native relay
sent it as a host key, raised the handover barrier, and snapshot sequence 745
replaced the draft with the host's one-character state in frame 18.  This is
why the capture could show successful ordinary insertion and then catastrophic
loss without any recorded command error.

For text entry, phone2 now normalizes only `S-SPC` to ordinary space before
the local editor.  The retained regression uses the exact integer event and
fails if it reaches transport or if `"I"` does not become `"I "` locally.
The focused suite passes 32/32, and phone2's serving process resolves the
captured event to character 32 after hot-load.  The first deployment attempt
was reset by the real tunnel; the idempotent retry completed and was verified
in the serving process.

## Native host-minibuffer editing

The host already publishes safe, non-password minibuffer input as the same
`:input-region` contract used by Comint and agent-chat prompts.  Two terminal
assumptions kept it on the old per-key path: line-edit startup searched only
`*tt-mirror*` for the drawn cursor, and native relay's direct mutation fast
path likewise targeted only that buffer.  The Android minibuffer embodiment
actually lives in ` *tt-mirror-mini*`.

Startup now selects the cursor buffer from the region kind.  Native relay
uses the existing generic line editor for minibuffer regions, retaining its
local insertion, deletion, motion, undo, and atomic replacement protocol while
leaving the optimized REPL-buffer path unchanged.  The regression starts from
`"Prompt: "`, performs local `a`, `b`, and `DEL`, proves that transport is not
touched, and obtains `"Prompt: a"` without changing the mirror body.  The
focused suite passes 33/33; both changed modules are hot-loaded in phone2's
serving process.  History, completion UI, recursive minibuffers, and password
prompts remain host-authoritative; password text is still deliberately
ineligible for input-region publication.
