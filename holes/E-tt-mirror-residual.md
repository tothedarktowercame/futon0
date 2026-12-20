# tt-mirror residual fix list (2026-12-20)

Written by claude-67 at Joe's request when the review session was wound down.
Audience: codex-43 (or whoever continues), working directly with Joe.

Joe's bar: the phone mirror must be at least as usable as Termux + mosh for
ordinary editing before he tests it. Agents verify on the emulator first.
Decisions already made by Joe (2026-12-20):

- The protocol stays structured: send editor state (candidate list, resolved
  colours), not drawn rows, when there is a choice. Drawn rows only as fallback.
- Line mode (phone-owned input regions) is wanted. It is the small case of
  `futon4/holes/missions/M-arxana-together-apart.md`: one writer per region by
  explicit grant, operations that name character ids (not positions, not keys),
  so that a second writer can later be admitted by commuting.
- Development is on the emulator; phone2 over the real ssh tunnel is a later pass.
- Joe's desk Emacs mirror host (port 7097) stays at `950ef297` and is NOT
  redeployed until this list is closed. Do not touch it, the port, or
  `~/.cache/tt-mirror`.

## State of the tree

Code: `futon0/contrib/teletype`. Emulator harness and its README:
`contrib/teletype/emu/`; also `futon0/README-android.md` (emulator section).

Accepted and reviewed, in order: `6ffbbef3` `525d9c8a` (frame routing),
`529d9b01` `c1aaa910` (stale draft, drafts default off), `b24d848b` `026822a5`
(pause recovery; silence notice 4 s, reconnect 15 s), `950ef297` (ordered
window SELECT), `d2eef37f` `8fee03bb` (emulator), `653691fd` (C-g guard, by
claude-67), `c3fa4504` `d735cff5` (structured completion list), `91d6b770`
(no SIGWINCH for an unchanged size).

NOT reviewed: TT-9 (cursor in the active minibuffer; local status messages not
covering the host prompt), commits `e835628b` `7a43eb61` `8d9d6b3f` and
whatever followed. Packet text and its acceptance list:
`contrib/teletype/emu/TT-9-packet.md`. It needs the checks in
"How to test" below before it counts.

## Residual list, in suggested order

1. **TT-9 review** (see above). Read the five `tt9-*.png` captures in
   `~/storage/tt-mirror-emu/parity/`; confirm "host silent" and disconnect
   notices are still visible somewhere while their condition holds.
2. **Theme and line numbers** (medium). The phone draws a light background and
   no line numbers where the host has the cyberpunk theme and
   `display-line-numbers`. Send default fg/bg and face attributes as resolved
   colours, not face names. Line numbers: send the number per row as data.
3. **Line mode** (large; three packets, in this order):
   - Discovery only: can the M-arxana-together engine (futon3c / futon4a; RGA
     ids `editor:counter`; Emacs Lisp side) run one input region as a
     one-document, single-writer session inside an ordinary buffer that other
     Lisp also modifies? "It does not fit" is an acceptable answer; then use a
     small private operation format with the same fields.
   - Host: grant / refuse / end-grant for a region; apply operations; refuse or
     end the grant on a competing host edit.
   - Phone: local editing in the granted region; any key it does not handle
     locally first flushes its operations, then travels as a normal key in the
     same ordered queue; on a lost grant the text stays visible and marked and
     is never sent on its own.
   - Re-arm condition (already written in `holes/E-tt-mirror-review.md`): a
     deterministic delayed-acknowledgement reproducer covering insertion,
     deletion, idle handover and continued typing, each ending with host text
     equal to what was typed. Add: a competing host edit during a grant; and
     key-to-display latency at 150 ms added delay at or under the tty median
     (22 ms). `tt-mirror-line-mode-enabled` and
     `tt-mirror-native-drafts-enabled` stay nil until all of that passes.
     Two earlier attempts (Q7 line replacement, D2f drafts) failed for lack of
     an ownership rule; do not build a third without one.
   - Follow-up (2026-12-20): those ownership, re-arm, competing-edit and
     shaped-latency checks passed. Line mode is now enabled by default for
     eligible REPL and minibuffer regions; drafts remain disabled.
4. **Screen use** (small). Tool bar off on the phone; more than 24 rows at
   2992 x 1344; the unused strip at the bottom.
5. **Non-ASCII** (size unknown). CJK, box-drawing and private-use characters
   draw as hex boxes on the emulator; phone2 showed the same boxes in Joe's
   mode line. Find out whether it is a font to install or a fontset setting.
   Fixture: `unicode.txt` in the parity host.
6. **Tap places point** (small/medium). A tap selects the window but does not
   reliably put point where tapped.
7. **Not rechecked since the first review**: isearch match highlighting and
   region highlight (overlays), horizontal scrolling of truncated lines,
   password prompts on an Emacs 29 host (`read-passwd-mode` missing), a
   viewer's `(:size ...)` resizing the host frame (no owner check), id tables
   that grow until host restart, README "Not yet" list contradicting itself.
8. **Sound parity rerun**. `emu/PARITY.md` is from a blind sweep and several
   findings were wrong (see the review note at its top). Redo the 18 steps
   with per-step state reset and a host-state readback before each capture,
   against a tty frame of the same daemon. Expect new gaps.
9. **phone2 pass** over the real tunnel, then redeploy Joe's desk Emacs. phone2
   is detached; it needs `M-x load-file`
   `/storage/emulated/0/Download/tt-mirror-d2g/tt-mirror-d2g-phone-load.el`
   by Joe, or a host-triggered reload path (not built). adb on phone2 is on
   TCP 5555 only until it reboots. On Android, tap the Emacs window once
   before injecting keys or it has no input focus.

Known and left as they are:

- C-g guard residual: if C-g arrives after Emacs has read a prefix key but
  before it waits for the next key, the quit runs first (398/400 in the burst
  test; pass mark 38/40 is written in `test-quit-order.sh` with the reason).
- A C-g that arrives while Emacs evaluates an `emacsclient` request is caught
  by `server.el` and lost (4/40 on a plain tty daemon, no mirror involved).
- A real terminal size change arriving together with C-g can still turn the
  C-g into a plain quit (`91d6b770` only removed the unchanged-size case).
- `test-agency.sh` often fails at bridge start-up under load (load average
  20+), passes on a quiet machine. Not investigated.
- The `:ui rows` fallback of the completion record has a unit test only.

## How to test (what the reviews actually caught)

Six of the faults found this week passed the author's own tests. Each was
caught by one of the following; do all of them for every change.

1. **Fail first.** Every new check is run against the parent commit and its
   failing output is quoted. A check that passes on the parent pins nothing.
2. **Construct the bad case, on the device path.** Unit tests with stubbed
   Emacs functions missed real behaviour three times. After the unit test,
   do the thing through the emulator: `emu/emu-attach --parity`, `emu/emu-key`,
   `emu/emu-shot`, and read the PNG.
3. **Read back host state before every capture, and state it.** A capture
   proves nothing unless the host was in the claimed state. Use
   `emacsclient -s tt-mirror-emu-host -e ...` for e.g. `(minibuffer-depth)` in
   the mirror frame, `vertico--index`, `isearch-string`, buffer text,
   `(key-description (last (append (recent-keys) nil) N))`.
4. **Count keys at two points.** The helper's ack counter is in
   `~/storage/tt-mirror-emu/host/cache/37197.acks`; the host's received keys
   are in `recent-keys`. If the ack counter advanced by N and the host shows
   fewer, the loss is inside the host Emacs, not adb and not the transport.
   Do not conclude "the test tool lost it" without this comparison.
5. **C-g is the sensitive key. After ANY change that touches the helper, host
   hooks, timers, process filters, window sizes or the minibuffer, rerun:**
   - `test-quit-order.sh` (4 checks, burst >= 38/40);
   - emulator: `C-x C-g M-x abc`, 20 times, expect `abc` in the minibuffer;
   - emulator: buffer `hello world`, `C-s h x C-g`, wait, `e`: expect
     `isearch-string` = `he` (same as a plain tty);
   - emulator, with Vertico open: `M-x d e`, wait 1.5 s, `C-g`, wait 1.5 s,
     expect `(minibuffer-depth)` 0; 10 times, all 10. This one caught the
     SIGWINCH fault and is not covered by any script.
   Why it is sensitive: on a tty, a C-g read while Emacs is waiting for a key
   is a key (it closes the minibuffer); a C-g read while any Lisp is running
   (timer, filter, hook, resize handler, emacsclient request) is only a quit
   signal, which prints `Quit` and leaves a minibuffer open, and discards
   queued input. A quit raised inside `post-command-hook` is swallowed and the
   hook function removed. So: never inject keys into the host; keep host Lisp
   short; bind `inhibit-quit` around any `input-pending-p` in a hook.
6. **Do not poll with emacsclient in the 300 ms before sending C-g**, and do
   not poll while keys are in flight. The poll itself eats the quit and makes
   the test fail for its own reason.
7. **Compare on/off when a new feature is suspected.** Override the new
   function with advice returning nil on the emulator host, interleave
   off/on trials with identical reset steps, and compare counts. That located
   the TT-8 fault in six trials.
8. **For a swallowed quit, get the backtrace**: set `debug-on-quit` t with
   `debugger` bound to a function that stores `(backtrace)` in a variable and
   returns, send the key, read the variable, restore both.
9. **Reset between trials without relying on the thing under test**: e.g.
   `(run-at-time 0 nil #'abort-recursive-edit)` in the mirror frame, then wait
   1.5 s. A failed trial otherwise poisons the next one.
10. **Suites and gates for every commit**: `test-frame-routing.sh` (2),
    `test-selection-order.sh` (4), `test-quit-order.sh` (4),
    `test-phoneclient.sh`, `test-mirror.sh` (7), `test-relay.sh` (226),
    `test-agency.sh` (11), ERT `test-native-relay.el` + `test-completion.el`
    (42 at `91d6b770`); `futon4/dev/check-parens.el`, byte-compile without new
    warnings, `python3 -m py_compile phoneclient`, `bash -n`,
    `git diff --check`. Report reruns and what failed before the clean run.
11. **Report what was not run.** "Could not make it sound", with traces, is a
    better answer than a mechanism that passes its own test.

## Closure ledger (codex-43, 2026-12-20)

The residual sequence is closed in order.  Evidence below names the durable
commit or retained artifact rather than relying on the session transcript.

1. TT-9: `d179a377`, `e835628b`, `7a43eb61`, `8d9d6b3f`, `e74632aa`;
   `tt9-*.png` in `~/storage/tt-mirror-emu/parity/`.  The final sensitive-key
   rerun observed `C-x C-g M-x abc` 20/20 with a 1.5 s observation window,
   isearch state `(" Isearch" "he" "hello world")`, and Vertico close 10/10.
2. Theme and line numbers: `bf3af3a8`; `tt10-theme-lines.png`.
3. Line mode: discovery `d78ddef0`, host `65a8d649`, phone `f171e7dc`, re-arm
   `d42419f6`; `tt11-line-rearm.png` and `tt11-line-latency.tsv`.  The shaped
   150 ms RTT run measured 21.7 ms median, 43.5 ms p90, 111.5 ms max; both
   line mode subsequently became the default for eligible REPL and minibuffer
   regions; drafts remain off by default.
4. Screen use: `90f317b7`; `tt12-screen-use-cold.png`, 165x37 with 35 body rows.
5. Non-ASCII: `2c8b78ce`; `tt13-unicode-fonts.png`.  CJK, box drawing and
   private-use glyphs render; colour emoji remains unsupported by the tested
   Android Emacs sfnt backend and is retained as a parity gap.
6. Tap placement: `a52ba001`; `tt14-tap-point.png`, with host point read back
   at the tapped cell.
7. Rechecks and state boundaries: `1fb20a9d`; `tt15-*.png`.  Isearch/region,
   hscroll and Emacs 29 password masking were rechecked.  Display-masked
   password text is excluded from `:input-region`, only the keyboard owner may
   resize, live-but-unpublished identity entries are pruned, and the README
   limit list now agrees with the implementation.
8. Sound parity rerun: `3f31ed3d`, `9f01043e`, `52160f16`, `891f7a43`;
   `~/storage/tt-mirror-emu/parity/{01..18}-*-mirror.png`, paired tty captures,
   and `host-state.tsv`.  Both surfaces are 165x37.  The 2,000-character paste
   readback is `(2000 t t)`.  Remaining gaps are listed in `emu/PARITY.md`.
9. Phone2 and desk deployment: host and phone sources are pinned as
   `1fb20a9d`; Phone2's `receipt.el` reports connected keyboard ownership,
   native projection and drafts disabled.  `phone2-final-key.png` accompanies
   host buffer readback `"q"`.  The live key temporarily selected mirror frame
   F36; frame F30 was restored and `current-message` cleared.

Final gates: frame routing 2, selection ordering 4, quit ordering 4,
phoneclient 10, mirror 7, relay 228, Agency 11, and combined ERT 59 passed.
The first six Agency attempts failed before a local hello under load; a
diagnostic wait established all 11 behaviours, and the unchanged script then
passed 11/11.  Paren checking, warning-free byte compilation, Python compile,
shell syntax and `git diff --check` passed.

## Limits for agents

No sudo. Private daemons, ports and cache directories only. Leave phone2
alone unless Joe says otherwise. Do not edit Joe's init files. No amend, no
stash; commit only your own paths. One behaviour per packet; discovery
separate from implementation.
