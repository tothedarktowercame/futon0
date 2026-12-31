# M-teletype-switchover: build spec for leaving Termux + mosh + tmux

Date: 2026-12-20.  Written by claude-70 with Joe (voice session).
Status: OPEN — DRAFT; packet list amended with claude-69 2026-12-20.  Owners in
`E-teletype-switchover-readiness.md`.  Joe's open questions at the end.

## Goal

Joe moves his daily phone work from Termux + mosh + tmux (`eg` sessions, one
Zone frame per tmux session) to teletype: Android Emacs as the terminal onto
Zone's Emacs (`contrib/teletype/tt-mirror-terminal.el` and
`tt-mirror-host.el`).  Joe, 2026-12-20: "the frame control is the key issue
... we still need all of the other Teletype features to exist before I'm going
to be prepared to switch over."

Termux stays installed as a library (ssh for the tunnel, curl, the shared uid
that lets Zone install files), not as the screen Joe works in.

## Scope

In: frame control (F), the daily gaps listed under G, finishing voice (V),
deployment to phone1 and the desk host (D), and the switch-over checklist.

Out: process migration between Emacsen (D2 section 10, explicitly out of
scope); more than one keyboard owner at a time; web or recorder embodiments
of the protocol; anything Termux does that Joe does not name in answer to
open question 1.

Time box: priority high; about 25 hours of agent work (F about 15, G about 6,
V and D about 4), plus Joe's day of inhabitation.  If F0 shows frame control
needs more than half of that, split F into its own mission before building.

Exit: the switch-over checklist below holds and Joe has switched; or Joe
stops it.  Checkpoints are appended at the end, one per closed packet group.

## Where things stand (2026-12-20)

- Native frame projection D2a-g is done (`holes/D2-tt-mirror-native-frame-projection.md`):
  Zone windows become real Android windows, the Zone minibuffer is the
  phone's minibuffer, line mode is on for REPL and minibuffer input.
- The review residuals are closed (`holes/E-tt-mirror-residual.md`, closure
  ledger by codex-43): theme and line numbers, screen use 165x37, CJK and box
  drawing, tap places point, parity rerun of 18 steps.
- Line mode under host grants (claude-69, `3ca5edb8`..`31c0de5d`): phone1 is
  cut over and attached to Joe's Zone Emacs as his primary UI; 110 WPM typing
  with corrections correct in two runs, medians 91-132 ms.  Phone1 runs the
  terminal at `31c0de5d` and native-frame at `8add8b89` (`site-lisp/SOURCES.txt`);
  Joe's main Emacs runs the host from `~/storage/tt-mirror-deploy/3ca5edb8/`.
  Phone2 never got line mode (`futon4a-together.el` missing); see D3.
- Voice works in Android Emacs (voxterm `9ced990` .. `5cb0e68`): the Mic
  button in the extra-keys row turns on always-listening, "rocket" sends,
  "Emacs Claude 69" and other spoken commands run on Zone
  (`voxterm/voxmic.el`, `voxterm/voxterm-commands.el`).  Taps on extra-keys
  buttons needed a fix in `emacs-extra-keys` (`9ff0deb`, phone2 clone only,
  not pushed).
- **The gap that blocks switching:** one host frame per host Emacs
  (README-teletype, "Not yet").  Today Joe's six Zone frames are F1 (daemon),
  F29/F30/F33/F37 (tmux `e5`/`e6`/`e7`/`e1`, each shown through mosh) and F36
  (the teletype host frame).  The phone can show only F36.  D2 already names
  the missing piece: "A host identifies one Emacs instance and publishes its
  available frames", and observations carry `frame-id`.

## Packets

One behaviour per packet; discovery separate from implementation; emulator
first (`contrib/teletype/emu/`), phone2 over the real tunnel second, Joe's
desk host last.  Each packet names its acceptance test before code.

### F -- frame control (the blocker)

**F0 discovery (no code).**  Read `tt-mirror-host.el` and
`tt-mirror-native-frame.el` and answer, with file:line evidence:
1. Which host state is per-frame and which is global today (helper pty,
   token, keyboard owner, snapshot timer, id tables, line-mode grants)?
2. One `phoneclient` pty per mirrored frame, or one pty that changes frames?
   The pty is what makes keys arrive "from" a frame (README, "The right
   frame"), which suggests one per frame; confirm or refute.
3. Protocol: what a FRAMES list record and an ATTACH (frame-id) request need,
   and whether ATTACH can replace the projection in place using D2c's
   transactional topology path.
4. Can the host mirror an *existing* tty frame (one of Joe's tmux frames), or
   only frames it creates?  Expected answer: only its own; then F6 matters.
Output: a decision note appended here.  Acceptance: Joe or the reviewer can
check each answer against the cited lines.

**F1 host frame registry.**  `tt-mirror-host-new-frame NAME`,
`-list-frames`, `-close-frame`: several mirrored frames in one host Emacs,
each with a stable short name (not the F-counter) and its own helper.
Acceptance: batch test creating three frames, sending a key to each, and
reading back that each key ran in its own frame; closing one leaves the others
serving.

**F2 attach by frame id.**  The phone receives the FRAMES list and can
switch its projection to another host frame without reconnecting.
Acceptance (emulator): attach to frame A, type, switch to B, type, switch back
to A: host readback shows each text in its own frame; the phone's window tree
after each switch equals the host's; a failed switch leaves the previous
projection intact (D2c rollback); on a phone with line mode, a switch ends
any open grant first, so rollback cannot leave a dangling grant (same class
as `8add8b89`).

**F3 phone commands.**  `M-x tt-mirror-select-frame` with completion over
frame names, a key binding, the frame name in the phone's mode line, and an
extra-keys button that cycles frames.  Acceptance: emulator taps, using
`extra-keys-touchscreen-begin` (real taps), not Lisp calls.

**F4 voice.**  voxmic.el handles "Emacs frame NAME" on the phone by calling
F3, before anything is sent to Zone; delete `voxterm-commands--frame` (its
docstring already says so).  Acceptance: `test_voxmic_rules.el` cases plus
one spoken switch on phone2.

**F5 dictation follows the attached frame.**  On 2026-12-20 the dictation
target moved to F30 because another terminal on F30 had the newest input.
With phone keys arriving through the attached frame's pty, the selected frame
should follow the phone.  Acceptance: switch frames on the phone, dictate,
read back which REPL received it; repeat with a desk terminal typing into
another frame meanwhile.

**F6 agent frames are teletype frames.**  Replace `eg`'s tmux sessions for
agent work: a command that opens an agent REPL in a new mirrored frame named
after the agent ("claude-70").  Acceptance: Joe's usual morning layout built
from the phone alone.

### G -- remaining gaps Joe will hit daily

**G1 emoji (discovery first).**  Colour emoji draw as boxes (Android Emacs
sfnt backend).  Joe's own marks use emoji (🗣 dictation, 🚀, 🖖), and agent
replies carry them.  Find out whether a monochrome emoji font (Noto Emoji,
non-colour) in the fontset is enough.  Acceptance: the 象 mark table and 🗣
line render on the emulator and phone2.

**G2 echo outside a grant, against a mosh baseline.**  Under a line grant
DEL, M-DEL, M-b and M-f are already local line edits (`3ca5edb8`), measured on
the real tunnel.  Missing: a mosh baseline for the same typing script, and
echo for motion and completion outside a grant.  Build only what the
comparison shows is slower than mosh.

**G4 first keys in a new minibuffer; host pauses.**  The first one or two keys
in a fresh minibuffer take 0.5-0.8 s while the grant is set up, and Joe's Zone
Emacs stalls 1-1.7 s with no snapshots (the remaining p90 spikes).  Measure
the stalls first.

**G5 network change.**  Checklist item 5.  A grant lost on reconnect keeps
its text (kill ring, `*tt-mirror lost lines*`, `3ca5edb8`); reconnect time and
keys typed during the switch are untested.  Acceptance: wifi to mobile on
phone1 mid-sentence, no typed text lost.

**G3 touch.**  Drag scrolling, long press, taps on completion candidates.
One packet each, in Joe's order of use.

### V -- voice, finishing

**V1 persistence.**  Load `voxterm-commands.el` automatically on Zone (it is
loaded by hand in the running daemon today).  Needs Joe's choice: a `require`
in `voxterm.el` or a `load` in his init.

**V2 reazon constraints (after F2).**  Express "the frame being looked at",
"where an agent's REPL is shown" and "which frames this terminal can reach"
as reazon relations over a snapshot of facts, as
`futon3c/emacs/turn-stepper-invariants.el` does; command parses become
queries whose failures say why.

### D -- deployment

**D1 phone1 cutover** as staged in `contrib/teletype/PHONE1-CUTOVER.md`, then
the voxmic files (`bin/voxrec` built by `voxterm/android/build.sh`,
`site-lisp/voxmic.el`, `.netrc`, the extra-keys fix) on phone1 as on phone2.

**D2 host in Joe's main Emacs** at the version that passes F and G.  Today it
loads from a storage copy (`~/storage/tt-mirror-deploy/3ca5edb8/`); D2 decides
one deploy path, and F packets are tested against that same host.

**D3 phone2 catches up**: the same site-lisp set as phone1, with
`SOURCES.txt`, after Joe allows a restart of phone2's Emacs.

Owners and in-flight work: `E-teletype-switchover-readiness.md`.

## Switch-over checklist (for Joe to confirm)

Joe switches when all of these hold on the phone he carries:

1. Every frame he works in is reachable from the phone, by key, tap and
   voice (F1-F4), and new agent frames open from the phone (F6).
2. Dictation lands where he is looking (F5).
3. Emoji and the 象 marks are legible (G1).
4. Editing latency over the real tunnel is no worse than mosh by his own
   judgement (G2 measurement).
5. The tunnel survives a network change (wifi to mobile) without losing
   typed text; today's reconnect is 15 s.
6. One full working day on the phone with no fallback to the Termux screen.

## Open questions for Joe

1. Is the checklist above complete?  What else does Termux + mosh give you
   daily that teletype must match (shells, scrollback, copy/paste between
   apps, notifications, ...)?
2. Frame names: agent names ("claude-70"), short numbers, or both?
3. One phone frame that switches between Zone frames (like tmux
   switch-client), or one Android frame per Zone frame?  F2 assumes the first;
   the second can follow.
4. Who builds: these are Codex-sized packets (one behaviour each) with
   claude-70 reviewing, unless you want them done here.
