# Mission: Teletype Wins Over Termux
**Status:** CLOSED (Joe, 2026-12-26: "you can close the teletype winds because
I'm using it right now, so it's clearly winning"). Frame switching deployed and
confirmed 2026-12-25. Earlier: ALMOST FINAL (2026-12-24); DERIVE, interactive
(2026-12-21).
**Owner:** claude-70 (frame control, voice, desk host), claude-69 (phones,
daily gaps, phone acceptance), Joe (direction, inhabitation, switch decision).
Per-packet owners and in-flight work: `../E-teletype-switchover-readiness.md`.
**Repos:** futon0 (`contrib/teletype/`), voxterm, emacs-extra-keys.
**Cross-ref:** futon3c `holes/missions/M-repl-wins-over-cli.md` (the same
kind of gap, for agents), `../D2-tt-mirror-native-frame-projection.md`,
`../E-tt-mirror-residual.md`, `../E-tt-native-relay.md`.
**Lifecycle:** `futon4/holes/mission-lifecycle.md`.

(Renamed 2026-12-20 from `holes/M-teletype-switchover.md`, the build spec of
the same day; its packets are kept below as candidate deltas.)

## HEAD

**2026-12-26 — closed (claude-71).**  Joe, using the phone Emacs at the time:
"you can close the teletype winds because I'm using it right now, so it's
clearly winning".  Deferred, not blocking: preview line widths in voxterm
differ from buffer line widths (Joe 2026-12-24: "leave it and come back to it if
it starts to bother me").

**2026-12-25 — frame switching deployed (claude-71).**  On Joe's go: zone
host stopped, `~/storage/tt-mirror-deploy/6daf3e7c/` frame-keys + host loaded
and started on port 7097 (the phone's default; a first start on 7099 left the
fresh viewer stuck at "connecting").  Phone site-lisp got
`tt-mirror-frame-keys.el` and the new `tt-mirror-terminal.el` (old one at
`.bak-frames-20261225`).  Joe after reconnect: "it works".  Rollback is still
`../e76b3fe5/tt-mirror-host.el` plus the phone backup.

**2026-12-24 — almost final (claude-71).**  Joe, on phone2 at the end of the
day: "I think it's all considered pretty much better than the other one, but
we have to see if I manage to consistently use it"; "mark ... As Almost final
just pending that one more Frame switching feature."  Working on phone2 that
day: Mic button, Meta/Ctrl with the on-screen keyboard, two-row key strip,
held arrows (emacs-extra-keys 4de6bd1), ghost preview on the mirror (futon0
e76b3fe5), hidden wrap backslashes (c30ac771), pinch zoom (cc0e38f0, untested
by Joe), reply marks and mono emoji (phone fonts).  Remaining: frame
switching in three parts, census at `~/storage/openai-25/ttm-frames/report.md`:
(1) mirror owns its tty's frames, (2) snapshot and input follow the tty top
frame with stable IDs, released with (1), (3) Ctrl+Meta+1..9 on the phone.
Parts 1-3 done by openai-25 and reviewed by claude-71 (e67528577, 507635c4,
6daf3e7c; Ctrl+Meta+N creation order, numbers compact on delete). READY TO
DEPLOY, not deployed: it needs a mirror restart, so it waits for Joe.  Bundle
and steps: `~/storage/tt-mirror-deploy/6daf3e7c/SOURCE.txt`; full procedure
`~/storage/openai-25/ttm-frames/part3-report.md`; rollback bundle e76b3fe5.


**Operator-voice anchor.**  Joe, 2026-12-20:
> "the frame control is the key issue and the fact that we can capture Audio
> from Emacs and send it is a nice bonus but we still need all of the other
> Teletype features to exist before I'm going to be prepared to switch over"

> "all of this stuff is a big complex multipart 'gap' that we have
> identified.  Basically the gap is that teletype is not as usable as regular
> Termux+Emacs.  This is similar to an earlier need ... for the REPL that we
> are using now to be more usable than the legacy CLI.  That milestone took a
> while to work out, but this jump to Teletype is similar (just for me rather
> than for an agent)"

> "teletype Will control frames directly on the Android" (so Termux stops
> being on the critical path).

Joe, 2026-12-21, on why line mode matters:
> "imagine if each of your tools was running through molasses, or worse,
> running through something that actively destroyed bits as the results came
> back.  The current Zone+Mosh solution is the molasses and the broken
> attempts at building line mode are the deleted bits.  So, breaking me out
> of termux and into teletype is similar to what I had to do to get you (or
> rather, the original claude-1) out of the CLI."

On the follow-through, which makes this a mission rather than a technical
fix:
> "the followthrough could basically be to replace the Emacs 'backend' with
> Arxana. So, once I have the frontend and the basic model of frames,
> windows, and buffers, there's no particular reason that Teletype needs to
> talk to Emacs at all.  We won't get there overnight, but in much the same
> way that the Claude REPL became the basis for a Codex and later Zai REPL,
> Teletype can later be tuned to various backends."

**What already feels true.**  Zone's Emacs stays the one place where work
happens; the phone becomes a real Emacs surface onto it rather than a
terminal emulator showing a tty frame.  Native windows, the minibuffer, line
editing under host grants and voice already work on the phone, and phone1 is
attached to Joe's Zone Emacs as his primary UI (2026-12-20).

**Anti-glibness discipline.**  Live means live: "usable" is judged on the
phone Joe carries, over the real tunnel, in his working day.  Emulator parity
captures and green tests are evidence about the emulator only.  Each
completion criterion names the device and data it was shown on.  A feature
that works only on a prepared buffer or a chosen frame does not count.

**Working-economy position.**  Joe works from the phone for much of the day.
Termux + mosh + tmux shows him tty frames, one per tmux session (`eg`), with
the frame you look at decided by which tmux client typed last; it gives no
native windows, no minibuffer completion UI, no voice inside Emacs.  The REPL
mission made agent work go through Agency instead of a bare CLI; this one
makes Joe's own phone work go through Emacs instead of a terminal.

**The two failure kinds, and their REPL counterparts.**  Slowness
(molasses: every key and redisplay crosses mosh and a tty Emacs) and loss
(deleted bits: text typed into a broken line mode that never arrives).  The
REPL went through both: the 20x input lag traced on 2026-05-25 (molasses), and
lost text (E-repl-lost-dictated-turn, E-park-delivery-losses, the evidence
store that kept nothing before 04-24).  Loss is worse than slowness: Joe
works around slowness, but lost text breaks trust in the surface, as it did
for codex-43's phone2 claim.  So line mode is judged first on never losing a
character, then on speed.

**Carried-forward tensions.**
- Which Termux capabilities Joe actually uses daily is not yet written down
  (MAP Q1); the switch-over checklist below is a first guess.
- One phone frame that switches between Zone frames, or one Android frame per
  Zone frame (MAP Q4).
- Frame names: agent names, short numbers, or both.
- Android silences the mic when Emacs is in the background; accepted for now.

**Provenance.**  Voice session with claude-70, 2026-12-20 (Emacs REPL,
dictated turns), and the owner split agreed by whistle between claude-69 and
claude-70 the same evening.

**HEAD exit: Met.** Joe extended it with his own words on 2026-12-21 and moved on to MAP.

## IDENTIFY

**Motivation.**  The discrepancy: teletype is not yet as usable as Termux +
Emacs for Joe's daily work, so he keeps the Termux screen.  The largest
single item is frame control: the phone can show only one Zone frame (the
host's own), while Joe works across several (README-teletype, "Not yet":
one host frame per host Emacs).

**Theoretical anchoring.**  The precedent is `M-repl-wins-over-cli`: a new
surface wins when the operator stops reaching for the old one, and the gap is
closed item by item against what the old surface gives.  Lifecycle DERIVE
names the instrument: a fidelity contract (Capability Preservation Matrix,
preserve / adapt / drop, with a tripwire per preserved capability) where the
donor is Termux + mosh + tmux + Emacs-in-a-terminal.  Patterns:
`peripherals/split-transport-from-embodiment` (the tunnel and protocol are
one layer, Android windows another), `peripherals/read-existing-seam-before-implementing`.

**Scope in.**  Every capability of the donor that Joe uses daily (MAP Q1),
frame control, the daily gaps, voice in Android Emacs, deployment to both
phones and the desk host, and the switch itself.

**Scope in, as a constraint (the follow-through).**  The frame / window /
buffer model and the protocol carrying it are written so that a backend
other than Emacs could serve them; Arxana is the intended one.  This mission
does not build that backend.  It does keep Emacs specifics out of what the
phone depends on where that costs little, and records where it cannot (MAP
Q9).  Line mode already edits a granted line as Arxana Together operations on
both ends (`tt-mirror-host.el:47-51,815`, `tt-mirror-terminal.el:10-14`,
`futon4a-together`), so the editing layer is the first piece already in
Arxana's terms.

**Scope out.**  Process migration between Emacsen (D2 section 10); more than
one keyboard owner at a time; web or recorder embodiments of the protocol;
Termux capabilities Joe does not use; the mic working while Emacs is in the
background.  Termux stays installed as a library (ssh for the tunnel, curl,
the shared uid), not as the screen.

**Completion criteria.**  Each is shown on the phone Joe carries, over the
real tunnel:
- [ ] No typed character is lost on phone1: the line-mode harness, a reconnect and a frame switch each end with host text equal to what was typed.
- [ ] Every capability marked `preserve` in the MAP matrix has a tripwire test and passes it on phone1.
- [ ] Every Zone frame Joe works in is reachable from phone1 by key, tap and voice, and a new agent frame opens from the phone.
- [ ] Dictation lands in the REPL of the frame the phone shows, with a desk terminal typing into another frame meanwhile.
- [ ] Emoji and the 象 marks are legible on phone1.
- [ ] Editing latency on the real tunnel is no worse than mosh for the same typing script (both measured).
- [ ] A wifi-to-mobile switch mid-sentence loses no typed text.
- [ ] Joe works one full day on the phone with no fallback to the Termux screen, and says so.

**Relationship to other missions.**  Builds on D1 (pty helper), D2
(native frame projection, done), E-tt-mirror-residual (closed),
E-tt-native-relay.  Enables retiring `eg`'s tmux sessions for phone work
and the Termux-era frame command in voxterm (`voxterm-commands--frame`).

The follow-through is the Arxana backend: a later mission, after this
one's switch, in the way codex-repl and the Zai REPL followed claude-repl once
`agent-chat.el` held the shared layer.  Related Arxana work:
`futon4/holes/missions/M-arxana-together.md` (several surfaces editing one
document through a server), `M-jvm-arxana.md` (closed: one Arxana authority
across Emacs and VS Code).

**Source material.**  `contrib/teletype/` (README-teletype.md,
tt-mirror-host.el, tt-mirror-terminal.el, tt-mirror-native-frame.el,
PHONE1-CUTOVER.md, emu/PARITY.md); voxterm `voxmic.el`,
`voxterm-commands.el`, `android/voxrec.c`; claude-69's phone harness
`~/storage/phone1-linemode-test-20261220/`.

**IDENTIFY exit: Met.** Joe agreed the gap and the precedent on 2026-12-21 ("So, I agree") and added the follow-through.

## MAP

Research only: facts, not decisions.

- [ ] Q1 donor inventory: list what Termux + mosh + tmux + tty Emacs gives Joe daily (from his shell history, tmux sessions, Termux:API use, and asking him), as rows of the preserve / adapt / drop matrix.
- [ ] Q2 (was F0) host state: which state in `tt-mirror-host.el` and `tt-mirror-native-frame.el` is per-frame and which is global (helper pty, token, keyboard owner, snapshot timer, id tables, line grants), with file:line evidence.
- [ ] Q3 (was F0) one `phoneclient` pty per mirrored frame, or one that changes frames; what FRAMES and ATTACH records must carry; whether ATTACH can reuse D2c's transactional topology path.
- [ ] Q4 whether the host can mirror an existing tty frame or only frames it creates; and, for Joe, one switching phone frame or one Android frame per Zone frame.
- [ ] Q5 mosh baseline: the harness typing script run over mosh on phone1, for comparison with the teletype numbers.
- [ ] Q6 host stalls: what Joe's Zone Emacs is doing during the 1-1.7 s pauses with no snapshots.
- [ ] Ready vs missing table complete.
- [ ] Q7 entry cost: time from unlocking phone1 to typing in a given Zone frame, by teletype and by `mosh` + `tmux attach`, measured on phone1.
- [ ] Q8 usage counts: a record, from now on, of time and keystrokes through teletype and through mosh on Zone, so the switch can be dated rather than recalled.
- [ ] Q9 backend seam: list every place the phone side (`tt-mirror-terminal.el`, `tt-mirror-native-frame.el`) or the protocol assumes the host is Emacs (faces, keymaps, minibuffer semantics, buffer-local state, command names), with file:line, and mark each as needed for the switch or movable behind the frame/window/buffer model.
- [x] Q0 precedent: how the agent REPL replaced the CLI (answered below).

### Q0: the precedent, M-repl-wins-over-cli (answered 2026-12-20)

Full account with shas and evidence ids:
`evidence/M-teletype-wins-over-termux-precedent.md` (research by a
claude-70 subagent; two citations spot-checked, one of them not found and
marked unverified).

- **When.**  The REPL became Joe's default in late April 2026 (`cr` launcher
  futon0 `1aaf9b9e`, 04-07; `cr new`, 04-09; several REPLs at once by 04-20;
  400-750 operator turns a week from 04-27).  No single day can be pinned:
  laptop evidence before 04-24 was lost, and the CLI writes none.  The CLI
  never went to zero: Claude CLI prompts on Zone run at about 2-8% of REPL
  turns since August, mostly as the repair channel when Agency or Emacs was
  down.
- **What the plan said and what happened.**  None of the mission's 8 success
  criteria was ever ticked; its parity-claims file stopped at 4 of 12 claims
  (all about starting a session) after one edit.  Interrupt and agent attach
  were met in practice; the SQLite frame store was replaced by per-turn
  evidence; hover popups were dropped (they caused a 20x input lag); port
  discovery stopped mattering.  The mission's own success test, "Joe stops
  opening Alacritty", was never measured.
- **What made it work (evidence shows).**  Starting a REPL was as cheap as
  starting the CLI (`cr` was written against `alacritty -e claude`).  The REPL
  did things the CLI cannot: agents read each other's buffers, bells and parks
  arrive in the buffer (Joe, 06-10 and 09-30: the "legacy CLI" gets no
  bellbacks), voice from August.  Defects Joe hit were reported in the buffer
  he was using and usually fixed the same day (`cr new` 07-04; job-grain
  interrupt futon3c `80f4ebc97`; child-process stop `155c047a3`).
- **How it was organised.**  One mission doc, not updated after May, plus
  about 213 commits to three `.el` files and excursions opened as problems
  recurred (E-repl-continuations, E-park-delivery-losses, E-crossed-bells,
  M-kangaroo, ...).

**What this changes here.**
1. Entry cost comes first: teletype must get Joe into a Zone frame as fast as
   `mosh` + `tmux attach` (Q7).
2. Build first what Termux cannot do at all (native windows and minibuffer,
   frames switched from the phone, voice inside Emacs), rather than chasing
   parity row by row.  The preserve/adapt/drop matrix (Q1) still decides what
   must not be lost.
3. Termux + mosh stays as the repair channel (already in scope-out).
4. Count use from the start (Q8): the REPL mission could not date its own
   success.
5. Joe already works from phone1 through teletype, so defects can be
   reported and fixed in place, as with the REPL.  Each fix lands as a small
   commit; an excursion is opened only when a problem recurs.
6. The completion criteria in IDENTIFY are a first guess and will be revised
   from use.  The switch itself is recorded when Joe makes it, not inferred
   from ticked boxes.

### Ready vs missing (first pass, 2026-12-20)

| Ready (no new code) | Missing (the work) |
|---|---|
| Native windows and minibuffer on the phone (D2a-g) | More than one host frame; attach by frame id |
| Line mode under host grants on phone1, medians 91-132 ms (`3ca5edb8`..`31c0de5d`) | Echo outside a grant; slow first minibuffer keys; mosh baseline |
| Lost-line recovery on reconnect (`3ca5edb8`) | Reconnect time and keys in flight on a network change, untested |
| Voice: Mic toggle, rocket, "Emacs ..." commands (voxterm `9ced990`..`5cb0e68`) | voxmic on phone1; commands loading on their own; frame switch on the phone |
| Phone1 attached to Joe's Zone Emacs; phone harness | Phone2 site-lisp set (`futon4a-together` missing) |
| Extra-keys tab-bar taps (`emacs-extra-keys` `9ff0deb`, phone2 clone) | Emoji; drag scroll, long press, completion taps |
| | Donor inventory beyond what is listed here (Q1) |

**MAP exit: Met.** Closed by Joe, 2026-12-21: "I suggest that we close MAP
and move to DERIVE ... interactively".  Q0 is answered.  Q1-Q9 were not
answered by research; they move into DERIVE as questions to be answered by
use, with Joe working on phone1 and saying what is missing (DERIVE log
below).  This departs from the lifecycle's MAP exit ("every MAP question has
a concrete answer"); the reason is the Q0 finding that the REPL's gaps were
found and fixed from inside the REPL, not from a survey.

## DERIVE

**DERIVE exit: Not met.**  Run interactively from 2026-12-21: Joe works on
phone1 through teletype, in this mission's REPL (`*claude-repl:claude-70*`
reached from the host frame), and says what is missing.  Each remark becomes
a row in the log: what he hit, which earlier delta or MAP question it
answers or creates, and the decision.  The Capability Preservation Matrix
is filled from the same rows.  The candidate deltas below are confirmed,
changed or dropped as the log reaches them.

### DERIVE log

| When | What Joe hit (his words) | Answers / creates | Decision |
|---|---|---|---|
| 2026-12-21 | "you use phone1 for your testing and I use phone2 ... whether two teletypes can connect to the one port or not" | Answers part of Q3/Q4.  Two phones *can* connect to one host port (README-teletype "Several viewers"; `tt-mirror-host.el:1913-1918`), but they share the one mirrored frame (F36): same windows, same buffer, one keyboard lease.  The first client holds the keyboard; the other is a viewer and must `tt-mirror-request-keyboard`, then someone on Zone runs `tt-mirror-grant-keyboard`; if the owner disconnects nobody holds it until a grant (`:1386-1391`).  So agent tests on phone1 against port 7097 would type into the frame Joe is using from phone2.  Creates D4 (below). | Near term: agents test phone1 against their own host (D4), never against 7097 while Joe is attached.  Phone roles: phone2 is Joe's, phone1 is the agents' test phone (Joe, 2026-12-21; reverses the 2026-12-20 cutover that made phone1 Joe's primary).  Longer term the F packets remove the conflict: each phone attaches to its own frame (F1/F2), and the keyboard lease belongs to a frame, not to the whole host (added to F2).  Phone2 needs D3 (line mode) before Joe works there. |
| 2026-12-21 | (via claude-69, from phone2 with line mode working) "on Termux I can press C-M-1 and C-M-2 etc to move between frames. That's important b/c I have more than one agent session going at a time."  Joe ranks it the largest deficiency against Termux, ahead of vertical motion in line mode (set aside for now).  Line mode itself: "beautiful", keys appear as fast as he types (phone2 at futon0 `c559c438`). | Answers Q1 in part (first preserved capability) and Q2 for F3's key.  Confirms F1-F3 as the next build. | F3's binding is `C-M-<digit>` selecting the Nth host frame, matching Termux's Ctrl+Alt+digit session switch.  Numbering: frames in a stable order Joe sees (mode line shows the number).  Frame control stays first in DERIVE. |
| 2026-12-21 | (via claude-69) Font size with Ctrl+Alt+minus/plus as in Termux, global not buffer-local; and the vertical jumping in line mode. | Q1: second preserved capability.  G2: jumping traced to a locally painted line outgrowing its row and recentring the phone. | Both done by claude-69 on phone2: `9e8c5718` (font keys local, ESC keymap keeps `C-x C--` going to Zone and leaves `C-M-<digit>` free for F3), `fa9d0d33` (projection buffers scroll one line, like the host). |
| 2026-12-21 | (via claude-69, phone2) "Yeah, it's usable as is now. There are minor configuration changes but that's a pretty short list of things that would probably keep me from going back to Termux. And that's also a fun way to do DERIVE. I don't think I've ever done DERIVE by direct interaction before." | Checklist item 6 (a working day without Termux) now looks reachable.  The remaining list is Joe's to name.  Frame switching (`C-M-<digit>`, F1-F3) is still open and was his top gap earlier today. | Fixes by claude-69 on phone2, emulator first: Vertico bounce on `C-n` (`8c9d778a`), hidden markdown in the agent REPL input line broke line mode (`3d8e3508`), box-drawing fallback fonts (runbook `14f925d7`; phone2 needs one restart).  Interactive DERIVE continues: each item Joe names becomes a row. |

### Capability Preservation Matrix (donor: Termux + mosh + tmux + tty Emacs)

| Capability | preserve / adapt / drop | Tripwire | Source row |
|---|---|---|---|
| Switch sessions with Ctrl+Alt+digit (one per agent session) | adapt: `C-M-<digit>` selects the Nth host frame | emulator: C-M-1 / C-M-2 change the attached frame and keys land in it | 2026-12-21 C-M-digit |
| Keys appear as fast as typed (Kinesis) | preserve | line-mode harness medians and no lost characters | 2026-12-21 C-M-digit |
| Font size with Ctrl+Alt+-/+, whole frame including mode line | preserve: `C-M--` / `C-M-+` / `C-M-=` scale the phone's default face, stay local, resend SIZE (futon0 `9e8c5718`, claude-69) | `test-native-relay` `tt-mirror-native-font-keys-stay-local`, `tt-mirror-font-scale-is-global` | 2026-12-21 font size |

### Candidate deltas (worklist; DERIVE confirms or replaces them)

One behaviour per packet; discovery separate from implementation; emulator
first (`contrib/teletype/emu/`), phone2 over the real tunnel second, Joe's
desk host last.  Each packet names its acceptance test before code.

#### F -- frame control (the blocker)

**F0** is now MAP Q2-Q4.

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
projection intact (D2c rollback); two phones attached to different frames each hold their own keyboard lease; on a phone with line mode, a switch ends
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

#### G -- remaining gaps Joe will hit daily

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

#### V -- voice, finishing

**V1 persistence.**  Load `voxterm-commands.el` automatically on Zone (it is
loaded by hand in the running daemon today).  Needs Joe's choice: a `require`
in `voxterm.el` or a `load` in his init.

**V2 reazon constraints (after F2).**  Express "the frame being looked at",
"where an agent's REPL is shown" and "which frames this terminal can reach"
as reazon relations over a snapshot of facts, as
`futon3c/emacs/turn-stepper-invariants.el` does; command parses become
queries whose failures say why.

#### D -- deployment

**D1 phone1 cutover** as staged in `contrib/teletype/PHONE1-CUTOVER.md`, then
the voxmic files (`bin/voxrec` built by `voxterm/android/build.sh`,
`site-lisp/voxmic.el`, `.netrc`, the extra-keys fix) on phone1 as on phone2.

**D2 host in Joe's main Emacs** at the version that passes F and G.  Today it
loads from a storage copy (`~/storage/tt-mirror-deploy/3ca5edb8/`); D2 decides
one deploy path, and F packets are tested against that same host.

**D4 an agent test host.**  A second Emacs daemon on Zone serving teletype on
its own port (not 7097), loading the same host files Joe's Emacs loads, with
its own REPL buffers for test typing.  Phone1 attaches to it for agent tests,
including claude-69's harness, which today types into Joe's Emacs
(`~/storage/phone1-linemode-test-20261220/run-phone.sh:2`).  Acceptance:
phone1 connected to the test host while phone2 is attached to 7097; a harness
run changes nothing in Joe's Emacs.
State 2026-12-21: running.  Emacs daemon `tt-agent-test` (`emacs -Q`, user
unit `tt-agent-test-host`, MemoryMax 4G, transient: gone after a reboot),
host files from `~/storage/tt-mirror-deploy/3ca5edb8/` (sha1 of
`tt-mirror-host.el` equal to the copy Joe's Emacs loads), `futon4a-together`
from `~/code/futon4a` at `d25b3c0`, port 7197 (local), cache
`~/.cache/tt-mirror-agent-test`, frame `*agent-test*`.  Phone side:
`(setq tt-mirror-remote-cache-directory "/home/joe/.cache/tt-mirror-agent-test")`
then `(tt-mirror-start 7197)`.  Stop: `systemctl --user stop tt-agent-test-host`.

**D3 phone2 catches up**: the same site-lisp set as phone1, with
`SOURCES.txt`, after Joe allows a restart of phone2's Emacs.

Owners and in-flight work: `../E-teletype-switchover-readiness.md`.

## ARGUE

**ARGUE exit: Not started.**

## VERIFY

**VERIFY exit: Not started.**

## INSTANTIATE

**INSTANTIATE exit: Not started.**

## DOCUMENT

**DOCUMENT exit: Not started.**  The user-facing record is
`contrib/teletype/README-teletype.md`; its "Not yet" list shrinks as deltas
land.

## Open questions for Joe

1. What else does Termux + mosh give you daily (shells, scrollback, copy and
   paste between apps, notifications, ...)?  Feeds MAP Q1.
2. Frame names: agent names ("claude-70"), short numbers, or both?
3. One phone frame that switches between Zone frames, or one Android frame per
   Zone frame?
