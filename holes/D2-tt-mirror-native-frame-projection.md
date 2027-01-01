# D2: project a remote Emacs frame as native local windows

Date: 2026-12-15.  Design discovery following the first Android-native relay
excursion.  This note proposes a data model and migration sequence; it does not
authorize implementation or change the current deployed mirror.

## Conclusion

The current terminal renderer uses one local buffer, `*tt-mirror*`, as a
backing store for every visible row of a Zone frame.  That was a useful first
transport, but it is the wrong long-term object model.  It flattens Zone's
frame, window tree, displayed buffers, mode lines, and minibuffer into one text
object and then reconstructs their distinctions with coordinates.  The
recurring doubled mode lines, sideways scrolling, window-command ambiguity,
and minibuffer-message leak are consequences of that flattening.

The next renderer should project a Zone frame into an actual Android Emacs
window tree.  Each remote leaf window is represented by one local projection
buffer shown in one real Android window.  The Android minibuffer represents
the Zone frame's minibuffer/echo area.  `*tt-mirror*` may remain as a controller
or compatibility buffer, but it must no longer pretend to be a frame.

Zone remains authoritative.  Android projection buffers are render replicas,
not migrated Zone buffers.  This packet does not move processes, Lisp state,
or buffer objects between Emacsen.

The protocol and the Android embodiment are separate layers.  The transport
describes versioned frame/window observations, input events, acknowledgements,
resynchrony and backpressure without mentioning Android frames or buffers.  The
initial embodiment consumes that protocol into a dedicated Android projection
frame.  A future subtree, web view, recorder or noninteractive observer may
consume the same transport without changing its event meanings.

## 1. Correspondence contract

### Object hierarchy and unit crossing the boundary

D2 adds one level above Emacs's existing display hierarchy:

```text
Host -> Frame -> Window tree -> displayed Buffer
```

A host identifies one Emacs instance and publishes its available frames.  A
projection maps one frame on that host to one local Android frame.  Below that
boundary, ordinary Emacs structure applies: the host frame owns its window
tree, and each leaf window displays whichever host buffer that frame assigns.
Frames are never routed through buffers.

The transmitted unit is a versioned observation of one Zone frame:

```text
RemoteFrame {
  frame-id, sequence, dimensions, selected-window-id,
  window-tree, minibuffer
}
```

The observation is complete enough to reproduce the frame's visible structure
and route input, but it is not the frame object and does not claim Lisp object
identity across processes.  Its identity is `(host-id, remote-frame-id)`; a
bare frame id is not globally meaningful.

### What must be preserved

For a complete snapshot at sequence `s`, the Android projection preserves:

1. the parent/child split topology and ordering of the Zone window tree;
2. each leaf's stable remote window identity and displayed buffer identity;
3. its edges, viewport, visible rows, point, and selected status;
4. tab line, header line, mode line, faces, cursor and other supported visible
   chrome as properties of that leaf;
5. the frame minibuffer/echo state as a distinct bottom-area object;
6. the safe editable-region descriptor and acknowledgement state needed for
   local prediction or native editing;
7. which remote window receives a relayed command.

The correspondence holds after a complete snapshot has been applied, or after
all deltas through `s` have been applied in order.  During an unacknowledged
local edit, the affected projection buffer may temporarily contain a local
draft over the last authoritative revision; that divergence must be explicit
in its state and confined to that remote window.

### Declared reductions

The projection does **not** preserve:

- Zone frame, window, buffer, marker, overlay, process or keymap object
  identity;
- undisplayed portions of a Zone buffer unless separately synchronized;
- arbitrary window parameters or display specifications not in the protocol;
- execution of Zone Lisp in Android, or Android Lisp in Zone;
- pixel identity where fonts, glyph metrics or graphical capabilities differ;
- concurrent local mutation of a projection buffer as if it were the Zone
  buffer.

Agreement is visual and interactive at the declared protocol boundary, not an
illusion that two Emacs processes share a heap.

## 2. Native local representation

```text
LocalProjection {
  remote-frame-id,
  applied-sequence,
  selected-remote-window-id,
  remote-window-id -> ProjectionLeaf,
  pending-edits
}

ProjectionLeaf {
  remote-window-id,
  remote-buffer-id,
  android-window,
  projection-buffer,
  viewport-revision,
  input-region-revision
}
```

The renderer owns a dedicated projection root on an Android frame.  It applies
the remote split tree with ordinary `split-window`/`delete-window` operations
and shows one projection buffer in each leaf.  It does not insert divider,
mode-line, header-line or minibuffer rows into another buffer.  Native Emacs
windows draw their own dividers and allocate their own mode/header/tab lines.

Initially, two Zone windows showing the same Zone buffer should use distinct
projection buffers.  That deliberately gives up local buffer-object identity
in exchange for independent viewport, display properties, cursor and draft
state.  Sharing one local backing buffer can be considered later only if three
real cases demonstrate that it is needed and safe.

### Embodiment decision: frame-to-frame projection

Joe's initial model is **jacking in** to the remote Emacs.  D2 therefore uses a
dedicated Android projection frame for each attached host frame: while jacked
in, that local frame's complete ordinary window tree embodies one selected
Zone frame, and its minibuffer embodies that Zone frame's minibuffer/echo area.
This makes ownership explicit and gives topology changes no Android-local
sibling windows to damage.

Jacking in is frame-scoped, not global to Android Emacs.  Other Android frames
remain ordinary local frames, so `find-file-other-frame`, local `eww`, and
other local work coexist with one or more remote projection frames.  Attaching
and detaching a local frame is explicit and reversible.  A newly created Zone
frame does not silently seize a local frame; the operator explicitly attaches
a new or existing Android frame to `(host-id, remote-frame-id)`.

A projection subtree beside local windows is a later embodiment, to be
considered alongside the Emacs-OS extensions rather than smuggled into the
first native renderer.

## 3. Commands and authority

Routing is by target object, not by broad categories such as "navigation" or
"layout":

- A key issued while a projection leaf has focus targets its corresponding
  Zone window unless bound to an explicit Android-local command.
- `M-x list-buffers`, `C-x b`, and ordinary editing remain Zone commands.
- Zone window commands change the remote window tree; the next snapshot makes
  the Android projection tree match it.  Thus codex-24 and codex-23 can appear
  side by side exactly as they do on F7.
- Android-local window operations use an explicit local prefix or mode and
  operate outside the remote projection contract.
- Selecting a projection leaf sends or queues a remote-window selection before
  a following host command when the remote selection differs.

The existing hard-coded `C-x 0/1/2/3` phone carve-out should not be carried
unchanged into this model.  Nor should it simply be reversed.  The migration
packet must define and test an explicit Android-local target mechanism.

## 4. Snapshot and delta schema

The current flat `:windows` list already contains useful leaf observations,
but `:edges` alone is not the authority for topology.  D2 should introduce a
stable tree schema, for example:

```elisp
(:host-id "zone" :frame-id "..." :seq 42 :size (80 . 30)
 :tree (:split vertical :ratio 0.5
        :children ((:leaf "w17") (:leaf "w23")))
 :windows ((:id "w17" :buffer-id "b9" ...)
           (:id "w23" :buffer-id "b12" ...))
 :selected "w23"
 :minibuffer (...))
```

Frame, window and buffer ids are host-scoped, connection-stable opaque values.
Deltas refer to those ids, not list indices.  A topology delta is applied atomically; an
unknown id or base sequence requests a full snapshot.  Row deltas stay local
to one `window-id`.

The host must never infer identity from buffer names: buffers can be renamed,
two indirect buffers can share text, and multiple windows can show one buffer.
Likewise, window edges are geometry, not identity.

## 5. Minibuffer and echo area

The Zone frame's minibuffer is not a leaf in the ordinary window tree.  Its
snapshot has its own active/selected/message state, displayed text, cursor,
height and optional safe input descriptor.  Android renders it through its
actual minibuffer window.

The 2026-12-15 Dramaturge incident is the negative acceptance example: a
multirow Zone message began at the bottom of `*tt-mirror*` and continued in the
Android minibuffer.  In D2, no projection buffer may ever contain minibuffer or
echo text.  A multirow message changes only the Android minibuffer height and
the available projection-root geometry.

## 6. State transitions

Applying a snapshot is a transaction:

1. validate frame id, sequence, tree references and leaf payloads;
2. create missing projection buffers without displaying partial state;
3. construct or modify the Android window tree;
4. install each leaf's content, chrome, viewport and point;
5. select the mapped leaf;
6. update the real minibuffer projection;
7. publish `applied-sequence`; and
8. retire leaves no longer referenced.

On failure, retain the previous complete projection and request resynchrony.
Do not leave a half-applied split tree on screen.

Local drafts are keyed by `(remote-window-id, input-region-revision)`.  A
topology change does not discard a draft merely because its Android window was
reconstructed.  Removal of the corresponding remote window makes the conflict
explicit and stops submission until reconciled.

## 7. Executable model tests before UI migration

Build a pure model/apply layer and test these fixtures before it calls live
window functions:

1. one Zone leaf -> one projection leaf;
2. two side-by-side leaves -> two distinct projection leaves in order;
3. two leaves showing the same `buffer-id` at different viewports -> distinct
   viewport state without cross-talk;
4. nested horizontal/vertical splits -> the same ordered tree;
5. selected-window change -> selection only, no buffer reconstruction;
6. topology replacement -> atomic old-tree/new-tree boundary;
7. row delta addressed to one window -> no mutation of another leaf;
8. unknown id or wrong base -> no partial apply and a resync request;
9. growing/shrinking minibuffer -> no projection-buffer content change;
10. a pending draft survives a topology rebuild retaining its remote id;
11. removal of a drafted leaf -> explicit conflict, never silent loss;
12. Zone `list-buffers`, buffer switch and split-window sequences -> changes
    appear in the intended remote leaf/tree;
13. Android-local `eww` window -> absent from remote state and unaffected by a
    remote topology update.
14. two Android frames, one local and one attached -> remote changes affect
    only the attached frame;
15. two attached Android frames -> each follows its own host frame id; and
16. detach -> the Android frame returns to its saved local configuration
    without deleting the host frame.

Then run the same cases against real private Android/Zone Emacsen with
Dramaturge screenshots and structured observations.  The two-window and
minibuffer cases are mandatory working demos, not merely shell assertions.

## 8. Migration packets

Keep the current renderer available until the native projection passes each
gate.  Do not combine these packets:

### D2a -- pure identities and tree model

Add protocol structs/plists, validation, full-snapshot application to a pure
state value, and fixtures 1--8.  No visible renderer changes.

### D2b -- native leaf renderer in a private frame

Render one and then multiple leaves as real windows with per-leaf projection
buffers.  Pin viewport, point, chrome and same-buffer/different-viewport cases.
No input routing change.

### D2c -- topology deltas and transactional rollback

Apply splits, closures and selection changes by stable id.  Prove failed or
out-of-base updates leave the last complete projection intact.

### D2d -- real minibuffer projection

Move prompt/message rendering entirely to the Android minibuffer, including
growth, shrinkage, completion overlays and safe password behavior.  Retain the
2026-12-15 leak capture as the negative witness.

### D2e -- explicit local/remote command targets

Route ordinary commands by selected projection leaf; introduce a distinct
Android-local command target for phone windows.  Demonstrate Zone codex-24 and
codex-23 side by side and an independent phone-local `eww` window.

### D2f -- native draft reconciliation per leaf

Move the current local editing experiment onto `(window-id, region-revision)`
state.  Demonstrate insertion, deletion, motion, RET, delayed acknowledgement,
reconnect and topology changes without lost or duplicated text.

### D2g -- cutover and compatibility removal

Run the full suites and prolonged phone2 inhabitation, make native projection
the default, retain an explicit rollback switch for one release, and only then
remove the monolithic frame-buffer renderer.

## 9. Risks and open decisions

- Rebuilding a live window tree can trigger hooks and alter selected windows;
  mutations need inhibition and transactional cleanup.
- Android graphical and Zone tty window metrics differ.  The protocol must
  decide whether Zone geometry follows the phone projection or the phone fits
  the authoritative Zone dimensions, and avoid resize feedback loops.
- The dedicated projection frame is the accepted initial embodiment.  Android
  task/frame behavior still needs a live gate; failure there is evidence for a
  later embodiment, not permission to blur the ownership boundary ad hoc.
- Projection buffers must be read-only outside controlled local draft regions.
- Buffer text larger than the visible viewport should remain out of scope
  until a concrete local operation needs it; otherwise D2 quietly becomes a
  general replicated-buffer protocol.
- Completion UI may use child frames or graphical overlays that have no tty
  analogue.  Preserve declared semantics, not pixel identity.

## 10. The accidental Emacs OS horizon (explicitly out of scope)

Once frames, windows, buffers, input regions and acknowledgements have stable
cross-Emacs identities, it becomes tempting to move or re-home processes as
well.  At that point teletype begins to resemble the mythical Emacs operating
system discovered by surprise: Emacs shells whose visible sessions and process
attachments can move between machines.

That is not D2.  A process has file descriptors, environment, cwd, credentials,
kernel state and failure semantics that a buffer projection does not preserve.
No process-migration abstraction should be lifted from this one instance.
Wait for at least three written, aligned cases with their reductions and
failures before proposing a shared cross-Emacs process model.

## Done signal for this design phase

D2 design is ready for implementation review when Joe has accepted:

1. frame observation as the crossing unit;
2. real Android windows plus one projection buffer per remote leaf;
3. Zone authority and the declared reductions;
4. the dedicated projection-frame embodiment; and
5. the D2a--D2g packet sequence.

Acceptance of this note is not acceptance of an implementation.

## Implementation record

### D2a -- pure identities and tree model

Status: **DONE**, 2026-12-15.

The host now publishes a serving-run `host-id`, stable host-scoped frame,
window and buffer ids, an explicit horizontal/vertical window tree, and the
selected window id.  The terminal first admits identified full snapshots into
`tt-mirror-model.el`, a surface-independent pure validator/applicator, while
the existing renderer remains unchanged.  Invalid leaf sets, duplicate ids or
absent selections signal before returning a new state, leaving the caller's
last complete value untouched.

Acceptance evidence: a one-leaf frame has stable host/frame/window/buffer
identity; a real two-window split produces a horizontal tree with two distinct
window ids and one shared host-buffer id; a malformed replacement is rejected
without mutating the prior state; and a connected terminal holds the accepted
host/frame model.  Relay first ran 201/208 because the longstanding timed M-x
sequence missed its prompt and caused seven dependent failures; the required
rerun passed 208/208.  Mirror passed 7/7, phoneclient 10/10, check-parens and
warning-fatal byte compilation passed for all three Lisp files.

DONE: D2a `54aa3ee767d87b421f0b3c5c3c6e410a97e78681`.

### D2b -- native leaf renderer in a private frame

Status: **DONE**, 2026-12-15.

`tt-mirror-native-frame.el` now applies a validated full frame snapshot to a
dedicated local frame using ordinary Emacs windows.  Every remote leaf receives
a distinct private projection buffer even when two leaves share one remote
`buffer-id`; row contents, point, header, tab and mode-line state are installed
per leaf.  Recursive horizontal/vertical splits use the host tree's edges for
relative sizing, and the host-selected remote window becomes the real selected
local window.  Attach saves the local window state; detach restores it and
removes the owned projection buffers.

The renderer is opt-in and does not yet replace the production monolithic
renderer.  Its private-frame gate proves two real side-by-side local windows,
distinct projection buffers over one shared remote buffer identity, correct
remote selection and reversible restoration to the original single local
window.  Relay passed 209/209, mirror 7/7, phoneclient 10/10, check-parens and
warning-fatal byte compilation passed for all four Lisp files.

DONE: D2b `524ce4f6c1185768dbc068cc9d7f2da9d43a012f`.

### D2c -- transactional topology embodiment

Status: **DONE**, 2026-12-15.

Native frame application now treats the real window tree and its owned leaf
buffers as one transaction.  Before an update it checkpoints the frame's
window state, selected remote leaf, projection identity and each existing
leaf buffer's rendered state.  A failure after any partial erase or split
collapses the failed tree, restores the prior topology, buffer contents,
remote-window parameters, selection and frame parameters, and removes only
buffers created by the failed update.  A successful topology replacement
removes leaf buffers no longer named by the host tree only after the new tree
and selection are complete.

The focused gate first installs two remote leaves, then deliberately changes
the first and signals after drawing the second.  It observes the original two
windows, `alpha`/`beta` contents, selected `w2`, host/frame projection key and
two-leaf registry exactly restored.  The full relay suite passed 210/210;
mirror passed 7/7; phoneclient passed 10/10; check-parens and warning-fatal
byte compilation passed.

DONE: D2c `f6b205c2519157dd82505c9f03e98a4ec3fae23a`.

### D2d -- real minibuffer projection

Status: **DONE**, 2026-12-15.

The native embodiment now projects the host frame's distinct minibuffer/echo
object into the attached local frame's actual minibuffer window.  Active
prompts use `:minibuffer`; inactive bottom areas prefer `:echo`; snapshot text
properties preserve completion-affix faces; the remote minibuffer point drives
the projected window point; and the window grows or shrinks to `:mini-rows`.
No prompt or echo text is appended to a leaf projection buffer.  Detach gives
the local frame's original minibuffer buffer back.

Minibuffer state participates in the same frame transaction as the window
tree: its prior buffer, rendered content and height are checkpointed, a newly
created projection buffer is removed on failure, and the previous complete
bottom area is restored.  The focused gate observes a faced two-row prompt,
then a one-row message, while the sole leaf remains exactly `alpha`, and
finally verifies restoration of the original local minibuffer buffer.

Relay passed 211/211, mirror 7/7, phoneclient 10/10, check-parens and
warning-fatal byte compilation passed.

DONE: D2d `c63dd10cd79454ef3e28d77fb3bc2458e04b5676`.

### D2e -- explicit local/remote command targets

Status: **DONE**, 2026-12-15.

Native projection leaves now carry a dedicated input mode whose effective
bindings, rather than a sparse `[t]` assumption, explicitly route character,
control, Meta-prefix and common terminal function events to Zone.  Ordinary
`C-x` commands, `M-x`, `C-c C-c`, navigation and editing are therefore remote.
The shortest complete prefix pair is sent together and longer Zone key
sequences continue normally.  Android-local authority is explicit under
`C-c L` (capital; `C-c l` goes to Zone since 2027-01-01): `C-c L f` creates a separate ordinary local frame and `C-c L o`
moves among local frames.  The old hard-coded local `C-x 0/1/2/3` carve-out is
not installed in native leaves.

Selecting a real native leaf sends its stable remote window id on the
authenticated snapshot channel.  Only the keyboard owner may request the
change.  Zone resolves the id within the dedicated mirrored frame and uses
`set-frame-selected-window`, so neither the network filter nor the handler
calls `select-frame` or `select-window`, and a desk frame's global selection is
not changed.

The focused gates inspect effective bindings with the minor mode active (the
check which exposed and then prevented accidental local `self-insert`), verify
complete remote prefix dispatch, and observe the exact stable-id selection
message.  The existing two-leaf native-frame gate supplies the side-by-side
remote-window witness; the explicit local-frame target is outside that frame's
projection contract.  Relay passed 214/214, mirror 7/7, phoneclient 10/10,
check-parens and warning-fatal byte compilation passed.

DONE: D2e `da4007c21a9b6e2b7471f15f07ff0c1a1b47b776`.

### D2f -- native draft reconciliation per leaf

Status: **DONE**, 2026-12-15.

Editable native leaves now keep draft state in a table keyed by
`(remote-window-id . input-region-revision)`, rather than in the former single
`*tt-mirror*` line-edit slot.  Insertion, deletion, character/word/line motion,
yank and undo mutate only that Android projection buffer in place.  RET turns
the complete replacement plus submission into one numbered phoneclient item.
An unacknowledged draft is reapplied after authoritative redraw and topology
reconstruction; it retires only when its exact number is acknowledged or Zone
already displays the submitted text.  A queued submission receives its durable
number when the authenticated input channel reconnects.

Draft identity survives reconstruction of a retained remote leaf.  A changed
input revision or removal of the remote leaf records and reports an explicit
conflict while retaining the draft table entry; it is never silently discarded
or submitted against a different Zone object.  `tt-mirror-quit` clears the
table deliberately.

The repeated-topology gate also exposed two renderer defects hidden by earlier
one-shot fixtures: an internal root combination window was passed where Emacs
requires a live leaf, and frame-selection restoration could retain a deleted
selected-window token.  Topology now collapses through a live leaf, reacquires
the root, and persists selection by stable remote window id rather than an
ephemeral local window object.  No frame selection is needed during apply.

The focused witness performs insertion, `C-a`, forward deletion, `C-e`, DEL,
a one-to-two-leaf topology change, atomic RET, ack 6 versus ack 7, revision
conflict, leaf-removal conflict and queued reconnect numbering.  Relay passed
217/217, mirror 7/7, phoneclient 10/10, check-parens and warning-fatal byte
compilation passed.  Three ignored stale `.elc` test artifacts were explicitly
removed so the gates resolve current source.

DONE: D2f `07bd5216f550b4166f6da2359582dab7e39ee747`.

### D2g -- cutover and compatibility removal

Status: **DONE**, 2026-12-15.

`tt-mirror-start` now attaches its selected Android frame to the identified
Zone frame by default.  Snapshot rendering, geometry advertisement and quit
all use that explicit frame attachment; direct `tt-mirror-connect` calls remain
on the legacy renderer unless a native frame was attached.  Detach restores
the exact saved local window and minibuffer state.  The documented one-release
rollback is `(setq tt-mirror-native-frame-enabled nil)`.

The live cutover gate exposed a protocol boundary hidden by the pure fixtures:
a row delta is not a valid representation of a changed window tree.  The host
now emits a full snapshot whenever either the tree or stable window-id sequence
changes.  The lifecycle regression temporarily gives a fresh native terminal
the keyboard lease, observes one Zone window become two real side-by-side
Android windows, then quits and observes the original local frame restored.
It uses bounded state polling rather than a fixed topology delay.

Private evidence: relay passed 223/223 on the final sequential run and on the
preceding clean run; mirror passed 7/7; phoneclient passed 10/10; the superseded
native-relay compatibility surface passed 33/33; check-parens and warning-fatal
byte compilation passed.  A deliberately parallel relay run initially missed
the topology within its fixed 0.6-second wait (222/223); that retained timing
witness caused the bounded observation gate above, after which the sequential
run passed 223/223.

Implementation: `828dfc03a5d324256c7d7a01f5e1321cc9a9686f`.

The final Phone2 serving-process gate used the pinned `828dfc03` host and
terminal copies.  Android Emacs attached its built-in-display frame, completed
the SSH forward through `zone`, authenticated against the live 7097 listener,
and projected the host frame as real local windows.  Structured host readback
and retained Android captures observed two side-by-side leaves with independent
projection buffers, a selected remote leaf, and an active two-line remote
minibuffer (`/home/joe/tt-mirror-d2g-two-window-mini.png` and
`/home/joe/tt-mirror-d2g-active-mini2.png`).

The live draft witness installed a bounded comint prompt in the selected host
leaf.  Phone2 immediately displayed `native-draft` while host readback still
contained the empty `D2> ` prompt; RET then delivered the complete replacement
and the live host comint contained `D2> native-draft`, followed by the expected
`cat` echo (`/home/joe/tt-mirror-d2g-draft-local.png`).  Stopping and restarting
the serving boundary produced a newly authenticated client on a new host frame
without reloading implementation sources, and the phone again displayed the
host frame (`/home/joe/tt-mirror-d2g-reconnect-clean.png`).  A final host stop
sent `:bye`; Phone2 restored its pre-attachment scratch window and real local
minibuffer and displayed the bounded detach reason
(`/home/joe/tt-mirror-d2g-detach-auto.png`).  The pinned listener was then
restored on 127.0.0.1:7097 with a live 70x17 host frame and deployment readback
`828dfc03`.

DONE: D2g `828dfc03a5d324256c7d7a01f5e1321cc9a9686f`.

Live-gate progress, 21:24 UTC: Zone now serves the pinned `828dfc03` host and
helper on 7097; readback reports `tt-mirror-live-deployment` = `"828dfc03"`,
host mode active, a live 70x17 frame, the helper path under that pinned
directory and a fresh token.  The matching phone sources and an idempotent
receipt-writing loader are staged in Phone2's shared
`Download/tt-mirror-d2g/`; their SHA-256 values match the pinned copies.

The serving-process seam is now identified rather than guessed.  Phone2 is
the Pixel 8 Pro behind reverse SSH port 2223.  Its existing Termux ADB identity
is authorised against the device's localhost:5555 adbd, so Zone can inspect
and drive Android through `ssh -> phone adb`; no new trust was granted.  The
GNU Emacs Android file-open wrapper initially failed because the Android Emacs
server was not running.  Bringing the Emacs activity forward and injecting
`M-x server-start` made a subsequent file-open return successfully to
EmacsActivity.  At that point both the built-in display and LG-TV display were
physically OFF; Android reports no focused Emacs input window, and the built-in
display is stopped at `AlternateBouncerView`.  Consequently no injected
`eval-buffer` can reach Emacs and no deployment receipt exists yet.  This is
an external lock/display gate, not evidence that the loader ran or failed.

Live-gate observation, 22:30 UTC: a retained PNG from Android's built-in
physical display shows Phone2 at its fingerprint-secured lock screen.  A
single non-credentialed swipe did not unlock it and left the display asleep.
Authoritative Android readback then reported `showing=true`,
`mKeyguardOccluded=false`, system wakefulness `Dozing`, no focused input
window, and no `Download/tt-mirror-d2g/receipt.el`.  The staged loader therefore
has still not executed.  No credential was guessed or bypassed, and the
autorunner remains active: D2g cannot be marked DONE until Phone2 is unlocked
and the serving-process/Dramaturge witness has run.

## Follow-up: bound native minibuffer height by serialized content

Live `C-x b` reproduction with Vertico exposed a projection-only mismatch:
Zone advertised an eleven-row minibuffer because Vertico displayed candidates
with overlays, but the protocol serialized only the one-line prompt.  The
native renderer consequently reserved eleven rows and Phone2 showed a large
blank slab beneath the prompt.

Commit `d28f441b76ab8fbaca8e3c2f810365906b0fdb23` caps the native minibuffer
height at the smaller of the advertised height and the number of serialized
text rows.  Genuine serialized multiline minibuffers remain multiline; an
explicit relay regression covers both cases.  Relay, mirror, phoneclient,
check-parens, and warning-fatal byte-compilation gates passed.

The patched renderer was then loaded on Phone2 and attached to live host frame
F25.  With `switch-to-buffer` active, host readback still observed the Vertico
minibuffer at eleven rows and the one-line serialized prompt, while the Phone2
capture `/home/joe/tt-mirror-cap-d28f441b-live.png` showed exactly one native
minibuffer row.  This removes the blank slab without pretending overlay-only
completion candidates crossed the protocol boundary.

DONE: d28f441b76ab8fbaca8e3c2f810365906b0fdb23.

DESYNC: 2026-12-16, `c281a4b35e4f11dc114a31b561671d32a43c04ab`.
Concurrent Phone2 and Termux editing exposed a stale native-draft race.  After
Termux submitted the agent prompt, Zone stopped advertising its input region,
but Phone2 retained the earlier `Sh` draft.  A later phone event could fall
through into the now read-only agent transcript, producing `Agent REPL prompt
is read-only` rather than containing the stale draft locally.

Native draft reconciliation now marks disappearance of the host input region
as a conflict, and conflicted draft editing events remain owned locally instead
of falling through to Zone.  A regression recreates the disappearing-region
transition and proves that the next editing event is consumed without changing
the retained draft.  Relay, mirror, phoneclient, and warning-fatal compilation
gates passed.  The exact terminal source was staged on Phone2 and its SHA-256
matched Zone (`4641528687ddd60a32acc67be691e640a31b19d10d81686e98e8e86300979fde`).
The already-visible `Sh` belongs to the pre-fix retained draft and requires a
clean phone mirror restart/reattach to discard; it is not host buffer text.

## Handoff: pause live-phone work and move it off Joe's working Emacs

Paused 2026-12-16 at Joe's request.  The current hypothesis is that native
phone-local drafts and Zone edits constitute two competing authorities for the
same agent input.  Restarting Android Emacs cleared the symptom but did not
remove that conflict; a later Zone edit was again retained as a conflicted
Phone2 draft.  Commit `27ead316` therefore added an explicit
`tt-mirror-native-drafts-enabled` switch.  Phone2 currently has that switch
saved as nil, has zero retained drafts, is connected, and routes phone keys
directly to authoritative Zone input.  The 34-test relay suite passed.

Decisions and boundaries:

- Do not continue experiments against the Emacs Joe is actively using.
  - Lifted by Joe, 2026-12-19 (to claude-67): agents may redeploy on both the
    host (his desk Emacs on Zone, port 7097) and the client (phone2) as needed.
    He prefers live tests against that Emacs because it is the real use case,
    knowing they have taken his cursor or minibuffer before. Private daemons
    remain right for automated suites.
- Preserve Phone2 as the current live witness; do not treat it as the next
  installation target.
- Phone1 is believed backed up, but that backup has not been independently
  verified in this run.  Deleting its current Termux remains a human-approved
  migration step only after checking the backup and recoverability.
- Candidate clean targets are a fresh Termux + Android Emacs installation on
  Phone1, or Lucy/another Agency-capable host.  Prefer the latter when it can
  provide a disposable Emacs serving process and the same Agency trail.
- The phone-local draft feature remains available by default for other users;
  only the Phone2 deployment is configured Zone-authoritative.

Resume sequence: (1) choose Phone1 or Lucy; (2) verify backup/recovery before
removing Phone1 Termux; (3) provision a disposable serving Emacs; (4) deploy
the pinned mirror sources through the documented serving-process channel;
(5) reproduce Zone-only editing, phone-only editing, and an intentional
authority handover without using Joe's working Emacs; (6) only then reconsider
whether local drafts should remain optional or gain an explicit ownership
protocol.

Evidence anchors: `c281a4b3` (stale-draft containment), `27ead316`
(Zone-authoritative switch), `/home/joe/tt-mirror-restarted-final-clean.png`
(post-restart phone display), and live Phone2 serving-process readback of zero
drafts plus an active connection.  Provisional claim: Phone1 is backed up;
owner Joe, evidence needed before destructive migration, no deletion performed.

PAUSED: choose a disposable Phone1 or Agency-capable host before resuming.
