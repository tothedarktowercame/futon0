# Teletype: one keyboard, two phones, two screens

Written 2026-10-07, after the original README-teletype was lost with Zone's drive
(it was never pushed). The code is new: `contrib/teletype/teletype.el`.

## The problem

Each Samsung phone drives one DeX screen at a time, and the keyboard plugs into one
phone. Two monitors means two phones, but only one of them has a keyboard. What's
needed is a way to type on phone A and have the typing land on phone B's screen:
a teletype.

## The idea

No network layer is needed. Both phones are already terminals onto the same Emacs
daemon (README-termux.md §1: each Termux window gets its own `emacsclient -t`
frame). The daemon is already the switchboard. Teletype just changes where phone A's
keystrokes take effect:

```
phone A (keyboard)                     the one Emacs daemon            phone B (monitor 2)
emacsclient -t frame  ── keys ──▶  teletype-relay ── runs in ──▶  B's selected window
*teletype* printout   ◀── log ──                                  shows the result
```

## Window-manager mode: left and right monitors

The everyday way to use it. Each frame is given its place on the desk, and the
keyboard's focus moves between them like a window manager's:

| key (on the keyboard phone) | effect |
|---|---|
| `C-c <left>` | keyboard goes to the **left** monitor: everything typed runs there |
| `C-c <right>` | keyboard comes home to the **right**: nothing is relayed |
| `C-]` | toggle between the two |

The focused monitor's mode line turns green and says `◆typing here◆`. While the
keyboard is away, the home frame's mode line says `[keys → left]`. At home,
teletype does nothing at all, and the right frame is an ordinary Emacs frame. Focus
keys are never relayed. The printout is still logged, in the background, to
`*teletype*`.

```elisp
;; in the frame on the monitor without a keyboard
(teletype-set-position 'left)
;; in the frame of the phone with the keyboard
(teletype-wm-start 'right)
```

Tried on the two phones with DeX on 2026-10-07 (phone1 right with the keyboard,
phone2 left), through `contrib/teletype/tt-frame` (installed as `~/bin/tt-frame` on lucy, with `teletype.el` beside it): `tt-frame left` / `tt-frame right`
(aliases `screen` / `keyboard`), called from each phone by `sh tt-demo.sh [keyboard]` (`contrib/teletype/tt-demo.sh`, which goes phone → metameso → lucy).
Start the left frame first, on a freshly started daemon.

## One-shot mode

On the daemon, once (e.g. in the init file of `emacs-graph.service`):

```elisp
(load "~/code/futon0/contrib/teletype/teletype.el")
```

Then:

1. Phone B: open its frame (`eg`), pick the buffer you want on monitor 2.
2. Phone A: `M-x teletype-connect`. With one other frame it is picked
   automatically; otherwise choose by frame name and tty.
3. Type. Everything runs in B's selected window: text, `C-a`, `C-x C-s`,
   `M-x …`, arrow keys, query-replace. A's screen becomes the **printout**, a
   running log of what was sent (plain text inline, chords as `‹C-x C-s›`).
4. `C-]` (telnet's escape) ends the session. A is a normal frame again.

**Prompts appear on A.** When a relayed command asks for something (the `M-x`
prompt, a file name, query-replace's y/n), the question shows on phone A, where you
are typing, and the command then acts on B. That turned out to be required, not just
convenient: see below.

## How it works

- **Capture, A's terminal only.** `teletype-connect` sets A's
  `overriding-terminal-local-map` to a map of default bindings, so every key on that
  terminal goes to `teletype-relay`. The variable is terminal-local, so other
  frames, and B itself, are unaffected. `ESC`, `ESC O` and `ESC [` stay prefixes:
  terminals send arrow and function keys as those sequences, and they must reach
  `input-decode-map` intact to become `<up>`, `<f1>` and so on.
- **Complete the sequence against B's keymaps.** Further keys are read with
  `read-key` on A, and whether more are needed (`C-x` …) is decided with B's window
  selected, so B's mode maps apply.
- **Run in B, read on A.** The command runs under `with-selected-window` on B's
  window. While it runs, the input primitives (`read-from-minibuffer`,
  `read-event`, `read-char`, `read-char-exclusive`, `read-key-sequence`,
  `read-key-sequence-vector`) are advised to do their waiting on A's frame. Without
  that, Emacs waits on B's terminal, which has no keyboard: **"Terminal 1 is
  locked, cannot read from it"**. Early tests passed only because tmux delivered
  keys faster than Emacs asked for them; a 2-second pause between `C-x` and `C-w`
  is now in the test.

## Test

```sh
contrib/teletype/test-teletype.sh
```

Needs `emacs` and `tmux`. Two tmux sessions play the two phones, attached as
`emacsclient -t` frames to a private `emacs -Q` daemon, so your own Emacs is not
touched.

- One-shot relay: typing plus `C-a`; `M-x upcase-word`; query-replace with `y n !`;
  `C-x`, a 2-second pause, then `C-w` to write B's buffer; arrow-key decoding; `C-]`.
- Window-manager mode: typing stays home; `C-c <left>` sends it left; both mode
  lines show the focus; `C-]` toggles; `C-c <right>` comes home and is not relayed.

Last run: all 12 pass (Emacs 29.3 on lucy, 2026-10-07).

## Not yet / known limits

- One keyboard at a time (the home and target are global), and the keyboard's
  home is fixed by `teletype-wm-start`.
- Mouse and touch on B are not relayed (B's own touch input still works locally).
- Echo-area messages from relayed commands show on B's frame. Prompts show on A.
- Commands that create new frames, or wait for input through means other than the
  advised primitives, have not been tested.
- A daemon that was not started cleanly can hang. That happened once, after
  loading new code into a daemon with an old relay active. Kill it and start fresh.
- Future work: have `tt-frame` detect an unresponsive daemon (say after 5 s) and
  restart it; more than two monitors; an Agency hook so an agent can "type" into
  a screen the same way.

## Teletype as a terminal (2026-12-14)

The next form of teletype: one Emacs holds all the state (a daemon on Zone), and
another Emacs (the native Emacs on a phone) is a *terminal* onto it. Keys go in and a
picture of the frame comes out, as with a tty, but in Emacs's own terms: key events
rather than escape sequences, and windows with text, faces, point and mode lines
rather than characters and cursor moves. The phone draws the picture in its GUI with
its own fonts. Nothing is shared or synced except what is on screen; that is what
separates this from buffer-sharing tools (Rudel, crdt.el), where each Emacs runs its
own commands and only edits travel.

Code: `contrib/teletype/tt-mirror-host.el` on the stateful Emacs and
`tt-mirror-terminal.el` on the phone. `tt-mirror.el` remains the combined
compatibility entry point for old configurations.

### Use

On the host (any Emacs with a server running):

```elisp
(load "~/code/futon0/contrib/teletype/tt-mirror-host.el")
(tt-mirror-host-start 7097)      ; makes the mirrored frame and serves it on localhost:7097
;; M-x tt-mirror-host-stop removes the frame and stops serving
```

Host startup is asynchronous: the command returns after scheduling the
transaction, then reports any failed startup stage in `*Messages*`.  This lets
the helper's nested `emacsclient -t` finish connecting even when the command
itself was submitted through `emacsclient --eval`.

Starting the host writes a fresh authentication token to
`~/.cache/tt-mirror/7097.token` with mode 600; stopping it removes the file.
`tt-mirror-cache-directory` changes the host-side directory (the test suites
use a fresh private directory and never write this one).

On the terminal (e.g. Emacs on phone2, which runs Termux's ssh):

```elisp
(load ".../tt-mirror-terminal.el")
(setq tt-mirror-ssh-host "zone")
(tt-mirror-start)                ; port 7097, reconnecting on its own
```

Both interactive start commands use `tt-mirror-default-port` (7097); either
still accepts an explicit port from Lisp. The ssh tunnel uses batch mode and a
five-second connection timeout, so authentication or host-key trouble is
reported with a pointer to `*tt-tunnel*` instead of waiting for a prompt.

The terminal fetches that token from `zone` over ssh before each connection,
including reconnects after a host restart, then authenticates before the host
sends a picture or accepts keys.

For networks where SSH forwarding is unavailable, the same protocols can be
carried by Agency.  Set `tt-mirror-agency-url` to its WebSocket endpoint on
both Emacsen (and keep `tt-mirror-ssh-host` on the terminal when ssh is still
needed to fetch the token).  A small stdlib-only `tt-mirror-agency` bridge runs
beside each Emacs.  The host bridge keeps the key path outside the host Lisp
event loop, forwarding Agency input directly to `phoneclient`; busy `C-g`
therefore retains the direct-pty behaviour.  Leaving the variable nil keeps
the ordinary SSH/TCP transport unchanged.

By default, `tt-mirror-start` attaches the selected phone frame to one dedicated
Zone frame.  The host remains the authority above the ordinary Emacs hierarchy:
host → frame → windows → buffers.  Each Zone window is embodied as a real phone
window with a private projection buffer; the Zone frame's minibuffer is embodied
by the phone frame's real minibuffer window.  Splitting, deleting, selecting or
changing buffers therefore changes the remote frame normally and the phone
follows its topology—it does not render a whole frame through one `*tt-mirror*`
buffer.

Every ordinary key in an attached projection runs on Zone.  `C-c l f` creates a
new phone-local frame and `C-c l o` selects another local frame, so local EWW and
other Android work can coexist with remote frames without pretending to be Zone
buffers.  `M-x tt-mirror-quit` detaches and restores the phone frame's exact
pre-attachment window state.  For one release, setting
`tt-mirror-native-frame-enabled` to nil before `tt-mirror-start` restores the old
monolithic `*tt-mirror*` renderer; direct `tt-mirror-connect` calls also retain
that legacy behaviour unless a native frame was explicitly attached.

Vertico candidates are sent as structured snapshot data and laid out in the
native phone minibuffer.  The older monolithic renderer ignores that record.

Phone-local native drafts are off by default.  Enabling
`tt-mirror-native-drafts-enabled` makes submission send `C-e`, one `DEL` per
character of the remembered host input, the draft text, and `RET`.  Those bytes
cannot verify what the host holds when they arrive, so direct Zone-authoritative
key delivery is the safe default.

ID-based line mode is also off by default.  With
`tt-mirror-line-mode-enabled` non-nil on both ends, the keyboard owner may
receive an explicit grant for one ordinary input region.  The phone then sends
Together insert/delete operations naming `(EDITOR COUNTER)` character ids;
motion is an ordered point update, and an unhandled key ends the grant before
travelling through the ordinary numbered key stream.  A competing host edit or
lost connection ends the grant: the phone keeps its local text in the `error`
face and never submits it automatically.  Minibuffers continue to use ordinary
Zone-authoritative key delivery.

`C-x C-c` from the mirrored frame stops the mirror and
detaches its terminals; it never exits the host Emacs. `C-z` reports that the
mirror frame cannot be suspended, because suspending its private tty would end
the mirror. Clicks on the tab bar stay
local, so `extra-keys.el`
(github.com/holtzermann17/emacs-extra-keys) works for sticky Ctrl/Meta/Hyper/Super.

### How it works

- **Host frame on a `phoneclient` pty.** `tt-mirror-host-start` starts the packaged
  Python helper `phoneclient`, which owns the pty master and continuously drains
  the frame's terminal output without logging it. The helper starts
  `emacsclient -t` on the published slave, giving the daemon an ordinary client
  frame with native C-x C-c lifetime; creating it does not select it under a
  waiting desk eval. `phoneclient` handles resize plus SIGWINCH. Stopping the
  mirror closes
  the helper's stdin and waits for that exact child, leaving no control socket or
  pty owner behind. If Emacs is killed, pipe EOF (backed by a parent-PID
  watchdog) makes the helper remove its sockets, ack state, and token before it
  exits. Startup is transactional: any failed stage tears down the resources
  created by earlier stages and names the failed stage in its error.
- **Direct input channel.** `phoneclient` also listens on a separate mode-600
  `PORT.input.sock` for terminal keys. Its first line
  must authenticate with the mirror's per-run token and a 128-bit client id;
  numbered keys must then increase strictly. The helper reads the token file once
  when its host frame is ready (a new token starts a new helper), bounds every line
  and its nonblocking input queue, and atomically publishes fully written key
  numbers in a mode-600 `PORT.acks` file. Unauthenticated input connections time
  out, and the helper's private control socket accepts resize messages only. The terminal uses a second SSH forward
  to this socket and sends numbered encoded keys directly; the host reads the ack
  file after complete commands for exact local echo. If direct input fails, the
  paired snapshot connection is closed and both channels reconnect; keys typed
  meanwhile are queued.  One logical client id and monotonically increasing key
  numbers survive socket reconnects.  The terminal retains encoded input until
  a snapshot acknowledges its number, then replays anything still unacknowledged
  before new queued keys.  `phoneclient` discards a replay already written (or
  still in its pty queue), so acknowledgement loss cannot duplicate input. Old
  terminals' `(:key ...)` snapshot messages are ignored.
- **Agency transport reductions.** Agency frames carry the two byte streams as
  base64 JSON.  Decoding preserves their bytes and order within each WebSocket,
  but not the sender's original read/write chunk boundaries; the line protocols
  do not rely on those boundaries.  Ordering between the snapshot and input
  WebSockets is not defined, and tt-mirror does not require it.  A frame is
  bounded to 2 MiB.  The relay keeps neither evidence nor session history, but
  the Agency process can see the room token and plaintext payload in memory:
  this correspondence is secure only when Agency is trusted and the connection
  is loopback `ws:` or authenticated `wss:`.  It is not end-to-end encryption.
- **The right frame.** Keys enter Emacs only through the helper pty. Emacs's normal
  command loop associates that input with the tty frame, so the snapshot network
  filter neither selects a frame nor writes key bytes. An unrelated desk eval
  keeps its selected frame until it returns, then the queued phone key runs in the
  mirror frame.
- **Locking.** As with any two terminals on one Emacs, a recursive edit belongs to
  the terminal that opened it. `multiple-terminals-merge-keyboards` is left at its
  normal value: phone keys cannot answer a prompt left open at the desk, and desk
  keys cannot answer one left open on the phone.
- **Other terminals stay out.** Joe's desk terminals are frames of the same
  Emacs. Two things leaked from them into the mirrored frame until 2026-12-14:
  - the echo area is one for the whole Emacs, so the desk's "Quit" or "Mark set"
    showed on the phone. The snapshot now carries the echo area only when the last
    input came from the mirrored frame (`last-event-frame`);
  - `format-mode-line` on the mirrored window selects its frame on the way out, and
    with `minibuffer-follows-selected-frame` each snapshot dragged a minibuffer open
    at the desk (a vertico `C-x b`) into the mirrored frame, whose minibuffer window
    grew and pushed its mode line up. The snapshot switches that variable's
    top-level value off while it runs (Emacs reads the top-level value, so `let`
    does nothing).
- **Keys in.** The terminal sends each key event as the bytes an xterm would send;
  `phoneclient` writes them into the pty. Control characters (including their
  Meta/Shift combinations) without a traditional tty byte use xterm
  modifyOtherKeys sequences, which remain
  unambiguous after a prefix such as `C-x`. Super, Hyper, and Alt use Emacs's
  `C-x @` prefixes, which `function-key-map` turns back into modifiers. Unmodified Home/End are sent
  as SS3 (`ESC O H/F`), which is what `xterm.el` decodes.
- **Touch and mouse.** A tap in the phone's mirror window is encoded as an
  xterm SGR press/release pair at the corresponding one-based frame cell and
  follows the same authenticated, numbered phoneclient input path as keys.
  Buttons 1--3 and vertical wheel events use their standard SGR button codes.
  Mouse decoding is installed only on the private mirror tty and removed when
  that frame stops; desk terminals are not put into mouse-tracking mode.
- **Authentication.** Each connection must present the host's per-run secret as
  its first line. Until it does, the host sends no snapshots and accepts no input;
  a missing or wrong secret closes the connection, and a connection that sends
  no hello is closed after `tt-mirror-hello-timeout` seconds.
- **Several viewers.** Every authenticated snapshot client receives the latest
  picture, but only one client id holds the keyboard lease. The first client is
  the initial owner; phoneclient itself rejects KEY and SIZE from every viewer,
  so the role is not a terminal-side convention. A viewer runs
  `tt-mirror-request-keyboard` to place a request on the host; the host operator
  explicitly transfers control with `tt-mirror-grant-keyboard`. Queued bytes
  from the former owner are discarded at transfer, and a disconnected owner is
  not silently replaced.
- **Picture out.** After each command in the mirrored frame (from a 5 ms timer, so
  redisplay has moved `window-start` first), and otherwise every 0.1 s for output
  that arrives on its own, the host snapshots the frame: for each window its
  edges, display-line-number gutter (absolute, relative, or visual), text rows, and
  tab/header/mode lines are kept in their tty columns; continuation rows reserve
  a blank gutter. The gutter width is `line-number-display-width` plus Emacs's two
  tty padding columns, and the mirrored cursor column includes it. Margins and
  `linum.el` are not mirrored. Screen rows come from `vertical-motion`, so they wrap or are cut exactly
  where the host does, with tabs expanded), point as row and column, and the mode
  line; plus the minibuffer, its point, and the echo area. Each terminal may have
  only one numbered snapshot outstanding and acknowledges it with `(:got N)`;
  while that acknowledgement is pending the host keeps only the latest picture,
  without writing more to that socket. Once acknowledged, the latest changed
  picture is sent immediately. When its window structure is unchanged, that
  picture is a delta against the last explicitly acknowledged snapshot: only
  changed top-level/window properties and indexed changed rows cross the wire.
  Structural row changes carry the complete affected row list. The terminal
  reconstructs a full snapshot before drawing it; if the named base is missing
  or stale it requests a full snapshot and does not acknowledge the delta.
  The selected window also describes an editable prompt region when point is
  in an agent-chat input (from `agent-chat--input-start`) or a live comint
  input (from its process mark); an active minibuffer describes the text after
  `minibuffer-prompt-end`. The descriptor carries host bounds, text, relative
  point and a content revision for the terminal line-mode handover. Read-only
  regions and password minibuffers are never advertised.
  On the terminal, a single-line advertised prompt is edited locally: ordinary
  insertion, DEL, character/word/line motion, yank and undo repaint the phone
  immediately without sending each edit. After 0.6 seconds idle, or immediately
  on RET, the terminal replaces the host input through numbered tty keys and
  keeps its local picture until the final key is acknowledged. If the host
  changes an uncommitted input revision, the host wins and the local edit is
  discarded. Multiline inputs retain ordinary per-key mirroring.
  `tt-mirror-record-start` can explicitly append these already sanitized full
  snapshots to a mode-600 recording under `~/storage/tt-mirror-recordings`;
  tokens and hidden/raw password text are not part of that format.
  `tt-mirror-replay` feeds such a file back through the normal renderer, either
  immediately for layout regression tests or with its recorded intervals.
  Numbered heartbeats use the same one-outstanding
  rule when the frame is idle, and a terminal that does not acknowledge either a
  snapshot or heartbeat within five seconds is disconnected.
- **Displayed text.** String-valued `display` properties replace the covered
  buffer or minibuffer text in snapshots, including the replacement's faces and
  width. Thus `read-passwd` sends and draws its mask characters, never the typed
  password. Text hidden by the buffer's invisibility specification is omitted;
  folds that request an ellipsis send `...` once for the hidden run. Snapshot
  rows never contain embedded newlines. Other display forms remain plain
  underlying text for now.
- **Window chrome.** Each window snapshot includes any tab line and header line
  above its text, plus whether the host actually has a mode line below it. The
  terminal fits those lines to the window width and preserves their faces, so
  windows with different chrome remain aligned with the host.
- **Fault containment.** Malformed terminal messages are ignored one line at a
  time, without losing later input from the same read. Snapshot and rendering
  errors are reported once rather than on every poll; after 20 consecutive host
  snapshot failures, the snapshot timer stops while the host Emacs and mirror
  service remain alive for inspection or an explicit stop.
- **Drawing.** The terminal lays each window into its rectangle, so side-by-side
  windows share lines, with the `|` divider and the `\` and `$` continuation marks a
  tty draws. The terminal's own cursor is put where the host's is, including in the
  minibuffer. Its window size is sent to the host, which resizes the pty, so the host
  frame always matches the phone window (the keyboard opening or closing included).
  Text-property faces, window-matching overlay faces (isearch, hl-line and similar)
  and the active region travel as exact spans. Face names are resolved on the
  host to foreground, background and display attributes before transmission,
  and the host's resolved default face is applied to the dedicated phone frame;
  the phone therefore does not need the host's theme installed. Display line
  numbers travel separately as row numbers, current-row flags and gutter width,
  then the native renderer lays out and faces that gutter. String `line-prefix` and
  `wrap-prefix` values (for example org-indent) occupy the same host columns,
  with their faces and cursor offset. While `tt-mirror-start` runs, the terminal
  frame's menu bar is hidden.
- **The cursor is drawn, not point.** `*tt-mirror*` truncates long lines, and Emacs
  scrolls a window sideways when point comes within `hscroll-margin` (5) columns
  of its edge: typing near the end of a long line threw the whole mirror a third of
  a screen to the left. Both `hscroll-margin` and `auto-hscroll-mode` are global, so
  the host's cursor is an inverse-video overlay and point stays at the start of its
  line.
- **One minibuffer line.** On a graphical terminal (the phone), the host's bottom
  line (minibuffer or echo area) is drawn in the terminal's own minibuffer window,
  and the host frame is made one line taller to match, so the screen has one
  minibuffer line as a tty does, not the mirrored one plus the phone's own (Joe saw
  about three lines of minibuffer, one of them a stale local error). The host's cursor
  is drawn there with an inverse-video overlay; a local prompt (`C-]`, `M-x`) takes the
  window back while it is open; `tt-mirror-quit` restores it.
  `tt-mirror-own-minibuffer` nil keeps the old layout. A long message makes the
  host's minibuffer window grow (`resize-mini-windows`); the snapshot says how many
  rows it has (`:mini-rows`) and the terminal wraps the text into exactly those rows,
  as a tty does, so the earlier rows end the mirror and the last is the local
  minibuffer line. Before that, the whole message went into the phone's minibuffer
  (which grew too) and the mirror was short, leaving blank lines.
  String `before-string` and `after-string` affixes from minibuffer overlays are
  included, so completion UIs such as Vertico and Icomplete show their candidate
  rows rather than reserving blank space for them.
- **Glyphs.** The phone's default font (Droid Sans Mono) has no box drawing, so the
  REPLs' `─` rules showed as boxes with hex codes, and the only fonts that have them
  are proportional. `*tt-mirror*` gets a display table that shows U+2500..U+259F as
  `- | + #`, as a plain tty would, for the characters this Emacs cannot display.
- **Stopping.** `tt-mirror-stop` on the host (typed from the phone, `M-x` goes
  there) sends each terminal `(:bye)`, and the terminal detaches: no more retries,
  tunnel closed, menu bar and minibuffer window given back, the local frame state
  saved by `tt-mirror-start` restored and projection buffers killed, "the host
  stopped mirroring" in the echo area. (A first version left the last picture on
  screen, which read as still attached.) Before, the phone kept reconnecting to
  nothing and every key went nowhere, which looked like a hang.
- **Staying connected.** A phone drops connections whenever the network changes or
  Android pauses the app. `tt-mirror-start` restarts the ssh tunnel and the
  connection every 2 s until both are up, replacing the current window with the
  mirror rather than splitting the phone's frame. The echo area says "tt-mirror:
  connecting…" during startup and each reconnect, then "tt-mirror: connected"
  when the first snapshot arrives. While input mode owns the keys, as many as 256
  events typed during that interval wait without local echo and are sent in order;
  further events are rejected with an "input queue full; key dropped" message.
  Quitting discards the queue.
- **Where keys go.** Native projection buffers carry
  `tt-mirror-native-input-mode`; their ordinary bindings resolve and execute on
  Zone, while the `C-c l` prefix is explicitly phone-local.  Draft insertion,
  deletion, motion, yank and undo happen immediately in the selected projection
  buffer and are keyed by `(remote-window-id . revision)`, then reconciled only
  by an exact numbered acknowledgement.  A revision change or removed leaf keeps
  the draft as a retained conflict instead of applying it to another buffer.
  The rollback renderer retains `tt-mirror-input-mode`, C-], its inactive header
  and dimmed face for the compatibility period.
- **Opening links locally.** `browse-url` invoked by a command from the mirrored
  frame sends the URL over the authenticated snapshot connection and opens it on
  the phone instead of Zone. Desk-frame calls are unchanged. The terminal uses
  `tt-mirror-browse-url-function`, which defaults to the phone's ordinary
  `browse-url`; set it to `eww-browse-url` to keep links inside phone Emacs. C-]
  then moves between EWW and the mirror as it does for any other local buffer.
- **Latency.** Phone to Zone is about 250 ms there and back (pings over the tunnel,
  2026-12-14: 215-350 ms; ICMP alone averages 216 ms), and every key waits for it.
  Three things keep that from feeling worse than it is:
  - the snapshot is sent right after the command, not on the next 0.1 s poll;
  - the terminal replaces only the lines that changed, so redisplay redraws only
    those rather than the whole window;
  - **local echo**, as in mosh: a printable key is drawn at the cursor at once,
    and the host's snapshot replaces it. The guess is plain text; it is underlined
    (`tt-mirror-prediction`) only when the host is late, i.e. slower than twice its
    smoothed confirmation time, within 0.3-1.0 s (`tt-mirror-prediction-flag-delay`).
    At first every guess was underlined, which Joe found much more frequent than in
    mosh. The
    host says in each snapshot whether such a key would just insert itself
    (`:self-insert`: the buffer is writable, no prefix sequence is in progress,
    and `a` runs `self-insert-command`) and the number of this terminal's last key
    executed as part of a complete command (`:acked`). Keys carry a per-connection
    number, so another terminal cannot reset or advance that acknowledgement.
    After a key whose effect is not known (`C-x`, `RET`, ...), nothing is echoed
    until the complete command has run. The host also advertises DEL, character
    and word motion, and beginning/end-of-line only when their current bindings
    resolve to the known editing commands; these edits and cursor moves are
    predicted through the same exact acknowledgement path. Remapped keys are not
    guessed. Mouse and other events that cannot be
    read back from their printed representation are not sent. A guess not
    confirmed in 2 s is dropped. `tt-mirror-predict` nil turns it off.
  - Both sockets set `TCP_NODELAY`. `M-x tt-mirror-ping` shows round-trip times.

### Superseded native edit relay experiment

`contrib/teletype/tt-native-relay.el` is the earlier phone-side experiment in
making Android Emacs, rather than a prediction overlay, own the editable text.
The host-frame-window-buffer projection above supersedes it and it is not enabled
by `tt-mirror-start`; the file remains temporarily as design history and a
compatibility test surface.
`M-x tt-native-relay-global-mode` is its lifecycle controller.  It renames the
ordinary snapshot buffer under a hidden name and installs an indirect buffer as
the canonical `*tt-mirror*` view.  The indirect buffer shares the rendered REPL
text but has its own point, writable state and relay keymap.  Incoming snapshots
continue to render through the same buffer name, and the existing line editor
reapplies an uncommitted local input region after each snapshot.  Turning the
controller off removes the indirect view and restores the original buffer and
input mode.  This is not an input method: input methods translate character
events, whereas the relay must also own editing commands, transport lifecycle
and revision reconciliation.  Printable characters, DEL, RET, character motion
and beginning/end-of-line update the local input region first.  By default the
draft remains entirely phone-local until RET; unlike experimental line mode, a
thinking pause does not begin a handover that can block the next character.
Ordinary insertion, deletion and motion mutate the Android buffer in place;
they do not delete and repaint the whole draft on every command.  Incoming
authoritative snapshots remain the only path that reconciles/repaints it.
Yank, undo, word/character/line motion are local draft commands.  The existing
phone authority carve-outs (`C-x 0/1/2/3`, `C-]`, and GUI bars) remain local;
`C-c C-c` is explicitly relayed as a complete Zone REPL submission sequence.
All other resolved commands are redirected at `command-execute`, so existing
global bindings such as `M-x`, `C-x b`, and mode commands cannot accidentally
run against the phone's snapshot buffer merely because Android has a binding.
`tt-native-relay-idle-handover` non-nil restores idle submission.  RET encodes
the complete prompt replacement and submission as one atomic numbered
phoneclient item.  It can remain queued across a disconnect; once sent, its
exact bytes and number remain retained until the host snapshot acknowledges
execution.  RET also opens the next writable phone-local line immediately: a
stale snapshot is held behind that submission's acknowledgement barrier, so
the next command can be typed without waiting for Zone.  If the item was
queued offline, the barrier takes its durable number when the input channel
reconnects.  Once Zone completes it, the current local draft is rebased onto
the new authoritative prompt.  There is no second transport or event
side-channel.

`tt-native-relay-type-text` drives a reproducible comparison at a requested
words-per-minute (five characters per word).  Its `native`, `mirror` and `relay`
modes respectively edit only the local buffer, send only to the ordinary mirror,
or do both.  A string backspace performs a correction and a newline sends RET.

The experiment is not a general editor yet: an independently changed Zone
prompt still cancels an unsubmitted local draft rather than presenting an
explicit conflict UI.  Promotion from greenfield still requires a real-phone
Dramaturge demonstration under the unstable tunnel, in addition to the batch
insertion, deletion, cursor, reconnect and exact-once witnesses.

**Earlier live-trial finding (2026-12-15).**  The first indirect-buffer trial
duplicated characters, and RET after idle handover signalled "host cursor is
not in an editable input region".  The current design no longer sends draft
characters individually, does not hand a draft over on idle by default, and
retains atomic submissions until acknowledgement; a new phone witness is still
required before considering that finding closed.
The likely seams are (1) a host snapshot containing the committed text arriving
before its acknowledgement, after which the pending local text is reapplied at
the new cursor, and (2) the relay treating a temporarily committed line as an
error instead of using the ordinary direct-event fallback.  Do not enable this
prototype again until a Dramaturge capture pins both transitions.  Its promotion
gate now requires a recorded insertion/backspace/idle/RET sequence with no
duplicate glyph at any frame and exact final host text.

**Repair trial (2026-12-15).**  Dramaturge then exposed the repaint defect
directly: replacement was anchored at the moving cursor and removed only the
original host text, so each local command appended the whole draft.  The line
editor now records a stable buffer origin and the text currently painted there;
an incoming snapshot resets both from its authoritative input region.  Capture
`20261215T000349` exercised `relay testt<DEL> works`, idle handover and RET at
110 WPM against a private comint buffer.  All 105 captured frames showed a
single progressive draft, RET produced one comint input plus its expected `cat`
echo, the final input region was empty and all 51 numbered tty events were
acked.  This clears the scripted gate; an operator typing trial is still the
promotion gate from greenfield to active.

### Tests

`contrib/teletype/test-mirror.sh` (7 checks; host frame in tmux, output only),
`contrib/teletype/test-phoneclient.sh` (9 checks; authenticated raw input, rejection,
busy `C-g`, parent-death cleanup, backpressure and acknowledgement state), and
`contrib/teletype/test-relay.sh` (147 checks; helper-owned pty, terminal does all the
typing): typing, `M-x` prompts and the cursor in the minibuffer, `upcase-word` run on
the host, Hyper/Super/`C-<up>`, arrows/capitals/`é`, a prefix key with a 2 s pause,
resizing, mode lines cut to width, exact frame height, wrapped lines with `\`, side by
side windows with the divider at the host's column, tab stops, the cursor in the right
window, `$` on cut lines, reconnecting after the host drops the terminal, and that
starting the host from `M-:` in a terminal frame leaves that terminal usable; also
that a snapshot comes back at once with the poll slowed to 5 s, that a printable key
is echoed before the host answers and then replaced, that nothing is echoed after an
unanswered prefix key or in a read-only buffer, that a keystroke leaves unchanged
lines alone, the ping, and that a three-line prompt open in a second (desk) terminal
leaves the mirrored minibuffer at one line and its "Quit" off the mirror. Each of the last kind was checked against a copy with the
feature broken, and fails there. All pass
(Emacs 32.0.50 on Zone, 2026-12-14). Checked on phone2 (Emacs 31.1, Android 17) with
screenshots through `phone-screenshot`'s adb route.
`emacs -Q --batch -L contrib/teletype -l test-native-relay.el
-f ert-run-tests-batch-and-exit` checks the native edit commands, correction
events, the three automated comparison modes, and the WPM timer.
`emacs -Q --batch -L contrib/teletype -l test-theme.el
-f ert-run-tests-batch-and-exit` checks host-resolved face attributes, the
native default face, and structured line-number gutters.

### Seam note

The canonical transport would be the Agency WS (`futon3c/emacs/futon-agency-ws.el`),
but it carries `peripheral_event` frames from server to a registered client only
(`futon3c/src/futon3c/transport/peripheral_events.clj`). A terminal <-> host relay
over it needs server work: client-sent frames routed to another client. The snapshot
and key formats do not depend on the transport, so the TCP socket over ssh can be
swapped later.

### Not yet

- One host frame per host Emacs. Several terminals can watch it, but only the
  explicit keyboard owner may send keys, resize the frame, select a window or
  hold a line-editing grant.
- Native drafts and granted line editing remain off by default pending the final
  real-phone pass. Ordinary direct keys remain the default input path.
- Android Emacs's sfnt backend cannot draw the tested colour-emoji font; emoji
  therefore remains a missing-glyph box even though CJK, box drawing and Nerd
  Font private-use symbols have configured fallbacks.
- Touch selects a window and places point. Drag scrolling, long press and taps
  on structured completion candidates have not been implemented.
- The drawn-row fallback for an unrecognised multi-line completion UI has only
  a batch check; Vertico is the structured completion UI exercised on-device.
- Local echo covers only printable keys typed into a writable buffer; `DEL`, cursor
  motion and completion wait the full round trip.
