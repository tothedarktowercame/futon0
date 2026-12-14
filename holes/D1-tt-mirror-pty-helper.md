# D1: a helper-owned pty for tt-mirror

Date: 2026-12-14.  Discovery against Emacs 32.0.50 on Zone
(`Linux 6.8.0-31-generic`, pgtk build).  No live daemon or phone was used.

## Conclusion

**Recommended: proceed with a small, Linux/Python helper, in packets.**  A
process outside Emacs can own and continuously drain the pty master while
Emacs opens the named slave with `make-frame`.  In private-daemon experiments
this removed the output stall, delivered `C-g` to an otherwise busy Emacs, and
let Emacs route input to the tty frame without a Lisp `select-frame`.

The helper should not replace the snapshot server.  It should own only the pty
and a second authenticated input channel.  Snapshot authentication and P2 flow
control stay in Lisp.  The terminal encodes events to tty bytes and sends them,
with its P6 key number and snapshot-connection id, to the helper.  The helper
writes bytes to the master and exposes the highest written number per client in
a tiny atomic state file which the existing `post-command-hook` reads before it
advances `:acked`.

The experiments prove the pty mechanics on Zone.  They do not prove Android
OpenSSH stream-local forwarding, nor the final state-file acknowledgement
scheme; those belong in implementation packets with acceptance tests.

## Prototype and experiment artifacts

All scratch artifacts are under `/tmp/tt-d1/`:

- `pty_helper.py`: opens a pty, publishes its slave path, listens on a mode-600
  Unix socket, continuously drains master output, and copies socket bytes to
  the master.  It has `--cooked` to test who configures termios.
- `send.py`: writes hex bytes to the helper's Unix socket.
- `helper-frame.el`: makes an Emacs tty frame on the published slave path.
- `m1-current.sh`, `m1-helper.sh`: identical 60,000-redisplay workloads with
  the current Emacs-owned master and the externally drained master.
- `route.sh`: selects a desk tty, waits in an eval, and injects a helper key.
- `m1-current-clean.out`, `m1-helper.out`, `basic.out`, `cg-state.out`,
  `cg-after.out`, `route.out`, `termios.diff`, `resize.out`, and `death.out`:
  captured outputs cited below.

The prototype is deliberately not production-ready: its nonblocking master
write retries in place on `EAGAIN`, which could temporarily stop its output
drain.  Production code must queue bounded input and return to `poll`/selectors,
always servicing master readability.

## 1. M1: what fills and what blocks

### Current arrangement

**Observed.**  Run:

```sh
timeout 15 /tmp/tt-d1/m1-current.sh
```

The script makes a 250x80 tty frame on a pty whose master is an Emacs process
object with filter `ignore`, then selects it and performs 60,000 iterations of
`message` plus forced redisplay without returning to the event loop.  Result:

```text
pid=1806598 wchan=wait_woken state=S
syscall=... Operation not permitted
eval=TIMEOUT
```

The daemon did not answer a two-second `emacsclient` probe and had to be killed
by the script (the script kills only the PID it started).  Reading
`/proc/PID/syscall` was denied, so the exact kernel call was not directly
observed.

**Reasoning, high confidence.**  Redisplay writes terminal output on the slave
side.  The only master reader is the Emacs process filter, and filters cannot
run while Emacs is inside the redisplay loop.  Once the pty output queue fills,
Emacs's slave-side tty `write(2)` sleeps in `wait_woken`.  It is not the
`process-send-string` that injects keys and it is not a network-socket write.

### External drain control

**Observed.**  Run:

```sh
timeout 30 /tmp/tt-d1/m1-helper.sh
```

With the same dimensions, message size, redisplay call and 60,000 iterations,
but with `pty_helper.py` draining the master, the result was:

```text
eval=(59999 t)
pid=1806864 wchan=do_select state=S
```

The workload completed and the daemon returned to its normal selector wait.
This control makes the blocked slave-output write explanation substantially
stronger than the earlier `wait_woken` observation alone.

### Was the original H1 reproduction actually M1?

**Observed (review progress plus this experiment).**  The earlier 250x80 stall
occurred with one healthy network client on both pre-P2 and post-P2 code.  The
new no-network experiment reproduces the same unresponsive/`wait_woken` state.

**Conclusion.**  The historical H1 experiment did not isolate its network
socket from the pty output queue, so its attribution to a slow client cannot be
confirmed.  It was probably M1, or at least M1 was sufficient for the reported
symptom.  This does not invalidate P2: P2's one-outstanding-message construction
and timeout independently bound each network client's queued snapshot data.

## 2. Making a frame on a helper's slave

**Observed.**  The helper calls `pty.openpty`, retains the master, and publishes
`os.ttyname(slave)`.  This was sufficient:

```elisp
(make-frame `((window-system . nil)
              (tty . ,slave-path)
              (tty-type . "xterm-256color")
              (name . "d1-helper")))
```

Writing `C-x b helperbuf RET abc` to the helper socket created `helperbuf` with
text `"abc"`; `last-event-frame` was the helper frame (`basic.out`).  The frame
parameter `tty` was the published `/dev/pts/N`.

**Observed: termios.**  Starting the helper with a normal cooked slave and
comparing `stty -a -F SLAVE` before and after `make-frame` (`termios.diff`)
showed that Emacs disabled canonical mode and echo, disabled the usual signal
characters, and enabled output processing.  Thus Emacs configures the slave;
the helper need not put it in raw mode.  The helper must keep the master open
and drain it.

**Reasoning.**  The helper may close its duplicate slave fd after Lisp confirms
that `make-frame` succeeded; Emacs then remains the slave owner.  A production
startup handshake should do this so the helper does not accidentally keep the
slave alive across an Emacs-side close.

**Observed: initial size.**  Setting `TIOCSWINSZ` before `make-frame` gave the
requested width.  A 93x31 pty yielded frame width 93 and height 30 because the
fresh tty frame retained one menu-bar line; tt-mirror already removes that line.

**Observed: resize.**  `resize.out` records:

```text
(80 . 23) (80 . 23) (100 . 39)
```

Changing the slave winsize from 80x24 to 100x40 did not update Emacs by itself.
After `kill -WINCH EMACS_PID`, it did.  The production resize path therefore
needs `TIOCSWINSZ` (master or slave) plus an explicit SIGWINCH to Emacs, as the
current Lisp code already does for the `sleep` holder.

## 3. C-g while Emacs is busy

**Observed.**  In a helper tty frame, the experiment sent:

```elisp
M-: (progn (setq d1-busy-started t) (while t)) RET
```

through the helper socket.  A one-second `emacsclient` probe timed out
(`cg-state.out`: `before-busy`).  An outside Python process then wrote byte
`07` to the helper socket.  One second later the daemon answered:

```text
(t t)
```

where the second `t` means `*Messages*` contained `Quit` (`cg-after.out`).
Therefore a helper-delivered C-g reaches and interrupts busy Emacs without a
Lisp process filter running.

## 4. Frame routing without `select-frame` in a filter

**Observed.**  Run `/tmp/tt-d1/route.sh`.  It creates the helper frame and a
second tmux/`emacsclient -t` desk frame, selects the desk frame, starts this eval:

```elisp
(let ((before (selected-frame)))
  (sit-for 2)
  (list :same-frame (eq before (selected-frame))
        :now-helper (eq (selected-frame) d1-frame)))
```

and writes `x` directly to the helper master during the wait.  Output:

```text
(:same-frame t :now-helper nil)
(:text "x" :last-helper t :selected-helper t)
```

The eval retained its desk frame throughout the wait.  After it returned, Emacs
read the queued tty event, associated it with the helper frame, inserted `x` in
that frame's buffer, and naturally selected that frame for the command.  This
is the desired distinction: frame selection occurs at normal keyboard command
dispatch, not asynchronously inside unrelated running Lisp.

**Scope.**  This directly covers the reproduced H3 eval case.  It also supports
the expected desk type-ahead behavior, but simultaneous type-ahead from both
ttys was not stress-tested and should have its own implementation acceptance
test.

## 5. Protocol and division of responsibility

### Stays in Lisp

- Snapshot construction/rendering, P2 one-outstanding snapshot flow control,
  heartbeat, and slow snapshot-client eviction.
- P1 token generation/file lifecycle and authentication of the snapshot
  connection.
- Per-snapshot `:self-insert` and P6 acknowledgement publication.
- `post-command-hook`: only when the mirror frame finishes a complete command
  and no input is pending, read the helper's local state and advance each
  snapshot client's `:acked`.
- Host lifecycle, error reporting, and deliberate `(:bye)` detach.

### Moves to the helper/terminal input channel

- The terminal encodes its already validated Emacs event with the existing
  `tt-mirror-encode`; the host Lisp filter no longer encodes or writes keys.
- The helper owns the pty master, drains all slave output, authenticates input
  clients, validates bounded monotonic key numbers, decodes hex bytes, writes
  them to the master, and records the highest fully written number per client.
- Resize should go through the helper, which owns the pty: apply winsize and
  signal the recorded Emacs PID with SIGWINCH.

### Proposed wire shape

Use a mode-600 Unix stream socket under `~/.cache/tt-mirror/PORT.input.sock`.
Forward a second phone-local TCP port to it with OpenSSH stream-local forwarding.
Keep the existing TCP connection for snapshots.

Lisp extends snapshot hello to include a random connection id, for example
`(:hello TOKEN :client "128-bit-id")`.  The input channel is deliberately easy
to parse without an Elisp reader:

```text
HELLO <token-hex> <client-id-hex>\n
KEY <decimal-n> <hex-tty-bytes>\n
SIZE <cols> <lines>\n
```

Limits: fixed token/id lengths, monotonically increasing positive `n`, bounded
line and byte lengths, and the same 1..1000 size range as P4.  The helper
compares the token without an early differing-byte exit.  It atomically rewrites
a mode-600 state file containing `<client-id> <highest-written-n>` only after
the complete tty byte string has been accepted by the master.  Lisp maps the
random id to its authenticated snapshot process.

**Reasoning.**  A pipe from helper to an Emacs process filter is insufficient
for exact P6 ack timing: after C-g interrupts a busy command, `post-command-hook`
may run before that filter.  Reading a tiny local state file synchronously from
the hook avoids that ordering race.  An mmap or fixed binary status page could
replace it later if measurement shows file reads matter.

Old terminals can retain the current Lisp key path for one compatibility
packet, but the helper path must be the default before claiming H3/M3 fixed.

## 6. Risks and failure behavior

- **Portability (reasoning):** the prototype uses Linux/Unix ptys, Unix sockets,
  `TIOCSWINSZ`, and signals, all present on Zone.  It does not depend on X or the
  pgtk display.  Python 3 standard-library availability must be made an explicit
  startup check.  OpenSSH support for `-L local-port:/unix/socket` on the phone
  remains untested.
- **Input backpressure (reasoning):** never block while writing input to the
  master.  Use nonblocking IO, a small bounded queue, and `poll`; continue
  draining master output even when input is not writable.  Drop the input
  connection on queue overflow rather than risk recreating M1.
- **Security (reasoning):** the Unix socket and state file are mode 600 in a
  mode-700 directory.  The phone-side forwarded TCP listener is still reachable
  by phone apps/pages, so P1 authentication remains mandatory.  Do not accept
  raw bytes before HELLO.  Do not trust client ids without the token.
- **Lifetime (reasoning):** start the helper as a no-query child, record its PID,
  and kill/wait only that exact child on host stop.  Use `PR_SET_PDEATHSIG` only
  if a C wrapper is chosen; otherwise a parent-PID watchdog plus socket EOF is
  needed so a crashed Emacs does not leave a helper/socket behind.
- **Helper death (observed):** killing `pty_helper.py` closed the master; one
  second later `(frame-live-p d1-frame)` was nil while the private daemon still
  answered (`death.out`).  Production Lisp must treat helper exit as a mirror
  failure, send `(:bye)`, remove socket/state/token files, and never silently
  recreate a frame until a fresh helper and token are ready.
- **Emacs death (reasoning):** the helper sees master `EIO`/hangup and exits,
  removing its Unix socket in `finally`; startup should remove only a stale
  socket whose recorded owner is dead.
- **Output loss (reasoning):** helper-drained tty bytes are intentionally
  discarded because snapshots come from Emacs state.  They must not be logged:
  terminal output can contain prompts or secrets before P7/P8 hardening.
- **Multiple writers (reasoning):** serialized helper writes preserve byte
  order but do not provide keyboard ownership.  Existing multi-terminal
  semantics remain; a later roles/keyboard-owner feature is separate.

## Proposed implementation packets

1. **D1a — helper owns and drains the pty.**  Add the packaged helper and make
   `tt-mirror-host-start` build its frame on the helper's published slave.
   Keep the Lisp key path temporarily.  Acceptance: the 60,000-redisplay M1
   workload completes; helper exit removes the mirror frame and cleanly detaches
   clients; ordinary relay tests pass.
2. **D1b — authenticated helper input channel.**  Add the mode-600 Unix socket,
   HELLO/token validation, bounded parser/queue, KEY-to-master path, and SIZE
   ioctl/SIGWINCH.  Acceptance: unauthenticated bytes never reach Emacs; a valid
   raw client types; resize matches; a non-reading/overproducing input client is
   dropped while output draining continues.
3. **D1c — terminal dual channel and P6 state handoff.**  Add client ids, terminal
   tty-byte encoding, the second SSH forward, atomic helper state, and hook-side
   per-client ack reads.  Acceptance: all P6 prefix/second-client/wheel tests pass
   through the helper; numbered bursts do not ack until every queued command has
   run; reconnect gets a fresh id.
4. **D1d — remove Lisp key injection and `select-frame`.**  Delete the normal
   host-filter pty write/select path (optionally retain an explicitly named
   compatibility mode for one release).  Acceptance: `route.sh` as a test leaves
   a waiting desk eval's selected frame unchanged, helper keys run in the mirror
   frame, simultaneous desk type-ahead stays on the desk, and no host-filter key
   write remains.
5. **D1e — busy interrupt and lifecycle hardening.**  Wire helper failure,
   parent death, cleanup, diagnostics, and startup rollback.  Acceptance: helper
   C-g interrupts `(while t)` within a bound; killing helper detaches without
   killing Emacs; killing the private Emacs leaves no helper/socket/state file;
   repeated failed starts leak no processes or ptys.

Do not combine D1a-D1e: the drain-only packet closes M1 independently, while
the later packets change security and acknowledgement boundaries and merit
separate review.
