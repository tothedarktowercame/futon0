# TN: the headless editor (tt-mirror, sam, Neovim, Xi, Arxana)

Joe and claude-29, 2026-12-14. A note to think from, not a plan. It
collects a discussion held while tt-mirror's review packets were being
worked through (`E-tt-mirror-review.md`, `D1-tt-mirror-pty-helper.md`).

## What tt-mirror separates

Emacs normally keeps three things in one process: the editing state
(buffers, point, kill ring, undo, processes), the display, and the
keyboard. tt-mirror leaves the state in a daemon on Zone (emacs-graph) and
puts the keyboard and the screen on the phone.

What crosses the wire is not a picture. After D1a, `phoneclient` drains and
discards the terminal bytes the frame's redisplay writes; nobody reads
them. The phone receives a snapshot built from Lisp state: windows and
their edges, rows with faces, point, mode, header and tab lines, the
minibuffer's rows, and a few promises about the next key (`:self-insert`,
`:acked`). tmux and VNC send a screen; mosh sends a screen and guesses at
it. tt-mirror sends a description of an editor, which is why the phone can
do what a terminal cannot: echo only where the host says a key will insert
itself, offer line mode at a prompt (L2), or open a URL locally (Q17).

Joe's framing: this abstracts the editing function from an editor. A
"headless editor" sounds like a contradiction, but `ed` was one: an editor
whose display was a teletype. The name "teletype" fits better than it first
seemed.

## Precedents

- **sam** (Rob Pike, 1980s). Two programs: `sam` holds the files and runs
  commands; `samterm` does display and mouse; a protocol between them. You
  could run `samterm` locally and `sam` on a remote machine. This is
  tt-mirror's layout.
- **Neovim.** `nvim --embed` is an editor with no display; GUIs attach over
  its msgpack-RPC UI protocol (Neovide, the VS Code extension, Firenvim in
  browser text areas). The protocol moved from a cell grid towards
  structured parts (`ext_cmdline`, `ext_popupmenu`, `ext_messages`), as our
  snapshot did when the minibuffer got its own rows.
- **Xi** (Raph Levien, Google). A core with front ends over JSON-RPC. Read
  his retrospective before comparing: as we understand it, keeping
  asynchronous edits from plugins and front ends consistent was the hard
  part. tt-mirror avoids it by keeping one authority (the host) and letting
  the client predict only what the host declares safe. L3 (a local copy of
  the whole buffer) would have been Xi's direction, and it is not queued.
  Joe knows Raph from Metamath/Ghilbert; a release, with the protocol
  written down, could go to him for comment.

## Directions

1. **Write the snapshot down as a protocol** (with Q11, the host/terminal
   split): each field, and what it promises. Then a second client can be
   written against the document rather than against `tt-mirror.el`.
2. **Clients that are not Emacs.** A browser page, an Android widget,
   voxterm (the snapshot already says where the input line and echo area
   are), or an agent. Q13 (one viewer holds the keyboard) is then the
   consent mechanism for an agent typing.
3. **The phone as a read-write dialog** (Joe's "yad" analogy). Line mode
   turned around: the host asks, the phone edits the answer locally, the
   text goes back. A `read-passwd` typed on the phone is the first case.
4. **Addresses on the wire.** The ※ dispatcher (`futon4/dev/mojira-dispatch.el`)
   reads shortcodes and `arxana://` URIs, and already has two front ends:
   the Emacs prompt and Mojira in code-server, over `/arxana/v1`. Q17 could
   carry ※ addresses as well as URLs: the host says "open this", the phone
   decides whether to open it locally or in the mirror.
5. **Arxana as the core, Emacs as the editor.** The reverse of today: the
   JVM holds the documents and Emacs is the smart terminal. Open questions
   are Xi's: edits as operations or as regions, who settles a conflict, how
   much Emacs predicts. Study before building.

## Prediction: where it can run

mosh predicts on the client because the delay it hides is the client-host
round trip; a predictor on the host answers only after that trip. So:

- **phoneclient stays tiny.** Its one duty is never to stop reading the
  pty. In the shared JVM a GC pause or a reload would stop the drain and
  bring back M1, and restarting the mirror would mean restarting the JVM.
- **The host can predict ahead.** It can ship, in the snapshot, what the
  likely next keys would do (L1 is the simple form: what DEL, C-f, M-b do
  here), and the phone applies an outcome when the matching key arrives. A
  JVM service could compute richer outcomes from the same snapshot stream,
  outside the pty path.
- **The phone can run a small predictor of its own** (Joe: edge computing,
  "something minimal to run in the phone's Elisp interpreter", rather than
  the War Machine's full AIF engine). A first version could be:
  - *Predictions:* for each key, the row the phone expects (from
    `:self-insert`, and later from L1's shipped outcomes).
  - *Prediction error:* when the snapshot arrives, compare the expected row
    with the actual one. Count confirmations and misses per context (major
    mode, key class: printable, DEL, motion, prefix).
  - *Precision:* a confirmation rate per context, decaying over time.
  - *Policy:* echo without underline where precision is high, echo with
    underline where it is middling, do not echo where it is low. Today's
    rule is fixed (underline only when the host is late); this would learn
    it per context.
  - *Record:* keep the misses (context, expected, actual) in a small ring
    buffer, so the War Machine can study them offline. The phone learns a
    little; Zone learns from what the phone saw.
  This is a few hundred lines of Elisp, uses only what the snapshot already
  carries, and has a clean test: replay a recorded session (Q12) and count
  wrong echoes before and after.
