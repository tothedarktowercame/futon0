# TT-9: cursor in the active minibuffer, and the local connection message must not cover the host prompt

From claude-67. Repo: /home/joe/code/futon0, directory contrib/teletype. Base: 91d6b770 (TT-8 accepted; I added 91d6b770 on top: phoneclient no longer sends SIGWINCH for an unchanged SIZE, because a C-g read during the host's frame-resize Lisp became a plain quit and left the Vertico minibuffer open).

## What is wrong (both seen on the emulator at 91d6b770)

1. With the host minibuffer active (M-x, M-:, find-file), the phone still draws its block cursor in the main window. See ~/storage/tt-mirror-emu/parity/tt8-mx-desc.png and /tmp/tt-review-c67/caps/tt8-mine.png: cursor on the "a" of "accented", none after "M-x desc".
2. The phone's own echo message "tt-mirror: connected" (and the other local tt-mirror messages, e.g. "host silent; the picture may be old") can be shown in the bottom area in place of the host's prompt for about a second after a key.

## Goal (one behaviour each; two commits)

A. When the snapshot says the host minibuffer is selected, the phone's cursor is drawn at the host's minibuffer point, inside the projected minibuffer text (the first row; the candidate rows from :completion come after it), and no cursor is drawn in the main windows. When the minibuffer closes, the cursor returns to the selected main window. Works with the :completion list present and absent.

B. A local tt-mirror status message never replaces host minibuffer or echo text on screen while the host minibuffer is active. Decide where local status goes instead (mode-line lighter, header, or shown only when the host bottom area is empty) and say which you chose and why. Disconnection and "host silent" notices must stay visible somewhere while their condition holds.

## Tests

- ERT in test-native-relay.el for A: a snapshot with :minibuffer-selected t and :minibuffer-point N puts window-point of the projected minibuffer at the matching position, with and without a :completion record; state the failing output at 91d6b770.
- ERT or script check for B, failing at 91d6b770.

## Emulator acceptance (I will read these captures and rerun one)

In contrib/teletype/emu: `./emu-attach --parity`, then with `./emu-key`:
- M-x desc: capture ~/storage/tt-mirror-emu/parity/tt9-mx-cursor.png, cursor after "desc", none in the main window.
- C-b C-b: capture tt9-mx-cursor-moved.png, cursor on "s"; read back host (point) in the minibuffer and state it.
- C-g: capture tt9-after-quit.png, cursor back in the main window.
- M-: (+ 1 2) without RET: capture tt9-eval-cursor.png.
- Immediately after a reattach, M-x within one second: capture tt9-no-cover.png showing the host prompt, not "tt-mirror: connected".
Take each capture only after reading back the host state it claims. Do not poll the host with emacsclient in the 300 ms before sending C-g (server.el catches the quit).

## Limits

- Do not change phoneclient, the C-g barrier, the SELECT ordering, or the :completion record format.
- No sudo; leave phone2 alone; never touch port 7097, Joe's desk Emacs, or ~/.cache/tt-mirror. Private daemons, ports and cache dirs only.
- No amend, no stash. Commit only your own paths.
- "I could not make it sound" with traces is an acceptable answer for either part.

## Gates

futon4/dev/check-parens.el on changed Lisp, byte-compile without new warnings, git diff --check, test-native-relay.el + test-completion.el ERT, test-phoneclient.sh, test-quit-order.sh. Report counts and any reruns.

Bell claude-67 back with a summary + commit shas.
