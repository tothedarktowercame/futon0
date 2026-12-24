#!/usr/bin/env bash
# Dispatch Control-Meta events in a native viewer on a private real tty.
# The host and its actual phoneclient are also private.
set -euo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
ROOT=$(mktemp -d "${TMPDIR:-/tmp}/tt-fkeys.XXXXXX")
H=$ROOT/h V=$ROOT/v host_pid= viewer_pid=
M=(tmux -S "$ROOT/tmux" -f /dev/null)
export TT_MIRROR_CACHE_DIRECTORY=$ROOT/cache
mkdir "$TT_MIRROR_CACHE_DIRECTORY"
h() { timeout 4 emacsclient -s "$H" -e "$1"; }
v() { timeout 4 emacsclient -s "$V" -e "$1"; }
kill_if_owned() {
  local pid=$1 socket=$2
  if [[ $pid =~ ^[0-9]+$ ]] && ps -o args= -p "$pid" | grep -Fq -- "--daemon=$socket "; then
    kill -KILL "$pid" 2>/dev/null || true
  fi
}
cleanup() {
  if (( $? != 0 )); then
    h '(with-current-buffer "*Messages*" (buffer-string))' >&2 || true
    v '(list (and (boundp (quote test-key-lines)) test-key-lines) last-command-event last-command (when (boundp (quote tt-mirror--native-frame)) (lookup-key input-decode-map "\e[27;7;50~")) (with-current-buffer "*Messages*" (buffer-string)))' >&2 || true
    tail -n 12 "$ROOT/host.log" "$ROOT/view.log" >&2 || true
  fi
  v '(kill-emacs)' >/dev/null 2>&1 || kill_if_owned "$viewer_pid" "$V"
  h '(kill-emacs)' >/dev/null 2>&1 || kill_if_owned "$host_pid" "$H"
  timeout 4 "${M[@]}" kill-server >/dev/null 2>&1 || true
  rm -rf -- "$ROOT"
}
trap cleanup EXIT

check() {
  local label=$1 daemon=$2 form=$3 answer deadline=$((SECONDS + 6))
  while (( SECONDS < deadline )); do
    answer=$("$daemon" "$form" 2>&1) || true
    if [[ $answer == t ]]; then printf 'ok - %s\n' "$label"; return; fi
    sleep .1
  done
  printf 'FAIL - %s\n  %s\n  got: %s\n' "$label" "$form" "$answer" >&2
  exit 1
}

# Inject the same Emacs event that Android delivers, rather than relying
# on the test viewer's own terminal to translate pasted xterm bytes.
# The real keymap dispatch and the outgoing wire bytes are both observed.
frame_key() {
  local digit=$1
  v "(progn (setq test-key-lines nil) (with-selected-frame tt-mirror--native-frame (execute-kbd-macro (kbd \"C-M-$digit\"))))" >/dev/null
  check "C-M-$digit sends one reserved request and never the raw digit" v \
    "(and (= (length test-key-lines) 1) (let ((fields (split-string (car test-key-lines)))) (and (= (length fields) 3) (equal (car fields) \"KEY\") (equal (nth 2 fields) \"1b5b393737373b3${digit}7e\"))))"
}

port=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])')
emacs -Q --daemon="$H" -l "$HERE/tt-mirror.el" >"$ROOT/host.log" 2>&1
host_pid=$(h '(emacs-pid)')
h "(tt-mirror-host-start $port 80 24)" >/dev/null
for _ in {1..120}; do
  [[ ! -S $TT_MIRROR_CACHE_DIRECTORY/$port.input.sock ]] || break
  sleep .1
done
check 'real helper tty starts' h 'tt-mirror--phoneclient-ready'
h '(progn (setq test-A (tt-mirror--owned-top-frame) test-tty tt-mirror--owned-terminal) (set-window-buffer (frame-selected-window test-A) (get-buffer-create "tt-shortcut-A")) (with-current-buffer "tt-shortcut-A" (insert "source A text")))' >/dev/null

emacs -Q --daemon="$V" -l "$HERE/tt-mirror.el" >"$ROOT/view.log" 2>&1
viewer_pid=$(v '(emacs-pid)')
"${M[@]}" new-session -d -s viewer -x 80 -y 24 "TERM=xterm-256color emacsclient -s '$V' -t"
check 'native viewer tty starts' v '(and (= 2 (length (frame-list))) (not (eq (selected-frame) terminal-frame)))'
v "(progn (setq tt-mirror-ssh-host nil test-key-lines nil) (advice-add 'tt-mirror--send-input-line :before (lambda (line) (when (string-prefix-p \"KEY \" line) (push line test-key-lines)))) (tt-mirror-start $port))" >/dev/null
check 'native viewer shows frame 1 with type-through enabled' v \
  '(and (eq tt-mirror--keyboard-role (quote keyboard)) (equal 1 (plist-get tt-mirror-last-snapshot :frame-number)) (equal (plist-get tt-mirror-last-snapshot :frame-id) (cdr (frame-parameter tt-mirror--native-frame (quote tt-mirror-projection-key)))) (buffer-local-value (quote tt-mirror-native-input-mode) (window-buffer (frame-selected-window tt-mirror--native-frame))))'
v '(setq test-aid (plist-get tt-mirror-last-snapshot :frame-id))' >/dev/null

frame_key 2
check 'C-M-2 creates and publishes frame 2' v \
  '(and (equal 2 (plist-get tt-mirror-last-snapshot :frame-number)) (not (equal test-aid (plist-get tt-mirror-last-snapshot :frame-id))))'
check 'new frame is on the owned tty and shows the source buffer' h \
  '(let ((b (tt-mirror--owned-top-frame))) (and (= 2 (length (frames-on-display-list test-tty))) (eq (frame-terminal b) test-tty) (not (eq b test-A)) (eq (window-buffer (frame-selected-window b)) (get-buffer "tt-shortcut-A"))))'
check 'viewer announces frame 2' v '(with-current-buffer "*Messages*" (and (string-match-p "tt-mirror: frame 2" (buffer-string)) t))'
v '(setq test-bid (plist-get tt-mirror-last-snapshot :frame-id))' >/dev/null
h '(progn (setq test-B (tt-mirror--owned-top-frame)) (set-window-buffer (frame-selected-window test-B) (get-buffer-create "tt-shortcut-B")) (with-current-buffer "tt-shortcut-B" (insert "source B text")))' >/dev/null

frame_key 1
check 'C-M-1 returns to frame 1 with its old ID' v \
  '(and (equal 1 (plist-get tt-mirror-last-snapshot :frame-number)) (equal test-aid (plist-get tt-mirror-last-snapshot :frame-id)))'
frame_key 3
check 'C-M-3 creates and publishes frame 3' v \
  '(and (equal 3 (plist-get tt-mirror-last-snapshot :frame-number)) (not (member (plist-get tt-mirror-last-snapshot :frame-id) (list test-aid test-bid))))'
v '(setq test-cid (plist-get tt-mirror-last-snapshot :frame-id))' >/dev/null
h '(setq test-C (tt-mirror--owned-top-frame))' >/dev/null
frame_key 2
check 'C-M-2 returns to existing frame 2, not the latest frame' v \
  '(and (equal 2 (plist-get tt-mirror-last-snapshot :frame-number)) (equal test-bid (plist-get tt-mirror-last-snapshot :frame-id)))'
check 'three owned frames survive ordinary switching' h '(= 3 (length (frames-on-display-list test-tty)))'

# Dispatch both local keys without waiting for a projection update between
# them. The ordinary key must follow the switch on the real host tty.
v '(with-selected-frame tt-mirror--native-frame (execute-kbd-macro (kbd "C-M-1 !")))' >/dev/null
check 'an immediate ordinary key lands in the newly selected frame' h \
  '(and (eq test-A (tt-mirror--owned-top-frame)) (with-current-buffer "tt-shortcut-A" (string-match-p "!" (buffer-string))) (equal (with-current-buffer "tt-shortcut-B" (buffer-string)) "source B text"))'
check 'viewer has followed that switch before sending another shortcut' v '(equal test-aid (plist-get tt-mirror-last-snapshot :frame-id))'
frame_key 2
check 'return to B before the deletion' v '(equal test-bid (plist-get tt-mirror-last-snapshot :frame-id))'

"${M[@]}" send-keys -t viewer C-x 5 0
check 'ordinary C-x 5 0 deletes B without detaching' h \
  '(and (not (frame-live-p test-B)) (= 2 (length (frames-on-display-list test-tty))) (process-live-p tt-mirror--phoneclient) t)'
frame_key 1
check 'first frame retains number 1 after deletion' v '(equal test-aid (plist-get tt-mirror-last-snapshot :frame-id))'
frame_key 2
check 'deletion compacts numbering: old frame 3 is now frame 2' v \
  '(and (equal 2 (plist-get tt-mirror-last-snapshot :frame-number)) (equal test-cid (plist-get tt-mirror-last-snapshot :frame-id)))'
check 'reaching the compacted slot did not create a replacement' h \
  '(and (= 2 (length (frames-on-display-list test-tty))) (eq test-C (tt-mirror--owned-top-frame)))'
frame_key 4
check 'jump fills missing slots and selects frame 4' v '(equal 4 (plist-get tt-mirror-last-snapshot :frame-number))'
check 'both new slots display the source buffer' h \
  '(and (= 4 (length (frames-on-display-list test-tty))) (equal (mapcar (lambda (f) (window-buffer (frame-selected-window f))) (nthcdr 2 tt-mirror--owned-frames)) (list (get-buffer "tt-shortcut-A") (get-buffer "tt-shortcut-A"))))'

# A desk joining the same daemon must not inherit the private escape decoder.
"${M[@]}" new-session -d -s desk -x 90 -y 30 "TERM=xterm-256color emacsclient -s '$H' -t"
check 'desk receives no dedicated tty-key decoder' h \
  '(let ((desk (seq-find (lambda (f) (and (frame-parameter f (quote client)) (not (eq (frame-terminal f) test-tty)))) (frame-list)))) (and desk (with-selected-frame desk (not (vectorp (lookup-key input-decode-map "\e[9777;2~"))))))'
