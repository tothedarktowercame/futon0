#!/usr/bin/env bash
# Real tty lifecycle/layout test. The viewer drives the packaged phoneclient;
# a second tty on the same private daemon stands in for the desk.
set -euo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
ROOT=$(mktemp -d "${TMPDIR:-/tmp}/tt-own.XXXXXX")
H=$ROOT/h V=$ROOT/v
host_pid= viewer_pid=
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
  local status=$?
  if (( status != 0 )); then tail -n 20 "$ROOT/host.log" "$ROOT/view.log" >&2 || true; fi
  v '(kill-emacs)' >/dev/null 2>&1 || kill_if_owned "$viewer_pid" "$V"
  h '(kill-emacs)' >/dev/null 2>&1 || kill_if_owned "$host_pid" "$H"
  timeout 4 "${M[@]}" kill-server >/dev/null 2>&1 || true
  rm -rf -- "$ROOT"
}
trap cleanup EXIT

free_port() {
  python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])'
}
check() {
  local text=$1 server=$2 expression=$3 answer deadline=$((SECONDS + 5))
  while (( SECONDS < deadline )); do
    answer=$("$server" "$expression" 2>&1) || true
    if [[ $answer == t ]]; then echo "ok - $text"; return; fi
    sleep .1
  done
  printf 'FAIL - %s\n  %s\n  got: %s\n' "$text" "$expression" "$answer" >&2
  exit 1
}
send() { v "(dolist (e (list $1)) (tt-mirror-send-event e))" >/dev/null; }
start_owned() {
  port=$(free_port)
  h "(tt-mirror-host-start $port 80 24)" >/dev/null
  # Do not contend for emacsclient eval while its tty client is attaching.
  local socket=$TT_MIRROR_CACHE_DIRECTORY/$port.input.sock
  for _ in {1..100}; do
    [[ ! -S $socket ]] || break
    sleep .1
  done
  check 'owned host starts' h 'tt-mirror--phoneclient-ready'
  h '(setq test-launch tt-mirror--frame test-owned-tty (frame-terminal test-launch))' >/dev/null
  v "(tt-mirror-connect \"localhost\" $port)" >/dev/null
  check 'viewer receives the pinned frame' v '(and tt-mirror-last-snapshot (process-live-p tt-mirror--connection) t)'
}

emacs -Q --daemon="$H" -l "$HERE/tt-mirror.el" >"$ROOT/host.log" 2>&1
host_pid=$(h '(emacs-pid)')
emacs -Q --daemon="$V" -l "$HERE/tt-mirror.el" >"$ROOT/view.log" 2>&1
viewer_pid=$(v '(emacs-pid)')
"${M[@]}" new-session -d -s desk -x 90 -y 30 "TERM=xterm-256color emacsclient -s '$H' -t"
check 'private desk tty starts' h '(= 2 (length (frame-list)))'
"${M[@]}" send-keys -t desk C-g
check 'desk is selected' h '(not (eq (selected-frame) terminal-frame))'
h '(setq test-desk (selected-frame) test-desk-tty (frame-terminal test-desk))' >/dev/null
start_owned
check 'mouse decoding belongs to the owned tty only' h \
  '(and (terminal-parameter test-owned-tty (quote xterm-mouse-mode)) (not (terminal-parameter test-desk-tty (quote xterm-mouse-mode))))'

v '(setq test-wire-id (plist-get tt-mirror-last-snapshot :frame-id) test-connection tt-mirror--connection)' >/dev/null
send '24 ?5 ?2'
check 'new owned sibling has no menu line and uses all 24 rows' h \
  '(let ((top (tty-top-frame test-owned-tty))) (and (not (eq top test-launch)) (= 2 (length (frames-on-display-list test-owned-tty))) (= 0 (frame-parameter top (quote menu-bar-lines))) (= 24 (frame-height top))))'
h '(setq test-sibling (tty-top-frame test-owned-tty) test-owned-viewer (car tt-mirror--clients) test-owned-helper tt-mirror--phoneclient)' >/dev/null
check 'showing the sibling does not repin publication in part 1' h \
  '(and (eq tt-mirror--frame test-launch) (equal (plist-get tt-mirror--last :frame-id) (cdr (assq test-launch tt-mirror--frame-ids))))'
"${M[@]}" send-keys -t desk C-x 5 2
check 'a new desk frame still gets the default menu line' h \
  '(and (eq (frame-terminal (selected-frame)) test-desk-tty) (not (eq (selected-frame) test-desk)) (= 2 (length (frames-on-display-list test-desk-tty))) (= 1 (frame-parameter (selected-frame) (quote menu-bar-lines))))'
check 'owned top is independent of selected desk frame' h \
  '(eq test-sibling (tt-mirror--owned-top-frame))'
h '(setq test-desk-sibling (selected-frame) test-desk-size (cons (frame-width) (frame-height)))' >/dev/null

send '24 ?5 ?o'
check 'phone returns to launch frame' h '(eq test-launch (tt-mirror--owned-top-frame))'
send '24 ?5 ?0'
check 'deleting the launch frame keeps its sibling, helper and same viewer' h \
  '(and (not (frame-live-p test-launch)) (eq test-sibling (tt-mirror--owned-top-frame)) (not tt-mirror--frame) (eq test-owned-helper tt-mirror--phoneclient) (process-live-p test-owned-helper) (memq test-owned-viewer tt-mirror--clients) (process-live-p test-owned-viewer) t)'
v '(setq test-after-deletion (float-time) test-seq tt-mirror--last-snapshot-seq)' >/dev/null
check 'viewer receives a heartbeat after pin deletion on the same connection' v \
  '(and (eq test-connection tt-mirror--connection) (process-live-p test-connection) (> tt-mirror--last-host-activity test-after-deletion) (equal test-seq tt-mirror--last-snapshot-seq) (stringp test-wire-id) (equal test-wire-id (plist-get tt-mirror-last-snapshot :frame-id)))'
v '(process-send-string tt-mirror--connection "(:size nil :cols 92 :lines 28)\n")' >/dev/null
check 'resize applies to the shown sibling even with no pin, not the desk' h \
  '(and (eq test-sibling (tt-mirror--owned-top-frame)) (= 92 (frame-width test-sibling)) (= 28 (frame-height test-sibling)) (equal test-desk-size (cons (frame-width test-desk-sibling) (frame-height test-desk-sibling))))'
# Observe the service at the end of the real deletion hook, not just after
# the helper sentinel has had a chance to clean up a lost client.
h '(add-hook (quote delete-frame-functions) (lambda (f) (when (eq f test-sibling) (setq test-stopped-at-delete (not tt-mirror--server)))) 80)' >/dev/null
send '24 ?5 ?0'
check 'last-frame deletion stops serving before the delete hook returns' h 'test-stopped-at-delete'
check 'deleting the last owned frame stops helper and service' h \
  '(and (not (terminal-live-p test-owned-tty)) (not (process-live-p test-owned-helper)) (not tt-mirror-host-mode) (not tt-mirror--owned-terminal) (not tt-mirror--server) (not (tt-mirror--owned-top-frame)) (terminal-live-p test-desk-tty) t)'
check 'viewer detaches on last-frame deletion' v '(not (process-live-p tt-mirror--connection))'

start_owned
send '24 ?5 ?2'
check 'explicit-stop scenario has two owned frames' h '(= 2 (length (frames-on-display-list test-owned-tty)))'
# Observe the real close call, so helper exit alone is not mistaken for
# Emacs deliberately closing all frames on the owned terminal.
h '(advice-add (quote delete-terminal) :before (lambda (tty &rest _) (setq test-explicit-close tty)))' >/dev/null
h '(tt-mirror-stop)' >/dev/null
check 'explicit stop closes only the owned tty and removes layout hook' h \
  '(and (eq test-explicit-close test-owned-tty) (not (terminal-live-p test-owned-tty)) (not (memq (quote tt-mirror--owned-frame-layout) after-make-frame-functions)) (= 2 (length (frames-on-display-list test-desk-tty))))'
check 'explicit stop detaches viewer' v '(not (process-live-p tt-mirror--connection))'

# Direct serve still pins a chosen frame on an unowned multi-frame tty.
# As in test-mirror.sh, a private sink satisfies the viewer input setup.
port=$(free_port)
h "(progn (set-window-buffer (frame-selected-window test-desk) (get-buffer-create \"tt-pinned\")) (with-current-buffer \"tt-pinned\" (insert \"unowned-pin-visible\")) (tt-mirror-serve test-desk $port))" >/dev/null
v "(progn (setq tt-mirror-input-open-function (lambda (_) (make-process :name \"test-input\" :command '(\"cat\") :connection-type 'pipe :noquery t))) (tt-mirror-connect \"localhost\" $port))" >/dev/null
check 'unowned tty shows a sibling rather than the chosen pin' h \
  '(and (not tt-mirror--owned-terminal) (eq tt-mirror--frame test-desk) (eq (tty-top-frame test-desk-tty) test-desk-sibling))'
check 'unowned viewer still receives the pinned frame' v \
  '(and (string-match-p "unowned-pin-visible" (prin1-to-string tt-mirror-last-snapshot)) t)'
h '(delete-frame test-desk)' >/dev/null
check 'deleting unowned pin stops service but does not kill its tty' h \
  '(and (not tt-mirror--server) (frame-live-p test-desk-sibling) (terminal-live-p test-desk-tty) t)'
check 'unowned viewer detaches' v '(not (process-live-p tt-mirror--connection))'
