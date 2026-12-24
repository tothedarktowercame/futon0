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
  if (( status != 0 )); then
    h '(with-current-buffer "*Messages*" (buffer-string))' >&2 || true
    tail -n 12 "$ROOT/host.log" "$ROOT/view.log" >&2 || true
  fi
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
  "${M[@]}" send-keys -t desk M-:
  "${M[@]}" send-keys -t desk -l "(tt-mirror-host-start $port 80 24)"
  "${M[@]}" send-keys -t desk Enter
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

start_host() {
  local together=${TT_MIRROR_TEST_TOGETHER:-$HOME/code/futon4a/lisp}
  emacs -Q --daemon="$H" -L "$together" -l "$HERE/tt-mirror.el" >"$ROOT/host.log" 2>&1
  host_pid=$(h '(emacs-pid)')
  "${M[@]}" new-session -d -s desk -x 90 -y 30 "TERM=xterm-256color emacsclient -s '$H' -t"
  check 'private desk tty starts' h '(= 2 (length (frame-list)))'
  check 'desk is selected' h '(not (eq (selected-frame) terminal-frame))'
  h '(setq test-desk (selected-frame) test-desk-tty (frame-terminal test-desk))' >/dev/null
}

emacs -Q --daemon="$V" -l "$HERE/tt-mirror.el" >"$ROOT/view.log" 2>&1
viewer_pid=$(v '(emacs-pid)')
start_host
start_owned
check 'mouse decoding belongs to the owned tty only' h \
  '(and (terminal-parameter test-owned-tty (quote xterm-mouse-mode)) (not (terminal-parameter test-desk-tty (quote xterm-mouse-mode))))'

# Use real frame/window/buffer IDs from the connected viewer, not snapshots
# constructed by the test (that would mutate the host identity tables).
h '(progn (setq test-aw (frame-selected-window test-launch) test-aw2 (split-window test-aw nil (quote below))) (set-window-buffer test-aw (get-buffer-create "tt-frame-A")) (set-window-buffer test-aw2 (get-buffer-create "tt-A-extra")) (with-current-buffer "tt-frame-A" (erase-buffer) (insert "prompt> abc") (setq-local agent-chat--input-start (copy-marker 9))) (set-window-point test-aw (with-current-buffer "tt-frame-A" (point-max))) (set-frame-parameter test-launch (quote name) "tt-A"))' >/dev/null
check 'viewer receives the launch frame A and its editable region' v \
  '(and (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :input-region) (string-match-p "tt-A-extra" (prin1-to-string tt-mirror-last-snapshot)) t)'
v '(progn (setq test-A tt-mirror-last-snapshot test-aid (plist-get test-A :frame-id) test-connection tt-mirror--connection) (advice-add (quote tt-mirror--accept-snapshot-message) :around (lambda (fn msg proc) (let ((snap (funcall fn msg proc))) (when snap (let ((id (plist-get snap :frame-id))) (unless (equal id test-received-frame) (push (cons id (plist-get msg :delta)) test-switches) (setq test-received-frame id)))) snap))) (setq test-received-frame test-aid test-switches nil))' >/dev/null
v '(let ((first (car (plist-get test-A :windows)))) (setq test-begin (list :window (plist-get first :id) :revision (plist-get (plist-get first :input-region) :revision)) test-a-other (plist-get (cadr (plist-get test-A :windows)) :id)) (tt-mirror--send-line-now "BEGIN" test-begin))' >/dev/null
check 'viewer gets a real line grant on A' v '(stringp (plist-get (plist-get tt-mirror-last-snapshot :line-grant) :id))'
v '(setq test-grant (plist-get (plist-get tt-mirror-last-snapshot :line-grant) :id))' >/dev/null

send '24 ?5 ?2'
check 'C-x 5 2 publishes a new frame B' v '(not (equal test-aid (plist-get tt-mirror-last-snapshot :frame-id)))'
check 'new owned sibling has no menu line and uses all 24 rows' h \
  '(let ((top (tty-top-frame test-owned-tty))) (and (not (eq top test-launch)) (= 2 (length (frames-on-display-list test-owned-tty))) (= 0 (frame-parameter top (quote menu-bar-lines))) (= 24 (frame-height top))))'
h '(progn (setq test-B (tty-top-frame test-owned-tty) test-owned-viewer (car tt-mirror--clients) test-owned-helper tt-mirror--phoneclient) (set-frame-parameter test-B (quote name) "tt-B") (set-window-buffer (frame-selected-window test-B) (get-buffer-create "tt-frame-B")) (setq test-bw2 (split-window (frame-selected-window test-B) nil (quote below))) (set-window-buffer test-bw2 (get-buffer-create "tt-preview")) (global-set-key (kbd "C-c n") (lambda () (interactive) (select-frame-by-name "tt-B"))))' >/dev/null
check 'viewer has B contents' v \
  '(and (string-match-p "tt-frame-B" (prin1-to-string tt-mirror-last-snapshot)) t)'
v '(setq test-bid (plist-get tt-mirror-last-snapshot :frame-id) test-b-other (plist-get (cadr (plist-get tt-mirror-last-snapshot :windows)) :id))' >/dev/null
check 'first wire snapshot across A to B is full' v '(equal (car test-switches) (cons test-bid nil))'
check 'the viewer model does not retain the previous frame' v \
  '(equal (mapcar (function car) (plist-get (cdar (plist-get tt-mirror--remote-model :hosts)) :frames)) (list test-bid))'
python3 - "$port" "$TT_MIRROR_CACHE_DIRECTORY/$port.token" "$(v 'test-bid' | tr -d '"')" <<'PY'
import json, pathlib, re, socket, sys
port, tokenfile, expected = sys.argv[1:]
with socket.create_connection(('127.0.0.1', int(port)), timeout=4) as client:
    token = pathlib.Path(tokenfile).read_text().strip()
    client.sendall(f'(:hello {json.dumps(token)})\n'.encode())
    for line in client.makefile(encoding='utf-8'):
        m = re.search(r':frame-id "([^"]+)"', line)
        if m:
            if m[1] != expected:
                sys.exit(f'FAIL - hello sends the shown frame: wanted {expected}, got {m[1]}')
            print('ok - hello sends the shown frame')
            break
    else:
        sys.exit('FAIL - hello sends the shown frame: no snapshot')
PY

# Send stale addressed traffic through the existing viewer and helper, then
# wait for the helper's acknowledgement file rather than sleeping blindly.
# Observe actual LINE replies: a grant could otherwise be issued and then
# revoked by a tick before a test polling the grant variable noticed it.
h '(progn (setq test-line-replies nil) (advice-add (quote process-send-string) :before (lambda (proc text) (when (and (eq proc tt-mirror--phoneclient-control) (string-prefix-p "LINEDONE " text)) (push (split-string text) test-line-replies)))))' >/dev/null
ack() {
  local number
  number=$(v 'tt-mirror--sent')
  check "$1" h "(>= (or (gethash tt-mirror--keyboard-owner (tt-mirror--read-phoneclient-acks)) 0) $number)"
}
v '(tt-mirror--send-selection-now test-a-other)' >/dev/null
ack 'helper completes the stale selection'
check 'a retained window ID cannot select hidden A' h '(eq test-aw (frame-selected-window test-launch))'
v '(tt-mirror--send-line-now "OP" (list :grant test-grant :point 3 :op (quote ((op . "insert") (id "phone" 4) (after "host" 2) (text . "X") (attrs (author . "phone"))))))' >/dev/null
ack 'helper completes the stale line operation'
check 'stale line operation leaves A input unchanged' h \
  '(and (equal (nth 3 (car test-line-replies)) "REFUSED") (equal (with-current-buffer "tt-frame-A" (buffer-string)) "prompt> abc"))'
check 'viewer sees the A grant was revoked' v '(eq (plist-get (plist-get tt-mirror-last-snapshot :line-grant-ended) :reason) (quote context-lost))'
v '(tt-mirror--send-line-now "BEGIN" test-begin)' >/dev/null
ack 'helper completes the stale begin'
check 'a hidden window cannot acquire a line grant' h \
  '(and (= 2 (length test-line-replies)) (equal (nth 3 (car test-line-replies)) "REFUSED") (not tt-mirror--line-grant))'

"${M[@]}" send-keys -t desk C-x 5 2
check 'a new desk frame still gets the default menu line' h \
  '(and (eq (frame-terminal (selected-frame)) test-desk-tty) (not (eq (selected-frame) test-desk)) (= 2 (length (frames-on-display-list test-desk-tty))) (= 1 (frame-parameter (selected-frame) (quote menu-bar-lines))))'
h '(progn (setq test-desk-sibling (selected-frame) test-desk-size (cons (frame-width) (frame-height))) (set-window-buffer (frame-selected-window test-desk-sibling) (get-buffer "tt-preview")) (defun voxterm--target-window () (frame-selected-window test-desk-sibling)) (provide (quote voxterm)))' >/dev/null
check 'owned top is independent of selected desk frame' h '(eq test-B (tt-mirror--shown-frame))'
h '(with-current-buffer "tt-frame-B" (insert "B-updated-with-desk-focus"))' >/dev/null
check 'desk focus leaves B on the viewer' v \
  '(and (equal test-bid (plist-get tt-mirror-last-snapshot :frame-id)) (string-match-p "B-updated-with-desk-focus" (prin1-to-string tt-mirror-last-snapshot)) t)'
check 'Voxterm advice uses the shown same-buffer B window' h '(eq test-bw2 (voxterm--target-window))'
v '(tt-mirror--send-selection-now test-b-other)' >/dev/null
ack 'helper completes selection on shown B'
check 'selecting a projected B window does not take desk focus' h '(and (eq test-bw2 (frame-selected-window test-B)) (eq (selected-frame) test-desk-sibling))'

# Let the command-triggered publication prove routing from a non-launch
# frame without periodic polling to hide a wrong command-origin guard.
h '(cancel-timer tt-mirror--timer)' >/dev/null
send '?z'
check 'a command on B publishes without the periodic timer' v \
  '(and (equal test-bid (plist-get tt-mirror-last-snapshot :frame-id)) (equal "z" (car (plist-get (cadr (plist-get tt-mirror-last-snapshot :windows)) :rows))))'
h '(setq tt-mirror--timer (run-at-time 0 tt-mirror-interval (function tt-mirror--tick)))' >/dev/null

send '24 ?5 ?o'
check 'C-x 5 o publishes A again' v '(and (string-match-p "tt-frame-A" (prin1-to-string tt-mirror-last-snapshot)) t)'
check 'live A frame, window and buffer IDs survive A to B to A' v \
  '(and (equal test-aid (plist-get tt-mirror-last-snapshot :frame-id)) (equal (mapcar (lambda (w) (list (plist-get w :id) (plist-get w :buffer-id))) (plist-get test-A :windows)) (mapcar (lambda (w) (list (plist-get w :id) (plist-get w :buffer-id))) (plist-get tt-mirror-last-snapshot :windows))))'
send '3 ?n'
check 'select-frame-by-name publishes B' v '(equal test-bid (plist-get tt-mirror-last-snapshot :frame-id))'
send '24 ?5 ?0'
check 'deleting the displayed non-launch frame publishes A' v '(equal test-aid (plist-get tt-mirror-last-snapshot :frame-id))'
check 'deleted B identities are pruned' h '(and (not (frame-live-p test-B)) (not (assq test-B tt-mirror--frame-ids)) (not (assq test-bw2 tt-mirror--window-ids)))'

send '24 ?5 ?2'
check 'third frame C is published' v '(not (member (plist-get tt-mirror-last-snapshot :frame-id) (list test-aid test-bid)))'
h '(setq test-sibling (tty-top-frame test-owned-tty))' >/dev/null
v '(setq test-cid (plist-get tt-mirror-last-snapshot :frame-id))' >/dev/null
send '24 ?5 ?o'
check 'phone returns to launch frame for deletion' v '(equal test-aid (plist-get tt-mirror-last-snapshot :frame-id))'
send '24 ?5 ?0'
check 'deleting the launch frame keeps its sibling, helper and same viewer' h \
  '(and (not (frame-live-p test-launch)) (eq test-sibling (tt-mirror--owned-top-frame)) (not tt-mirror--frame) (eq test-owned-helper tt-mirror--phoneclient) (process-live-p test-owned-helper) (memq test-owned-viewer tt-mirror--clients) (process-live-p test-owned-viewer) t)'
check 'deleting the launch frame publishes C on the same connection' v \
  '(and (eq test-connection tt-mirror--connection) (equal test-cid (plist-get tt-mirror-last-snapshot :frame-id)))'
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
check 'viewer detaches on last-frame deletion' v '(and (not (process-live-p tt-mirror--connection)) (not tt-mirror--want))'

# Explicit stop and direct serve don't depend on a second tty startup on the
# daemon whose last owned frame was just deleted.
h '(kill-emacs)' >/dev/null 2>&1 || kill_if_owned "$host_pid" "$H"
timeout 4 "${M[@]}" kill-server >/dev/null 2>&1 || true
H=$ROOT/h2 host_pid=
start_host
start_owned
"${M[@]}" send-keys -t desk C-x 5 2
check 'desk still has a sibling for the explicit-stop and direct-serve checks' h \
  '(and (eq (frame-terminal (selected-frame)) test-desk-tty) (not (eq (selected-frame) test-desk)) (= 2 (length (frames-on-display-list test-desk-tty))))'
h '(setq test-desk-sibling (selected-frame))' >/dev/null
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
