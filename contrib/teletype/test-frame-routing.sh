#!/usr/bin/env bash
# The mirror tty must receive phoneclient keys without stealing a real desk
# frame's selection.  Every scenario uses a private daemon and cache.
set -u
HERE=$(cd "$(dirname "$0")" && pwd)
ROOT=$(mktemp -d /tmp/tt-frame-routing.XXXXXX)
H=; H_PID=; DESK=; fail=0

check() {
  if [ "$2" = "$3" ]; then echo "ok   $1"; else
    echo "FAIL $1"; echo "     want: $2"; echo "     got:  $3"; fail=1
  fi
}
free_port() {
  python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1]); s.close()'
}
stop_scenario() {
  if [ -n "$DESK" ]; then tmux kill-session -t "$DESK" >/dev/null 2>&1 || true; fi
  if [ -n "$H" ] && ! timeout 3 emacsclient -s "$H" -e '(kill-emacs)' >/dev/null 2>&1; then
    [ -z "$H_PID" ] || kill -KILL "$H_PID" >/dev/null 2>&1
  fi
  H=; H_PID=; DESK=
}
cleanup() {
  stop_scenario
  find "$ROOT" -type s -delete 2>/dev/null || true
  find "$ROOT" -type f -delete 2>/dev/null || true
  rmdir "$ROOT"/* "$ROOT" >/dev/null 2>&1 || true
}
trap cleanup EXIT

start_scenario() {
  local kind=$1 cache=$ROOT/$1 port
  mkdir "$cache"
  export TT_MIRROR_CACHE_DIRECTORY=$cache
  H=tt-frame-routing-$kind-$$
  port=$(free_port)
  emacs -Q --daemon="$H" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
  H_PID=$(emacsclient -s "$H" -e '(emacs-pid)' | tr -dc '0-9')
  emacsclient -s "$H" -e '(with-current-buffer "*scratch*" (erase-buffer))' >/dev/null
  if [ "$kind" = desk ]; then
    DESK=tt-frame-routing-desk-$$
    tmux new-session -d -s "$DESK" -x 70 -y 14 \
      "TERM=xterm-256color emacsclient -s $H -t"
    for _ in $(seq 1 50); do
      [ "$(emacsclient -s "$H" -e '(length (frame-list))' 2>/dev/null)" -ge 2 ] && break
      sleep 0.1
    done
    tmux send-keys -t "$DESK" C-g
    sleep 0.3
  fi
  emacsclient -s "$H" -e "(tt-mirror-host-start $port 80 24)" >/dev/null
  for _ in $(seq 1 100); do
    [ "$(emacsclient -s "$H" -e '(frame-live-p tt-mirror--frame)' 2>/dev/null)" = t ] && break
    sleep 0.1
  done
  emacsclient -s "$H" -e \
    '(progn (setq tt-frame-routing-desk-remained (and (not (eq (selected-frame) terminal-frame)) (not (eq (selected-frame) tt-mirror--frame)))) (with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "tt-frame-routing-target")) (erase-buffer)))' >/dev/null
  local token
  token=$(emacsclient -s "$H" -e 'tt-mirror--token' | tr -d '"')
  python3 - "$cache/$port.input.sock" "$token" <<'PY'
import socket, sys, time
s = socket.socket(socket.AF_UNIX); s.connect(sys.argv[1])
s.sendall(f"HELLO {sys.argv[2]} {'3'*32}\nKEY 1 78\n".encode("ascii"))
time.sleep(.4); s.close()
PY
  sleep 0.5
}

start_scenario bare
check "bare daemon routes phone keys to the mirror frame" '("x" "")' \
  "$(emacsclient -s "$H" -e '(list (with-current-buffer "tt-frame-routing-target" (buffer-substring-no-properties (point-min) (point-max))) (with-current-buffer "*scratch*" (buffer-substring-no-properties (point-min) (point-max))))')"
stop_scenario

start_scenario desk
check "desk remains selected while phone keys route to the mirror frame" '(t "x" "")' \
  "$(emacsclient -s "$H" -e '(list tt-frame-routing-desk-remained (with-current-buffer "tt-frame-routing-target" (buffer-substring-no-properties (point-min) (point-max))) (with-current-buffer "*scratch*" (buffer-substring-no-properties (point-min) (point-max))))')"

[ "$fail" = 0 ] && echo "all passed" || echo "SOME FAILED"
exit "$fail"
