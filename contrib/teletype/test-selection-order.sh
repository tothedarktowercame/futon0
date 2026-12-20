#!/usr/bin/env bash
# Ordered window selection and keys through a private phoneclient instance.
set -euo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
CACHE=$(mktemp -d /tmp/tt-selection-order.XXXXXX)
export TT_MIRROR_CACHE_DIRECTORY=$CACHE
H=tt-selection-order-$$; H_PID=
PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1]); s.close()')
cleanup() {
  if ! timeout 3 emacsclient -s "$H" -e '(kill-emacs)' >/dev/null 2>&1; then
    [ -z "$H_PID" ] || kill -KILL "$H_PID" >/dev/null 2>&1
  fi
  find "$CACHE" -mindepth 1 -delete 2>/dev/null || true
  rmdir "$CACHE" 2>/dev/null || true
}
trap cleanup EXIT

emacs -Q --daemon="$H" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
H_PID=$(emacsclient -s "$H" -e '(emacs-pid)' | tr -dc '0-9')
emacsclient -s "$H" -e "(tt-mirror-host-start $PORT 80 24)" >/dev/null
for _ in $(seq 1 100); do
  [[ $(emacsclient -s "$H" -e '(frame-live-p tt-mirror--frame)' 2>/dev/null) == t ]] && break
  sleep .1
done
emacsclient -s "$H" -e \
  '(progn (with-selected-frame tt-mirror--frame (delete-other-windows) (switch-to-buffer (get-buffer-create "A")) (erase-buffer) (set-window-buffer (split-window-below) (get-buffer-create "B")) (with-current-buffer "B" (erase-buffer))) (tt-mirror-snapshot tt-mirror--frame) (setq tt-selection-count 0) (advice-add (quote tt-mirror--select-projection-window) :before (lambda (&rest _) (cl-incf tt-selection-count))))' >/dev/null
TOKEN=$(emacsclient -s "$H" -e 'tt-mirror--token' | tr -d '"')
B_ID=$(emacsclient -s "$H" -e '(cdr (assq (get-buffer-window "B" tt-mirror--frame) tt-mirror--window-ids))' | tr -d '"')

RESULT=$(python3 - "$PORT" "$CACHE/$PORT.input.sock" "$TOKEN" "$H" "$B_ID" <<'PY'
import socket, subprocess, sys, time
port, path, token, server, window_id = int(sys.argv[1]), *sys.argv[2:]
owner = "2" * 32
viewer = "3" * 32

def snapshot(client):
    sock = socket.create_connection(("127.0.0.1", port))
    sock.sendall(f'(:hello "{token}" :client "{client}")\n'.encode())
    time.sleep(.4)
    return sock

def input_conn(client):
    sock = socket.socket(socket.AF_UNIX); sock.connect(path)
    sock.sendall(f"HELLO {token} {client}\n".encode())
    return sock

def state():
    form = '(list (with-current-buffer "A" (buffer-string)) (with-current-buffer "B" (buffer-string)) tt-selection-count (buffer-name (window-buffer (frame-selected-window tt-mirror--frame))))'
    return subprocess.check_output(["emacsclient", "-s", server, "-e", form], text=True).strip()

snap = snapshot(owner)
inp = input_conn(owner)
subprocess.run(["emacsclient", "-s", server, "-e",
                "(run-at-time 0.2 nil (lambda () (let ((end (+ (float-time) 1.0))) (while (< (float-time) end)))))"],
               stdout=subprocess.DEVNULL)
time.sleep(.4)
encoded = window_id.encode().hex()
inp.sendall(f"SELECT 1 {encoded}\nKEY 2 78\n".encode())
time.sleep(1.8)
busy = state()

inp.close(); time.sleep(.2)
inp = input_conn(owner)
inp.sendall(f"SELECT 1 {encoded}\nKEY 3 79\n".encode())
time.sleep(.7)
replay = state()

inp.sendall(b"SELECT 4 6d697373696e67\nKEY 5 7a\n")
time.sleep(.7)
missing = state()

view_snap = snapshot(viewer)
view = input_conn(viewer)
view.settimeout(1)
view.sendall(f"SELECT 1 {encoded}\n".encode()); time.sleep(.3)
try:
    viewer_closed = view.recv(1) == b""
except (BrokenPipeError, ConnectionResetError):
    viewer_closed = True
except socket.timeout:
    viewer_closed = False
print(busy)
print(replay)
print(missing)
print("viewer-closed" if viewer_closed else "viewer-open")
inp.close(); snap.close(); view.close(); view_snap.close()
PY
)

EXPECTED=$'("" "x" 1 "B")\n("" "xy" 1 "B")\n("" "xyz" 2 "B")\nviewer-closed'
if [[ $RESULT == "$EXPECTED" ]]; then
  echo "ok 1 - busy host applies ordered selection before the following key"
  echo "ok 2 - acknowledged selection replay is not applied twice"
  echo "ok 3 - vanished selection is a no-op and does not swallow the next key"
  echo "ok 4 - viewer selection is rejected by phoneclient owner enforcement"
  echo "1..4"
else
  echo "not ok - ordered selection result" >&2
  printf 'want:\n%s\ngot:\n%s\n' "$EXPECTED" "$RESULT" >&2
  emacsclient -s "$H" -e '(list :owner tt-mirror--keyboard-owner :phoneclient (and tt-mirror--phoneclient (process-status tt-mirror--phoneclient)) :control (and tt-mirror--phoneclient-control (process-status tt-mirror--phoneclient-control)) :messages (with-current-buffer "*Messages*" (buffer-substring-no-properties (max (point-min) (- (point-max) 500)) (point-max))))' >&2 || true
  [ ! -f "$CACHE/$PORT.acks" ] || cat "$CACHE/$PORT.acks" >&2
  exit 1
fi
