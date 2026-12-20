#!/usr/bin/env bash
# Ordered Together line operations through a private phoneclient instance.
set -euo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
SOURCE=${TT_MIRROR_SOURCE:-$HERE}
CACHE=$(mktemp -d /tmp/tt-line-order.XXXXXX)
export TT_MIRROR_CACHE_DIRECTORY=$CACHE
H=tt-line-order-$$; H_PID=
PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1]); s.close()')
cleanup() {
  if ! timeout 3 emacsclient -s "$H" -e '(kill-emacs)' >/dev/null 2>&1; then
    [ -z "$H_PID" ] || kill -KILL "$H_PID" >/dev/null 2>&1
  fi
  find "$CACHE" -mindepth 1 -delete 2>/dev/null || true
  rmdir "$CACHE" 2>/dev/null || true
}
trap cleanup EXIT

emacs -Q --daemon="$H" -L /home/joe/code/futon4a/lisp \
  -l "$SOURCE/tt-mirror.el" >/dev/null 2>&1
H_PID=$(emacsclient -s "$H" -e '(emacs-pid)' | tr -dc '0-9')
emacsclient -s "$H" -e "(progn (setq tt-mirror-line-mode-enabled t) (tt-mirror-host-start $PORT 80 24))" >/dev/null
for _ in $(seq 1 100); do
  [[ $(emacsclient -s "$H" -e '(frame-live-p tt-mirror--frame)' 2>/dev/null) == t ]] && break
  sleep .1
done
emacsclient -s "$H" -e \
  '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "line")) (erase-buffer) (insert "prompt> abc") (setq-local agent-chat--input-start (copy-marker 9)) (goto-char (point-max)) (tt-mirror-snapshot tt-mirror--frame))' >/dev/null
TOKEN=$(emacsclient -s "$H" -e 'tt-mirror--token' | tr -d '"')
WINDOW=$(emacsclient -s "$H" -e '(cdr (assq (frame-selected-window tt-mirror--frame) tt-mirror--window-ids))' | tr -d '"')
REVISION=$(emacsclient -s "$H" -e '(plist-get (tt-mirror--window-input-region (frame-selected-window tt-mirror--frame)) :revision)' | tr -d '"')

RESULT=$(python3 - "$PORT" "$CACHE/$PORT.input.sock" "$TOKEN" "$H" "$WINDOW" "$REVISION" <<'PY'
import socket, subprocess, sys, time
port = int(sys.argv[1]); path, token, server, window, revision = sys.argv[2:]
owner = "4" * 32
viewer = "5" * 32

def snapshot(client):
    sock = socket.create_connection(("127.0.0.1", port))
    sock.sendall(f'(:hello "{token}" :client "{client}")\n'.encode())
    time.sleep(.4)
    return sock

def input_conn(client):
    sock = socket.socket(socket.AF_UNIX); sock.connect(path)
    sock.sendall(f"HELLO {token} {client}\n".encode())
    return sock

def evaluate(form):
    return subprocess.check_output(
        ["emacsclient", "-s", server, "-e", form], text=True).strip()

snap = snapshot(owner)
inp = input_conn(owner)
begin = f'(:window "{window}" :revision "{revision}")'.encode().hex()
inp.sendall(f"LINE 1 BEGIN {begin}\n".encode())
time.sleep(.4)
grant = evaluate('(plist-get tt-mirror--line-grant :id)').strip('"')
op = (f'(:grant "{grant}" :point 3 :op ((op . "insert") (id "phone" 4) '
      f'(after "host" 2) (text . "X") (attrs (author . "phone"))))')
inp.sendall(f"LINE 2 OP {op.encode().hex()}\nKEY 3 21\n".encode())
time.sleep(.8)
first = evaluate('(with-current-buffer "line" (buffer-string))')
ack = evaluate(f'(gethash "{owner}" (tt-mirror--read-phoneclient-acks))')

# All three items are acknowledged.  Replaying them on a new connection is
# an idempotent no-op; the fresh fourth key is the only additional edit.
inp.close(); inp = input_conn(owner)
inp.sendall((f"LINE 1 BEGIN {begin}\nLINE 2 OP {op.encode().hex()}\n"
             f"KEY 3 21\nKEY 4 3f\n").encode())
time.sleep(.7)
replay = evaluate('(with-current-buffer "line" (buffer-string))')

view_snap = snapshot(viewer)
view = input_conn(viewer); view.settimeout(1)
view.sendall(f"LINE 1 BEGIN {begin}\n".encode()); time.sleep(.3)
try:
    viewer_closed = view.recv(1) == b""
except (BrokenPipeError, ConnectionResetError):
    viewer_closed = True
except socket.timeout:
    viewer_closed = False
print(first)
print(ack)
print(replay)
print("viewer-closed" if viewer_closed else "viewer-open")
inp.close(); snap.close(); view.close(); view_snap.close()
PY
)

EXPECTED=$'"prompt> abX!c"\n3\n"prompt> abX!?c"\nviewer-closed'
if [[ $RESULT == "$EXPECTED" ]]; then
  echo "ok 1 - a numbered line operation is applied before the following key"
  echo "ok 2 - the line operation and following key are acknowledged"
  echo "ok 3 - acknowledged line operations replay exactly once"
  echo "ok 4 - a viewer cannot request a line grant"
  echo "1..4"
else
  echo "not ok - ordered line operation result" >&2
  printf 'want:\n%s\ngot:\n%s\n' "$EXPECTED" "$RESULT" >&2
  exit 1
fi
