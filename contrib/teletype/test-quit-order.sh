#!/usr/bin/env bash
# C-g and following numbered keys through one private phoneclient instance.
set -euo pipefail
HERE=$(cd "$(dirname "$0")" && pwd)
CACHE=$(mktemp -d /tmp/tt-quit-order.XXXXXX)
export TT_MIRROR_CACHE_DIRECTORY=$CACHE
H=tt-quit-order-$$; H_PID=
PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1]); s.close()')
cleanup() {
  if [[ -n $H_PID ]]; then kill -CONT "$H_PID" >/dev/null 2>&1 || true; fi
  if ! timeout 3 emacsclient -s "$H" -e '(kill-emacs)' >/dev/null 2>&1; then
    [[ -z $H_PID ]] || kill -KILL "$H_PID" >/dev/null 2>&1 || true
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
TOKEN=$(emacsclient -s "$H" -e 'tt-mirror--token' | tr -d '"')

python3 - "$PORT" "$CACHE/$PORT.input.sock" "$CACHE/$PORT.acks" "$TOKEN" "$H" "$H_PID" <<'PY'
import os, signal, socket, subprocess, sys, threading, time
port, path, ack_path, token, server, host_pid = int(sys.argv[1]), *sys.argv[2:]
host_pid = int(host_pid)
client = "7" * 32

snap = socket.create_connection(("127.0.0.1", port))
snap.sendall(f'(:hello "{token}" :client "{client}")\n'.encode())
def drain_snapshots():
    while snap.recv(65536):
        pass
threading.Thread(target=drain_snapshots, daemon=True).start()
time.sleep(.4)

def connect():
    sock = socket.socket(socket.AF_UNIX)
    sock.connect(path)
    sock.sendall(f"HELLO {token} {client}\n".encode())
    return sock

def eval_el(form):
    value = subprocess.check_output(
        ["emacsclient", "-s", server, "-e", form], text=True).strip()
    # server.el evaluates under `with-local-quit' and is still unwinding when
    # emacsclient has its answer; a C-g sent at once would be caught there and
    # lost, as it is on any tty Emacs.  Let the evaluation finish.
    time.sleep(.03)
    return value

def wait_for(predicate, timeout=1.5):
    end = time.monotonic() + timeout
    while time.monotonic() < end:
        try:
            value = predicate()
        except subprocess.CalledProcessError:
            value = None
        if value:
            return value
        time.sleep(.01)
    return None

def mini():
    value = eval_el('(and (active-minibuffer-window) (with-current-buffer (window-buffer (minibuffer-window tt-mirror--frame)) (buffer-substring-no-properties (minibuffer-prompt-end) (point-max))))')
    return value[1:-1] if value.startswith('"') else None

def acked(number):
    try:
        return any(parts[0] == client and int(parts[1]) >= number
                   for parts in (line.split() for line in
                       open(ack_path, encoding="ascii").read().splitlines()))
    except FileNotFoundError:
        return False

sock = connect()
number = 0
passed = 0
for _ in range(40):
    lines = []
    for data in (b"\x18", b"\x07", b"\x1b\x78", b"abc"):
        number += 1
        lines.append(f"KEY {number} {data.hex()}\n")
    sock.sendall("".join(lines).encode())
    # Do not poll Emacs while the keys are in flight: an emacsclient
    # evaluation running when C-g arrives catches the quit, and the C-g is
    # then lost on any tty Emacs (measured without the mirror: 4 of 40).
    time.sleep(.15)
    if mini() == "abc":
        passed += 1
    number += 1
    sock.sendall(f"KEY {number} 07\n".encode())
    time.sleep(.15)
    if eval_el('(minibuffer-depth)') != "0":
        raise SystemExit("closing C-g did not leave the minibuffer")
    if not wait_for(lambda: acked(number)):
        raise SystemExit("closing C-g was not acknowledged")
print(f"batched={passed}/40")
# One residual case is known: Emacs has read the C-x but is not yet waiting
# for the next key when C-g arrives, so the quit runs ahead of the prefix.
# phoneclient narrows it (CG_SETTLE) but cannot see it; 398/400 on 2026-12-20.
if passed < 38:
    raise SystemExit(1)

# C-g must enter the pty immediately even though its barrier holds later input.
eval_el("(progn (setq tt-sleep-state 'idle) (global-set-key (kbd \"C-c s\") (lambda () (interactive) (setq tt-sleep-state 'sleeping) (unwind-protect (sleep-for 2) (setq tt-sleep-state 'done)))))")
number += 1
sock.sendall(f"KEY {number} 0373\n".encode())
if not wait_for(lambda: eval_el('tt-sleep-state') == "sleeping", timeout=1):
    raise SystemExit("sleep command did not start")
started = time.monotonic()
number += 1; quit_n = number
number += 1; mx_n = number
sock.sendall(f"KEY {quit_n} 07\nKEY {mx_n} 1b78\n".encode())
if not wait_for(lambda: acked(quit_n), timeout=.5):
    raise SystemExit("C-g did not interrupt sleep-for within .5 s")
if not wait_for(lambda: mini() == "", timeout=1.5):
    raise SystemExit("key behind busy-host C-g did not arrive")
print(f"interrupt_ms={int((time.monotonic() - started) * 1000)}")
number += 1
sock.sendall(f"KEY {number} 07\n".encode())
wait_for(lambda: eval_el('(minibuffer-depth)') == "0")

# An acknowledged quit replay is ignored, while the following new item runs.
number += 1; replay_n = number
sock.sendall(f"KEY {replay_n} 07\n".encode())
if not wait_for(lambda: acked(replay_n), timeout=1):
    raise SystemExit("C-g was not acknowledged")
sock.close(); sock = connect()
sock.sendall(f"KEY {replay_n} 07\nKEY {replay_n + 1} 1b78\n".encode())
if not wait_for(lambda: mini() == ""):
    raise SystemExit("acked C-g replay swallowed the following key")
print("replay=once")
number = replay_n + 1
number += 1
sock.sendall(f"KEY {number} 07\n".encode())
wait_for(lambda: eval_el('(minibuffer-depth)') == "0")

# Stop Emacs so it cannot send QUITDONE; phoneclient's barrier timeout must
# acknowledge and release the barrier without dropping the numbered item.
number += 1; timeout_n = number
os.kill(host_pid, signal.SIGSTOP)
sock.sendall(f"KEY {timeout_n} 07\n".encode())
if not wait_for(lambda: acked(timeout_n), timeout=2.8):
    os.kill(host_pid, signal.SIGCONT)
    raise SystemExit("C-g barrier timeout did not release")
os.kill(host_pid, signal.SIGCONT)
print("timeout=released")
sock.close(); snap.close()
PY

echo "ok 1 - 40 batched C-g sequences preserve the following M-x text"
echo "ok 2 - C-g interrupts busy Lisp before its barrier releases the next key"
echo "ok 3 - an acknowledged C-g replay is not applied twice"
echo "ok 4 - the bounded timeout releases and acknowledges the C-g item"
echo "1..4"
