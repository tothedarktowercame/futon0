#!/usr/bin/env bash
# Raw authenticated-input tests for phoneclient.  Private daemon and high port;
# never uses the deployed 7097 service.
set -u
HERE=$(cd "$(dirname "$0")" && pwd)
H=ttpc-host-$$; H_PID=; fail=0
PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1]); s.close()')
INPUT="$HOME/.cache/tt-mirror/$PORT.input.sock"
ACKS="$HOME/.cache/tt-mirror/$PORT.acks"
check() {
  if [ "$2" = "$3" ]; then echo "ok   $1"; else
    echo "FAIL $1"; echo "     want: $2"; echo "     got:  $3"; fail=1
  fi
}
cleanup() {
  if ! timeout 3 emacsclient -s "$H" -e '(kill-emacs)' >/dev/null 2>&1; then
    [ -z "$H_PID" ] || kill -KILL "$H_PID" >/dev/null 2>&1
  fi
}
trap cleanup EXIT

emacs -Q --daemon="$H" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
H_PID=$(emacsclient -s "$H" -e '(emacs-pid)' | tr -dc '0-9')
emacsclient -s "$H" -e "(tt-mirror-host-start $PORT 80 24)" >/dev/null
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer "*scratch*") (erase-buffer))' >/dev/null
TOKEN=$(emacsclient -s "$H" -e 'tt-mirror--token' | tr -d '"')
ID=11111111111111111111111111111111

if [ -S "$INPUT" ]; then
  python3 - "$INPUT" "$TOKEN" "$ID" <<'PY'
import socket, sys, time
s = socket.socket(socket.AF_UNIX); s.connect(sys.argv[1])
s.sendall((f"HELLO {sys.argv[2]} {sys.argv[3]}\n"
           "KEY 1 616263\nSIZE 77 19\n").encode("ascii"))
time.sleep(.4); s.close()
PY
fi
sleep 0.6
check "authenticated raw keys and size reach the frame" '("abc" 77 19 384)' \
  "$(emacsclient -s "$H" -e '(list (with-current-buffer "*scratch*" (buffer-string)) (frame-width tt-mirror--frame) (frame-height tt-mirror--frame) (file-modes tt-mirror--phoneclient-input-socket))')"

# Every bad connection must close.  The repeated number follows a harmless
# C-x prefix, so neither its rejected printable byte nor the prefix inserts.
BAD_RESULT=missing
if [ -S "$INPUT" ]; then
  BAD_RESULT=$(python3 - "$INPUT" "$TOKEN" <<'PY'
import socket, sys, time
path, token = sys.argv[1:]
cid = "22222222222222222222222222222222"
cases = [
    b"KEY 1 7a\n",
    b"SIZE 80 20\n",
    f"HELLO {'0'*32} {cid}\nKEY 1 7a\n".encode(),
    b"garbage\n",
    f"HELLO {token} {cid}\nBOGUS\n".encode(),
    b"X" * 20000 + b"\n",
    f"HELLO {token} {cid}\nKEY 1 18\nKEY 1 7a\n".encode(),
]
closed = 0
for data in cases:
    s = socket.socket(socket.AF_UNIX); s.settimeout(1); s.connect(path)
    s.sendall(data); time.sleep(.15)
    try: closed += (s.recv(1) == b"")
    except (BrokenPipeError, ConnectionResetError): closed += 1
    except socket.timeout: pass
    s.close()
print(closed)
PY
  )
fi
sleep 0.5
emacsclient -s "$H" -e '(progn (select-frame tt-mirror--frame (quote norecord)) (process-send-string tt-mirror--phoneclient-control "KEY 07\n"))' >/dev/null
check "bad input connections close without inserting text" '(7 "abc")' \
  "($BAD_RESULT $(emacsclient -s "$H" -e '(with-current-buffer "*scratch*" (buffer-substring-no-properties (point-min) (point-max)))'))"

# Exercise bad authentication while redisplay continuously produces output.
M1_OUT=$(mktemp /tmp/tt-phoneclient-m1.XXXXXX)
(timeout 15 emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (dotimes (i 10000) (message "%05d %s" i (make-string 70 ?x)) (redisplay t)) t)' >"$M1_OUT" 2>/dev/null) & M1_PID=$!
sleep 0.1
if [ -S "$INPUT" ]; then
  python3 - "$INPUT" <<'PY'
import socket, sys
s=socket.socket(socket.AF_UNIX); s.connect(sys.argv[1]); s.sendall(b"NOPE\n"); s.close()
PY
fi
wait "$M1_PID"; M1_STATUS=$?
check "bad input cannot stall the pty drain" '(t 0 t alive)' \
  "($([ -S "$INPUT" ] && echo t || echo nil) $M1_STATUS $(tr -d '\n' <"$M1_OUT") $(timeout 3 emacsclient -s "$H" -e '(emacs-pid)' >/dev/null 2>&1 && echo alive || echo dead))"
unlink "$M1_OUT"

# Fill the helper queue while Emacs cannot read its tty.  The offender is
# dropped; after the busy loop, a fresh raw client and the Lisp control path
# must both still type.
OVERFLOW=missing
(emacsclient -s "$H" -e '(let ((end (+ (float-time) 3))) (while (< (float-time) end)))' >/dev/null) & BUSY_PID=$!
sleep 0.2
if [ -S "$INPUT" ]; then
  OVERFLOW=$(python3 - "$INPUT" "$TOKEN" <<'PY'
import socket, sys, time
s=socket.socket(socket.AF_UNIX); s.settimeout(2); s.connect(sys.argv[1])
s.sendall(f"HELLO {sys.argv[2]} {'3'*32}\n".encode())
line = ("KEY {} ".format(1) + ("61" * 4000) + "\n").encode()
closed = False
for n in range(1, 40):
    try: s.sendall(line.replace(b"KEY 1 ", f"KEY {n} ".encode(), 1))
    except (BrokenPipeError, ConnectionResetError): closed=True; break
time.sleep(.2)
try: closed = closed or s.recv(1) == b""
except (BrokenPipeError, ConnectionResetError): closed=True
except socket.timeout: pass
s.close()
# This second client queues while Emacs is still busy.  The offender's
# per-client quota leaves room for it in the bounded global queue.
other=socket.socket(socket.AF_UNIX); other.connect(sys.argv[1])
other.sendall(f"HELLO {sys.argv[2]} {'4'*32}\nKEY 1 71\n".encode())
time.sleep(.1); other.close()
print("closed" if closed else "open")
PY
  )
fi
wait "$BUSY_PID"
sleep 1
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (with-current-buffer "*scratch*" (erase-buffer)))' >/dev/null
if [ -S "$INPUT" ]; then
  python3 - "$INPUT" "$TOKEN" <<'PY'
import socket, sys, time
s=socket.socket(socket.AF_UNIX); s.connect(sys.argv[1])
s.sendall(f"HELLO {sys.argv[2]} {'5'*32}\nKEY 1 71\n".encode()); time.sleep(.2); s.close()
PY
fi
emacsclient -s "$H" -e '(progn (select-frame tt-mirror--frame (quote norecord)) (process-send-string tt-mirror--phoneclient-control "KEY 72\n"))' >/dev/null
sleep 0.8
ACK_OTHER=$([ -f "$ACKS" ] && grep -q '^44444444444444444444444444444444 1$' "$ACKS" && echo acked || echo missing)
check "queue overflow drops only its input client" '(closed acked "qr" t)' \
  "($OVERFLOW $ACK_OTHER $(emacsclient -s "$H" -e '(with-current-buffer "*scratch*" (buffer-substring-no-properties (point-min) (point-max)))') $(emacsclient -s "$H" -e '(and (process-live-p tt-mirror--phoneclient-control) t)'))"

ACK_BEFORE="$(if [ -f "$ACKS" ]; then printf '%s %s' "$(stat -c '%a' "$ACKS")" "$(grep "$ID 1" "$ACKS" || true)"; else echo missing; fi)"
emacsclient -s "$H" -e '(tt-mirror-host-stop)' >/dev/null; sleep 0.3
check "acks are private and helper stop removes input state" '(600 11111111111111111111111111111111 1 gone gone)' \
  "($ACK_BEFORE $([ ! -e "$INPUT" ] && echo gone || echo present) $([ ! -e "$ACKS" ] && echo gone || echo present))"

[ "$fail" = 0 ] && echo "all passed" || echo "SOME FAILED"
exit "$fail"
