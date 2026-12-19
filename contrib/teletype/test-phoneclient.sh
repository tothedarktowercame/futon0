#!/usr/bin/env bash
# Raw authenticated-input tests for phoneclient.  Private daemon and high port;
# never uses the deployed 7097 service.
set -u
HERE=$(cd "$(dirname "$0")" && pwd)
CACHE=$(mktemp -d /tmp/tt-phoneclient-cache.XXXXXX)
export TT_MIRROR_CACHE_DIRECTORY=$CACHE
H=ttpc-host-$$; H_PID=; fail=0
PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1]); s.close()')
INPUT="$CACHE/$PORT.input.sock"
ACKS="$CACHE/$PORT.acks"
check() {
  if [ "$2" = "$3" ]; then echo "ok   $1"; else
    echo "FAIL $1"; echo "     want: $2"; echo "     got:  $3"; fail=1
  fi
}
wait_frame() {
  for _ in $(seq 1 100); do
    [ "$(emacsclient -s "$1" -e '(frame-live-p tt-mirror--frame)' 2>/dev/null)" = t ] && return 0
    sleep 0.1
  done
  return 1
}
cleanup() {
  if [ -n "$H" ] && ! timeout 3 emacsclient -s "$H" -e '(kill-emacs)' >/dev/null 2>&1; then
    [ -z "$H_PID" ] || kill -KILL "$H_PID" >/dev/null 2>&1
  fi
  rmdir "$CACHE" >/dev/null 2>&1 || true
}
trap cleanup EXIT

emacs -Q --daemon="$H" -l "$HERE/tt-mirror.el" --eval '(setq tt-mirror-hello-timeout 0.5)' >/dev/null 2>&1
H_PID=$(emacsclient -s "$H" -e '(emacs-pid)' | tr -dc '0-9')
emacsclient -s "$H" -e "(tt-mirror-host-start $PORT 80 24)" >/dev/null
wait_frame "$H" || true
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer "*scratch*") (erase-buffer))' >/dev/null
TOKEN=$(emacsclient -s "$H" -e 'tt-mirror--token' | tr -d '"')
ID=11111111111111111111111111111111

IDLE_INPUT=$(python3 - "$INPUT" <<'PY'
import socket, sys, time
s=socket.socket(socket.AF_UNIX); s.settimeout(2); s.connect(sys.argv[1])
time.sleep(.8)
try: print("closed" if s.recv(1) == b"" else "open")
except (BrokenPipeError, ConnectionResetError): print("closed")
except socket.timeout: print("open")
s.close()
PY
)
check "an idle input connection times out" 'closed' "$IDLE_INPUT"
check "control protocol has no dormant KEY verb" 'absent' \
  "$(python3 - "$HERE/phoneclient" <<'PY'
import pathlib, sys
text = pathlib.Path(sys.argv[1]).read_text()
needle = ('state["kind"] == "control" and len(parts) == 2\n'
          '                                  and parts[0] == b"KEY"')
print("present" if needle in text else "absent")
PY
)"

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
  "$(emacsclient -s "$H" -e '(list (with-current-buffer "*scratch*" (buffer-substring-no-properties (point-min) (point-max))) (frame-width tt-mirror--frame) (frame-height tt-mirror--frame) (file-modes tt-mirror--phoneclient-input-socket))')"

# A reconnecting terminal deliberately reuses its logical client id and key
# number until the corresponding host ack reaches it.  Replaying an item that
# phoneclient has already written must not type it twice; the next number must
# still be accepted on the new connection.
REPLAY_ID=99999999999999999999999999999999
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (with-current-buffer "*scratch*" (erase-buffer)))' >/dev/null
python3 - "$INPUT" "$TOKEN" "$REPLAY_ID" <<'PY'
import socket, sys, time
path, token, cid = sys.argv[1:]
s=socket.socket(socket.AF_UNIX); s.connect(path)
s.sendall(f"HELLO {token} {cid}\nKEY 1 78\n".encode()); time.sleep(.3); s.close()
time.sleep(.2)
s=socket.socket(socket.AF_UNIX); s.connect(path)
s.sendall(f"HELLO {token} {cid}\nKEY 1 78\nKEY 2 79\n".encode())
time.sleep(.3); s.close()
PY
sleep 0.4
check "replayed acknowledged input is exact-once across reconnect" '("xy" 2)' \
  "$(emacsclient -s "$H" -e '(list (with-current-buffer "*scratch*" (buffer-substring-no-properties (point-min) (point-max))) (with-temp-buffer (insert-file-contents tt-mirror--phoneclient-acks-file) (if (re-search-forward "99999999999999999999999999999999 \\([0-9]+\\)" nil t) (string-to-number (match-string 1)) 0)))')"

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (with-current-buffer "*scratch*" (erase-buffer) (insert "abc")))' >/dev/null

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
python3 - "$INPUT" "$TOKEN" <<'PY'
import socket, sys, time
s=socket.socket(socket.AF_UNIX); s.connect(sys.argv[1])
s.sendall(f"HELLO {sys.argv[2]} {'6'*32}\nKEY 1 07\n".encode())
time.sleep(.1); s.close()
PY
check "bad input connections close without inserting text" '(7 "abc")' \
  "($BAD_RESULT $(emacsclient -s "$H" -e '(with-current-buffer "*scratch*" (buffer-substring-no-properties (point-min) (point-max)))'))"

# Enter an infinite loop from the mirror tty, then send C-g through the same
# authenticated helper input connection.  Lisp filters cannot participate.
python3 - "$INPUT" "$TOKEN" <<'PY' &
import socket, sys, time
s=socket.socket(socket.AF_UNIX); s.connect(sys.argv[1])
s.sendall(f"HELLO {sys.argv[2]} {'7'*32}\nKEY 1 1b3a287768696c652074290d\n".encode())
time.sleep(.8)
s.sendall(b"KEY 2 07\n"); time.sleep(.2); s.close()
PY
CG_PID=$!; sleep 0.4
if timeout 0.3 emacsclient -s "$H" -e '(emacs-pid)' >/dev/null 2>&1; then BUSY=no; else BUSY=yes; fi
wait "$CG_PID"; sleep 0.3
check "phone C-g interrupts a busy mirror command" '(yes alive)' \
  "($BUSY $(timeout 2 emacsclient -s "$H" -e '(emacs-pid)' >/dev/null 2>&1 && echo alive || echo dead))"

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
python3 - "$INPUT" "$TOKEN" <<'PY'
import socket, sys, time
s=socket.socket(socket.AF_UNIX); s.connect(sys.argv[1])
s.sendall(f"HELLO {sys.argv[2]} {'8'*32}\nKEY 1 72\n".encode())
time.sleep(.2); s.close()
PY
sleep 0.8
ACK_OTHER=$([ -f "$ACKS" ] && grep -q '^44444444444444444444444444444444 1$' "$ACKS" && echo acked || echo missing)
check "queue overflow drops only its input client" '(closed acked "qr" t)' \
  "($OVERFLOW $ACK_OTHER $(emacsclient -s "$H" -e '(with-current-buffer "*scratch*" (buffer-substring-no-properties (point-min) (point-max)))') $(emacsclient -s "$H" -e '(and (process-live-p tt-mirror--phoneclient-control) t)'))"

ACK_BEFORE="$(if [ -f "$ACKS" ]; then printf '%s %s' "$(stat -c '%a' "$ACKS")" "$(grep "$ID 1" "$ACKS" || true)"; else echo missing; fi)"
emacsclient -s "$H" -e '(tt-mirror-host-stop)' >/dev/null; sleep 0.3
check "acks are private and helper stop removes input state" '(600 11111111111111111111111111111111 1 gone gone)' \
  "($ACK_BEFORE $([ ! -e "$INPUT" ] && echo gone || echo present) $([ ! -e "$ACKS" ] && echo gone || echo present))"

# A crashed Emacs closes the helper's stdin pipe.  phoneclient must exit and
# remove every artifact without any Lisp cleanup running.
PPORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1]); s.close()')
emacsclient -s "$H" -e "(tt-mirror-host-start $PPORT 50 12)" >/dev/null
wait_frame "$H" || true
PHELPER=$(emacsclient -s "$H" -e '(process-id tt-mirror--phoneclient)' | tr -dc '0-9')
PCTL="$CACHE/$PPORT.ctl"; PINPUT="$CACHE/$PPORT.input.sock"
PACKS="$CACHE/$PPORT.acks"; PTOKEN="$CACHE/$PPORT.token"
kill -KILL "$H_PID"
for _ in $(seq 1 30); do kill -0 "$PHELPER" 2>/dev/null || break; sleep .1; done
check "host SIGKILL leaves no helper or private files" '(gone gone gone gone gone)' \
  "($(kill -0 "$PHELPER" 2>/dev/null && echo present || echo gone) $([ -e "$PCTL" ] && echo present || echo gone) $([ -e "$PINPUT" ] && echo present || echo gone) $([ -e "$PACKS" ] && echo present || echo gone) $([ -e "$PTOKEN" ] && echo present || echo gone))"
H=; H_PID=

[ "$fail" = 0 ] && echo "all passed" || echo "SOME FAILED"
exit "$fail"
