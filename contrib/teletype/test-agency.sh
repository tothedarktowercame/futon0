#!/usr/bin/env bash
# Private end-to-end gate for the optional Agency tt-mirror transport.
set -euo pipefail

HERE=$(cd "$(dirname "$0")" && pwd)
FUTON3C_ROOT=${FUTON3C_ROOT:-$HOME/code/futon3c}
CACHE=$(mktemp -d /tmp/tt-mirror-agency.XXXXXX)
AGENCY_PORT=${TT_MIRROR_TEST_AGENCY_PORT:-$((40000 + $$ % 10000))}
MIRROR_PORT=${TT_MIRROR_TEST_MIRROR_PORT:-$((20000 + $$ % 10000))}
OFFSET=5000
HOST_SERVER=tt-agency-host-$$
TERM_SERVER=tt-agency-term-$$
PASS=0

cleanup() {
  emacsclient -s "$TERM_SERVER" -e '(kill-emacs)' >/dev/null 2>&1 || true
  emacsclient -s "$HOST_SERVER" -e '(kill-emacs)' >/dev/null 2>&1 || true
  if [[ -n ${AGENCY_PID:-} ]]; then
    kill "$AGENCY_PID" >/dev/null 2>&1 || true
    wait "$AGENCY_PID" >/dev/null 2>&1 || true
  fi
  find "$CACHE" -mindepth 1 -maxdepth 1 -delete 2>/dev/null || true
  rmdir "$CACHE" 2>/dev/null || true
}
trap cleanup EXIT

check() {
  local description=$1 expression=$2 server=${3:-$TERM_SERVER}
  if [[ $(emacsclient -s "$server" -e "$expression" 2>/dev/null) == t ]]; then
    PASS=$((PASS + 1))
    echo "ok $PASS - $description"
  else
    echo "not ok - $description" >&2
    cat "$CACHE/agency.log" "$CACHE/host.log" "$CACHE/terminal.log" >&2 || true
    emacsclient -s "$server" -e '(with-current-buffer "*Messages*" (buffer-string))' >&2 || true
    emacsclient -s "$TERM_SERVER" -e '(and (get-buffer "*tt-tunnel*") (with-current-buffer "*tt-tunnel*" (buffer-string)))' >&2 || true
    emacsclient -s "$TERM_SERVER" -e '(let ((p (get-process "tt-tunnel"))) (list p (and p (process-status p)) (and p (process-get p (quote tt-mirror-ready))) tt-mirror--connection tt-mirror--retry-timer))' >&2 || true
    emacsclient -s "$TERM_SERVER" -e '(list :connected tt-mirror--connected :seq tt-mirror--last-snapshot-seq :snapshot tt-mirror-last-snapshot :queued tt-mirror--queued-events)' >&2 || true
    exit 1
  fi
}

cd "$FUTON3C_ROOT"
clojure -Sdeps '{:paths ["src" "dev" "resources"]}' -M -e \
  "(require '[futon3c.transport.ws :as ws] '[org.httpkit.server :as hk])
   (let [{:keys [handler]} (ws/make-ws-handler {})
         stop (hk/run-server (fn [r] (if (= \"/agency/ws\" (:uri r))
                                      (handler r) {:status 404 :body \"no\"}))
                             {:ip \"127.0.0.1\" :port $AGENCY_PORT})]
     (println \"READY\") (flush) @(promise))" >"$CACHE/agency.log" 2>&1 &
AGENCY_PID=$!
for _ in $(seq 1 200); do
  grep -q READY "$CACHE/agency.log" 2>/dev/null && break
  sleep .1
done
grep -q READY "$CACHE/agency.log"

TT_MIRROR_CACHE_DIRECTORY="$CACHE" emacs -Q -L "$HERE" --daemon="$HOST_SERVER" \
  -l "$HERE/tt-mirror-host.el" >"$CACHE/host.log" 2>&1
emacsclient -s "$HOST_SERVER" -e \
  "(setq tt-mirror-cache-directory \"$CACHE/\"
         tt-mirror-agency-url \"ws://127.0.0.1:$AGENCY_PORT/agency/ws\")" >/dev/null
emacsclient -s "$HOST_SERVER" -e \
  "(tt-mirror-host-start $MIRROR_PORT 70 14)" >/dev/null

TT_MIRROR_CACHE_DIRECTORY="$CACHE" emacs -Q -L "$HERE" --daemon="$TERM_SERVER" \
  -l "$HERE/tt-mirror-terminal.el" >"$CACHE/terminal.log" 2>&1
emacsclient -s "$TERM_SERVER" -e \
  "(setq tt-mirror-cache-directory \"$CACHE/\"
         tt-mirror-agency-url \"ws://127.0.0.1:$AGENCY_PORT/agency/ws\"
         tt-mirror-agency-local-port-offset $OFFSET
         tt-mirror-ssh-host nil)" >/dev/null
emacsclient -s "$TERM_SERVER" -e "(tt-mirror-start $MIRROR_PORT)" >/dev/null
for _ in $(seq 1 200); do
  [[ $(emacsclient -s "$TERM_SERVER" -e 'tt-mirror--connected' 2>/dev/null) == t ]] && break
  sleep .1
done

check "Agency terminal receives a snapshot" 'tt-mirror--connected'
check "both terminal channels are live" \
  '(and (process-live-p tt-mirror--connection)
        (process-live-p tt-mirror--input-connection) t)'
check "host bridge owns an authenticated snapshot client" \
  '(and (process-live-p tt-mirror--agency-bridge)
        (= 1 (length tt-mirror--clients))
        (process-get (car tt-mirror--clients) (quote tt-mirror-authenticated)))' "$HOST_SERVER"

emacsclient -s "$HOST_SERVER" -e '(with-current-buffer "*scratch*" (erase-buffer))' >/dev/null
emacsclient -s "$TERM_SERVER" -e '(tt-mirror-send-event ?q)' >/dev/null
for _ in $(seq 1 50); do
  [[ $(emacsclient -s "$HOST_SERVER" -e '(with-current-buffer "*scratch*" (buffer-string))' 2>/dev/null) == '"q"' ]] && break
  sleep .1
done
check "Agency input reaches phoneclient and the mirror frame" \
  '(equal (with-current-buffer "*scratch*" (buffer-string)) "q")' "$HOST_SERVER"

# Android may suspend the terminal Emacs beyond the host's client timeout.
# On resume it must observe the dead stream before accepting another key,
# then reconnect and apply that queued key only after a fresh snapshot.
TERM_PID=$(emacsclient -s "$TERM_SERVER" -e '(emacs-pid)' | tr -dc '0-9')
kill -STOP "$TERM_PID"
sleep 6
emacsclient -s "$HOST_SERVER" -e \
  '(with-current-buffer "*scratch*" (erase-buffer) (insert "during-pause"))' >/dev/null
sleep 2
kill -CONT "$TERM_PID"
for _ in $(seq 1 30); do
  [[ $(emacsclient -s "$TERM_SERVER" -e '(not tt-mirror--connected)' 2>/dev/null) == t ]] && break
  sleep .1
done
check "resumed terminal notices the dropped host stream" \
  '(not tt-mirror--connected)'

emacsclient -s "$TERM_SERVER" -e '(tt-mirror-send-event ?z)' >/dev/null
sleep .3
check "a key during reconnect is not sent against the stale picture" \
  '(equal (with-current-buffer "*scratch*" (buffer-string)) "during-pause")' \
  "$HOST_SERVER"

for _ in $(seq 1 120); do
  if [[ $(emacsclient -s "$TERM_SERVER" -e \
    '(and tt-mirror--connected tt-mirror--last-snapshot-seq (string-match-p "during-pause" (prin1-to-string tt-mirror-last-snapshot)) t)' \
    2>/dev/null) == t ]]; then break; fi
  sleep .1
done
check "terminal reconnects to a fresh snapshot after the pause" \
  '(and tt-mirror--connected tt-mirror--last-snapshot-seq
        (string-match-p "during-pause" (prin1-to-string tt-mirror-last-snapshot)) t)'
check "host bridge owns one fresh client after reconnect" \
  '(= 1 (length tt-mirror--clients))' "$HOST_SERVER"
for _ in $(seq 1 50); do
  [[ $(emacsclient -s "$HOST_SERVER" -e \
    '(equal (with-current-buffer "*scratch*" (buffer-string)) "during-pausez")' \
    2>/dev/null) == t ]] && break
  sleep .1
done
check "the reconnect-queued key is delivered after the fresh snapshot" \
  '(equal (with-current-buffer "*scratch*" (buffer-string)) "during-pausez")' \
  "$HOST_SERVER"

emacsclient -s "$TERM_SERVER" -e '(tt-mirror-quit)' >/dev/null
emacsclient -s "$HOST_SERVER" -e '(tt-mirror-host-stop)' >/dev/null
check "terminal bridge is removed on quit" '(not (get-process "tt-tunnel"))'
check "host bridge is removed on stop" '(null tt-mirror--agency-bridge)' "$HOST_SERVER"
echo "1..$PASS"
