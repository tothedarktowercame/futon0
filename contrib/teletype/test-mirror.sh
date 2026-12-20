#!/usr/bin/env bash
# Headless test for tt-mirror.el.  A private host daemon owns a tty frame on a
# tmux pseudo-terminal (the "frame with the state"); a second private daemon is
# the terminal and mirrors it over TCP.  Keys go into the host frame through
# tmux, which stands in for the input relay that does not exist yet.
# Usage: contrib/teletype/test-mirror.sh   (needs emacs and tmux; touches nothing else)
set -u
HERE=$(cd "$(dirname "$0")" && pwd)
CACHE=$(mktemp -d /tmp/tt-mirror-cache.XXXXXX)
export TT_MIRROR_CACHE_DIRECTORY=$CACHE
H=ttm-host-$$ ; T=ttm-term-$$ ; PORT=$(( 20000 + $$ % 20000 ))
fail=0
check() {  # name expected-substring actual
  case "$3" in *"$2"*) echo "ok   $1";; *) echo "FAIL $1"; echo "     want (substring): $2"; echo "     got: $3"; fail=1;; esac
}
cleanup() {
  emacsclient -s "$H" -e '(kill-emacs)' >/dev/null 2>&1
  emacsclient -s "$T" -e '(kill-emacs)' >/dev/null 2>&1
  tmux kill-session -t "$H" 2>/dev/null
  rmdir "$CACHE" >/dev/null 2>&1 || true
}
trap cleanup EXIT
mirror() { emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (buffer-substring-no-properties (point-min) (point-max)))'; }
K="tmux send-keys -t $H"

emacs -Q --daemon="$H" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
tmux new-session -d -s "$H" -x 70 -y 14 "TERM=xterm-256color emacsclient -s $H -t"; sleep 1.5
$K C-x b n o t e s Enter; sleep 0.5
emacsclient -s "$H" -e "(tt-mirror-serve (car (filtered-frame-list (lambda (f) (and (eq (framep f) t) (not (eq f terminal-frame)))))) $PORT)" >/dev/null

emacs -Q --daemon="$T" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
# This suite types through tmux and exercises snapshots only; give the terminal
# a private sink standing in for D1d's required phoneclient input channel.
emacsclient -s "$T" -e "(progn (setq tt-mirror-input-open-function (lambda (_) (make-process :name \"ttm-input-sink\" :command '(\"cat\") :connection-type 'pipe :coding 'binary :noquery t))) (tt-mirror-connect \"localhost\" $PORT))" >/dev/null; sleep 0.8
check "initial picture arrives"          'notes'              "$(mirror)"

$K -l 'hello mirror'; sleep 0.6
check "typing on the host shows"         'hello mirror'       "$(mirror)"
check "cursor sits after the text" '"hello mirror"' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (buffer-substring-no-properties (point-min) (tt-mirror--cursor-pos)))' 2>&1 | head -1)"

$K Escape x; sleep 0.6
check "M-x prompt shows in the mirror"   'M-x'                "$(mirror | tail -c 40)"
$K C-g; sleep 0.4

$K C-x 2; sleep 0.6
check "split window: two mode lines" '2' \
  "$(emacsclient -s "$T" -e '(length (plist-get tt-mirror-last-snapshot :windows))')"

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (let ((buffer (get-buffer-create "scratch.el"))) (set-window-buffer (selected-window) buffer) (with-current-buffer buffer (erase-buffer) (emacs-lisp-mode) (insert "(defun foo () 1)") (font-lock-ensure))))' >/dev/null
sleep 0.8
check "faces travel (font-lock keyword)" 't' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (goto-char (point-min)) (search-forward "defun") (let ((face (get-text-property (match-beginning 0) (quote face)))) (and (listp face) (stringp (plist-get face :foreground)) t)))')"

N1=$(emacsclient -s "$T" -e '(plist-get tt-mirror-last-snapshot :seq)'); sleep 1
N2=$(emacsclient -s "$T" -e '(plist-get tt-mirror-last-snapshot :seq)')
check "idle host sends no snapshot"      "$N1"                "$N2"

[ $fail = 0 ] && echo "all passed" || echo "SOME FAILED"
exit $fail
