#!/usr/bin/env bash
# Headless test for tt-mirror.el input relay.  A private host daemon makes its
# own frame on a pty it holds (`tt-mirror-host-start'); a private terminal
# daemon connects and types into it with `tt-mirror-send-event'.  No tmux.
# Usage: contrib/teletype/test-relay.sh   (needs emacs; touches nothing else)
set -u
HERE=$(cd "$(dirname "$0")" && pwd)
H=ttr-host-$$ ; T=ttr-term-$$ ; PORT=$(( 20000 + $$ % 20000 ))
fail=0
check() {  # name expected actual
  if [ "$2" = "$3" ]; then echo "ok   $1"; else echo "FAIL $1"; echo "     want: $2"; echo "     got:  $3"; fail=1; fi
}
cleanup() {
  emacsclient -s "$H" -e '(kill-emacs)' >/dev/null 2>&1
  emacsclient -s "$T" -e '(kill-emacs)' >/dev/null 2>&1
}
trap cleanup EXIT
send() { emacsclient -s "$T" -e "(dolist (e (list $1)) (tt-mirror-send-event e))" >/dev/null; sleep "${2:-0.4}"; }
hostbuf() { emacsclient -s "$H" -e "(with-current-buffer \"$1\" (buffer-substring-no-properties (point-min) (point-max)))"; }
mirror() { emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (buffer-substring-no-properties (point-min) (point-max)))'; }

emacs -Q --daemon="$H" -l "$HERE/tt-mirror.el" \
  --eval '(global-set-key (kbd "H-a") (lambda () (interactive) (insert "[hyper]")))' \
  --eval '(global-set-key (kbd "s-a") (lambda () (interactive) (insert "[super]")))' \
  --eval '(global-set-key (kbd "C-<up>") (lambda () (interactive) (insert "[C-up]")))' >/dev/null 2>&1
emacsclient -s "$H" -e "(tt-mirror-host-start $PORT 70 14)" >/dev/null; sleep 0.5
emacs -Q --daemon="$T" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
emacsclient -s "$T" -e "(tt-mirror-connect \"localhost\" $PORT)" >/dev/null; sleep 0.8

send '?\C-x ?b ?n ?o ?t ?e ?s (quote return)' 0.6
send '?h ?e ?l ?l ?o ?\s ?w ?o ?r ?l ?d'
check "typing lands in the host buffer"      '"hello world"'          "$(hostbuf notes)"
check "and the mirror shows it"              'yes' "$(case "$(mirror)" in *'hello world'*) echo yes;; *) echo no;; esac)"

send '?\C-a ?\M-x' 0.6
check "M-x prompt appears in the mirror"     'yes' "$(case "$(mirror)" in *'M-x '*) echo yes;; *) echo no;; esac)"
send '?u ?p ?c' 0.6
check "cursor follows into the minibuffer"   '"M-x upc"' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (buffer-substring-no-properties (line-beginning-position) (point)))')"
send '?a ?s ?e ?- ?w ?o ?r ?d (quote return)' 0.6
check "M-x upcase-word runs on the host"     '"HELLO world"'          "$(hostbuf notes)"

send '(quote end) (aref (kbd "H-a") 0) (aref (kbd "s-a") 0) (quote C-up)'
check "Hyper, Super and C-<up> arrive"       '"HELLO world[hyper][super][C-up]"' "$(hostbuf notes)"

send '(quote left) (quote left) ?X ?é'
check "arrows, capitals and non-ASCII"       '"HELLO world[hyper][super][C-uXép]"' "$(hostbuf notes)"

send '?\C-x' 2; send '?\C-w' 0.6
check "C-x, 2 s pause, C-w: prefix waits"  'yes' "$(case "$(mirror)" in *'Write file'*) echo yes;; *) echo no;; esac)"
send '?\C-g' 0.4

emacsclient -s "$T" -e '(process-send-string tt-mirror--connection "(:size nil :cols 50 :lines 12)\n")' >/dev/null; sleep 0.8
check "terminal size resizes the host frame" '(50 . 12)' "$(emacsclient -s "$H" -e '(cons (frame-width tt-mirror--frame) (frame-height tt-mirror--frame))')"
check "mode lines fit the width"             't' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (point-min)) (let ((ok t)) (while (not (eobp)) (when (> (- (line-end-position) (point)) 50) (setq ok nil)) (forward-line 1)) ok)))')"
check "mirror is exactly that many lines"    '12' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (1+ (cl-count ?\n (buffer-string))))')"

# Long lines: the host wraps them; the mirror must show the same rows, keep
# its height, and put the cursor on the right row.
send '?\C-x ?b ?l ?o ?n ?g (quote return)' 0.5
emacsclient -s "$T" -e '(dolist (e (append (make-string 70 ?x) nil)) (tt-mirror-send-event e))' >/dev/null; sleep 0.8
check "a wrapped line ends in a backslash"   't' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (point-min)) (string-suffix-p "\\" (buffer-substring-no-properties (point) (line-end-position)))))')"
check "mirror still exactly 12 lines"        '12' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (1+ (cl-count ?\n (buffer-string))))')"
check "cursor on the second row, after the x" '2' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (line-number-at-pos))')"

# Side by side: C-x 3 puts two windows on the same lines, with a | divider
# where the host draws it; the cursor goes to the right-hand window's column.
send '?\C-x ?1 ?\C-x ?b ?l ?e ?f ?t (quote return) ?L ?L ?L' 0.4
send '?\C-x ?3 ?\C-x ?o ?\C-x ?b ?r ?i ?g ?h ?t (quote return) ?a ?\t ?b' 0.8
DIV=$(emacsclient -s "$H" -e '(window-body-width (car (window-list tt-mirror--frame (quote no-minibuf) (frame-first-window tt-mirror--frame))))')
RL=$(emacsclient -s "$H" -e '(nth 0 (window-edges (frame-selected-window tt-mirror--frame)))')
row1() { emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (point-min)) (buffer-substring-no-properties (point) (line-end-position))))'; }
check "both windows on one line"             'yes' "$(case "$(row1)" in *LLL*'|'*'a'*) echo yes;; *) echo no;; esac)"
check "divider at the host's column"         "$DIV" "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (point-min)) (search-forward "|") (1- (current-column))))')"
check "tab expanded to the next stop"        "$((RL + 8))" "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (point-min)) (search-forward "|a") (search-forward "b") (1- (current-column))))')"
check "cursor in the right window, after b"  "$((RL + 9))" "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (current-column))')"
emacsclient -s "$T" -e '(dolist (e (append (make-string 40 ?y) nil)) (tt-mirror-send-event e))' >/dev/null; sleep 0.8
check "narrow window: cut line ends in \$"   'yes' "$(case "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (point-min)) (buffer-substring-no-properties (point) (line-end-position))))')" in *'y$"') echo yes;; *) echo no;; esac)"
send '?\C-x ?1' 0.4

# Staying connected: a terminal started with `tt-mirror-start' (no tunnel)
# reconnects after the host drops it, and typing works again.
emacsclient -s "$T" -e "(progn (tt-mirror-quit) (setq tt-mirror-ssh-host nil) (tt-mirror-start $PORT))" >/dev/null; sleep 1
emacsclient -s "$H" -e '(dolist (c tt-mirror--clients) (delete-process c))' >/dev/null; sleep 3.5
check "reconnects after the host drops it"   '1' "$(emacsclient -s "$H" -e '(length (seq-filter (function process-live-p) tt-mirror--clients))')"
send '?\C-x ?b ?n ?o ?t ?e ?s (quote return) (quote end) ?!' 0.8
check "typing works after reconnecting"      'yes' "$(case "$(hostbuf notes)" in *'!"') echo yes;; *) echo no;; esac)"

# Starting the host from M-: in a terminal frame must not lock that terminal
# (with `emacsclient -t' it did: typing went nowhere until C-g).
L=ttr-lock-$$
emacs -Q --daemon="$L" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
tmux new-session -d -s "$L" -x 80 -y 20 "TERM=xterm-256color emacsclient -s $L -t"; sleep 1.5
tmux send-keys -t "$L" M-: ; sleep 0.3; tmux send-keys -t "$L" -l "(tt-mirror-host-start $((PORT + 1)))"; tmux send-keys -t "$L" Enter; sleep 1.5
tmux send-keys -t "$L" -l 'still typing'; sleep 1
check "host-start from M-: leaves the terminal usable" 'yes' "$(case "$(tmux capture-pane -p -t "$L")" in *'still typing'*) echo yes;; *) echo no;; esac)"
check "and the host frame is not selected"   'nil' "$(emacsclient -s "$L" -e '(eq (selected-frame) tt-mirror--frame)')"
emacsclient -s "$L" -e '(kill-emacs)' >/dev/null 2>&1; tmux kill-session -t "$L" 2>/dev/null

[ $fail = 0 ] && echo "all passed" || echo "SOME FAILED"
exit $fail
