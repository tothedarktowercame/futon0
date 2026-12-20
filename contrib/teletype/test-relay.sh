#!/usr/bin/env bash
# Headless test for tt-mirror.el input relay.  A private host daemon makes its
# own frame on a pty it holds (`tt-mirror-host-start'); a private terminal
# daemon connects and types into it with `tt-mirror-send-event'.  One bounded
# routing check adds a private tmux desk tty to the host daemon.
# Usage: contrib/teletype/test-relay.sh   (needs emacs; touches nothing else)
set -u
HERE=${TT_MIRROR_TEST_HERE:-$(cd "$(dirname "$0")" && pwd)}
CACHE=$(mktemp -d /tmp/tt-relay-cache.XXXXXX)
export TT_MIRROR_CACHE_DIRECTORY=$CACHE
free_port() { python3 -c 'import socket
while True:
 s=socket.socket(); s.bind(("127.0.0.1", 0)); p=s.getsockname()[1]; s.close()
 if p <= 50000: print(p); break'; }
H=ttr-host-$$ ; T=ttr-term-$$ ; N=ttr-native-$$ ; PORT=$(free_port); SLOW_PID= ; K= ; U= ; R= ; M= ; Q= ; V= ; DESK=
fail=0
check() {  # name expected actual
  if [ "$2" = "$3" ]; then echo "ok   $1"; else echo "FAIL $1"; echo "     want: $2"; echo "     got:  $3"; fail=1; fi
}
wait_frame() { # daemon
  for _ in $(seq 1 100); do
    [ "$(emacsclient -s "$1" -e '(frame-live-p tt-mirror--frame)' 2>/dev/null)" = t ] && return 0
    sleep 0.1
  done
  return 1
}
cleanup() {
  [ -z "$SLOW_PID" ] || kill "$SLOW_PID" >/dev/null 2>&1
  emacsclient -s "$H" -e '(kill-emacs)' >/dev/null 2>&1
  emacsclient -s "$T" -e '(kill-emacs)' >/dev/null 2>&1
  emacsclient -s "$N" -e '(kill-emacs)' >/dev/null 2>&1
  [ -z "$K" ] || emacsclient -s "$K" -e '(kill-emacs)' >/dev/null 2>&1
  [ -z "$U" ] || emacsclient -s "$U" -e '(kill-emacs)' >/dev/null 2>&1
  [ -z "$R" ] || emacsclient -s "$R" -e '(kill-emacs)' >/dev/null 2>&1
  [ -z "$M" ] || emacsclient -s "$M" -e '(kill-emacs)' >/dev/null 2>&1
  [ -z "$Q" ] || emacsclient -s "$Q" -e '(kill-emacs)' >/dev/null 2>&1
  [ -z "$V" ] || emacsclient -s "$V" -e '(kill-emacs)' >/dev/null 2>&1
  [ -z "$DESK" ] || tmux kill-session -t "$DESK" 2>/dev/null
  rmdir "$CACHE" >/dev/null 2>&1 || true
}
trap cleanup EXIT
# Most relay checks use emacsclient host probes between phone commands.  Put
# the mirror frame back where those synthetic probes found it; the dedicated
# two-terminal routing checks below deliberately bypass this helper.
send() { emacsclient -s "$H" -e '(select-frame tt-mirror--frame)' >/dev/null; emacsclient -s "$T" -e "(dolist (e (list $1)) (tt-mirror-send-event e))" >/dev/null; sleep "${2:-0.4}"; }
hostbuf() { emacsclient -s "$H" -e "(with-current-buffer \"$1\" (buffer-substring-no-properties (point-min) (point-max)))"; }
mirror() { emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (buffer-substring-no-properties (point-min) (point-max)))'; }
mirrorline() { emacsclient -s "$T" -e "(with-current-buffer \"*tt-mirror*\" (save-excursion (goto-char (point-min)) (forward-line $(($1 - 1))) (buffer-substring-no-properties (line-beginning-position) (line-end-position))))"; }

emacs -Q --daemon="$H" -l "$HERE/tt-mirror.el" \
  --eval '(setq tt-mirror-hello-timeout 0.5)' \
  --eval '(global-set-key (kbd "H-a") (lambda () (interactive) (insert "[hyper]")))' \
  --eval '(global-set-key (kbd "s-a") (lambda () (interactive) (insert "[super]")))' \
  --eval '(global-set-key (kbd "C-<up>") (lambda () (interactive) (insert "[C-up]")))' >/dev/null 2>&1
emacsclient -s "$H" -e "(tt-mirror-host-start $PORT 70 14)" >/dev/null
wait_frame "$H" || true
emacsclient -s "$H" -e '(with-current-buffer "*scratch*" (erase-buffer))' >/dev/null

check "terminal-only package defines no host server entry points" '(t nil nil)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(prin1 (list (fboundp (quote tt-mirror-connect)) (fboundp (quote tt-mirror-host-start)) (featurep (quote tt-mirror-host))))' 2>/dev/null || echo missing)"
check "tt-mirror-start defaults to native frame projection" 't' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(prin1 tt-mirror-native-frame-enabled)' 2>/dev/null || echo missing)"
check "one switch retains the monolithic renderer rollback" '(native legacy)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(let ((tt-mirror--native-frame (selected-frame)) called) (cl-letf (((symbol-function (quote tt-mirror-native-apply-frame)) (lambda (_frame _snapshot) (setq called (quote native)))) ((symbol-function (quote tt-mirror-render)) (lambda (_snapshot) (setq called (quote legacy))))) (let ((tt-mirror-native-frame-enabled t)) (tt-mirror--render-snapshot nil) (let ((first called)) (setq called nil) (let ((tt-mirror-native-frame-enabled nil)) (tt-mirror--render-snapshot nil)) (prin1 (list first called))))))' 2>/dev/null || echo missing)"
check "host-only package defines no terminal connection entry points" '(t nil nil)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-host.el --eval '(prin1 (list (fboundp (quote tt-mirror-host-start)) (fboundp (quote tt-mirror-connect)) (featurep (quote tt-mirror-terminal))))' 2>/dev/null || echo missing)"
check "serving is owned by a reversible host minor mode" 't' "$(emacsclient -s "$H" -e 'tt-mirror-host-mode')"
check "snapshot identity is host-frame-window-buffer scoped" '(t t leaf t t)' \
  "$(emacsclient -s "$H" -e '(let* ((a (tt-mirror-snapshot tt-mirror--frame)) (window (car (plist-get a :windows))) (b (tt-mirror-snapshot tt-mirror--frame))) (list (stringp (plist-get a :host-id)) (stringp (plist-get a :frame-id)) (plist-get (plist-get a :tree) :type) (equal (plist-get a :frame-id) (plist-get b :frame-id)) (and (stringp (plist-get window :id)) (stringp (plist-get window :buffer-id))))))')"
check "split tree keeps two windows on one host buffer" '(horizontal 2 1 t)' \
  "$(emacsclient -s "$H" -e '(let* ((root (frame-root-window tt-mirror--frame)) (other (split-window root nil (quote right))) (snapshot (tt-mirror-snapshot tt-mirror--frame)) (tree (plist-get snapshot :tree)) (windows (plist-get snapshot :windows)) (ids (mapcar (lambda (w) (plist-get w :id)) windows)) (buffers (delete-dups (mapcar (lambda (w) (plist-get w :buffer-id)) windows)))) (delete-window other) (list (plist-get tree :axis) (length (plist-get tree :children)) (length buffers) (= (length ids) (length (delete-dups ids))))))')"
check "pure frame apply rejects partial state atomically" '(t t 1)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-model.el --eval '(let* ((s (list :host-id "h" :frame-id "f" :tree (list :type (quote leaf) :window-id "w") :windows (list (list :id "w" :buffer-id "b")) :selected-window-id "w")) (m (tt-mirror-model-apply-frame nil s)) (before (copy-tree m)) failed) (condition-case nil (tt-mirror-model-apply-frame m (plist-put (copy-tree s) :selected-window-id "missing")) (error (setq failed t))) (prin1 (list failed (equal m before) (length (plist-get (cdar (plist-get m :hosts)) :frames))))))' 2>/dev/null || echo missing)"
check "native frame uses real leaves and reversible projection buffers" '(2 t ("alpha" "beta") "w2" ("h" . "f") 1 "*scratch*")' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-native-frame.el --eval '(let* ((frame (selected-frame)) (snapshot (list :host-id "h" :frame-id "f" :selected-window-id "w2" :tree (list :type (quote split) :axis (quote horizontal) :edges (list 0 0 80 24) :children (list (list :type (quote leaf) :edges (list 0 0 40 24) :window-id "w1") (list :type (quote leaf) :edges (list 40 0 80 24) :window-id "w2"))) :windows (list (list :id "w1" :buffer-id "b" :rows (list "alpha") :mode-line-present nil) (list :id "w2" :buffer-id "b" :rows (list "beta") :mode-line-present nil)))) result) (tt-mirror-native-apply-frame frame snapshot) (let ((windows (window-list frame (quote no-minibuf)))) (setq result (list (length windows) (not (eq (window-buffer (nth 0 windows)) (window-buffer (nth 1 windows)))) (sort (mapcar (lambda (w) (with-current-buffer (window-buffer w) (buffer-string))) windows) (function string<)) (window-parameter (frame-selected-window frame) (quote tt-mirror-remote-window-id)) (frame-parameter frame (quote tt-mirror-projection-key))))) (tt-mirror-native-detach-frame frame) (prin1 (append result (list (length (window-list frame (quote no-minibuf))) (buffer-name (window-buffer (frame-selected-window frame)))))))' 2>/dev/null || echo missing)"

check "native frame rolls back a failed topology update exactly" '(error 2 ("alpha" "beta") "w2" ("h" . "f") 2)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-native-frame.el --eval '(let* ((frame (selected-frame)) (tree (list :type (quote split) :axis (quote horizontal) :edges (list 0 0 80 24) :children (list (list :type (quote leaf) :edges (list 0 0 40 24) :window-id "w1") (list :type (quote leaf) :edges (list 40 0 80 24) :window-id "w2")))) (base (list :host-id "h" :frame-id "f" :selected-window-id "w2" :tree tree :windows (list (list :id "w1" :buffer-id "b1" :rows (list "alpha") :mode-line-present nil) (list :id "w2" :buffer-id "b2" :rows (list "beta") :mode-line-present nil)))) (changed (copy-tree base)) (original (symbol-function (quote tt-mirror-native--draw-leaf))) outcome) (setf (plist-get (car (plist-get changed :windows)) :rows) (list "changed")) (tt-mirror-native-apply-frame frame base) (condition-case nil (cl-letf (((symbol-function (quote tt-mirror-native--draw-leaf)) (lambda (f w s n) (funcall original f w s n) (when (equal (plist-get n :window-id) "w2") (error "induced"))))) (tt-mirror-native-apply-frame frame changed)) (error (setq outcome (quote error)))) (prin1 (list outcome (length (window-list frame (quote no-minibuf))) (sort (mapcar (lambda (w) (with-current-buffer (window-buffer w) (buffer-string))) (window-list frame (quote no-minibuf))) (function string<)) (window-parameter (frame-selected-window frame) (quote tt-mirror-remote-window-id)) (frame-parameter frame (quote tt-mirror-projection-key)) (length (frame-parameter frame (quote tt-mirror-projection-leaves))))) (tt-mirror-native-detach-frame frame))' 2>/dev/null || echo missing)"

check "native minibuffer grows and shrinks without touching a leaf" '("alpha" "Prompt:|candidate" bold 2 "alpha" "message" 1 t)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-native-frame.el --eval '(let* ((frame (selected-frame)) (original-mini (window-buffer (minibuffer-window frame))) (prompt (concat "Prompt:\n" (propertize "candidate" (quote face) (quote bold)))) (snapshot (list :host-id "h" :frame-id "f" :selected-window-id "w" :tree (list :type (quote leaf) :edges (list 0 0 80 23) :window-id "w") :windows (list (list :id "w" :buffer-id "b" :rows (list "alpha") :mode-line-present nil)) :minibuffer-active t :minibuffer-selected t :minibuffer prompt :minibuffer-point (length prompt) :mini-rows 2)) first second) (tt-mirror-native-apply-frame frame snapshot) (setq first (list (with-current-buffer (window-buffer (frame-root-window frame)) (buffer-string)) (with-current-buffer (window-buffer (minibuffer-window frame)) (replace-regexp-in-string "\n" "|" (buffer-substring-no-properties (point-min) (point-max)))) (with-current-buffer (window-buffer (minibuffer-window frame)) (get-text-property 9 (quote face))) (window-total-height (minibuffer-window frame)))) (setq snapshot (plist-put snapshot :minibuffer-active nil) snapshot (plist-put snapshot :minibuffer-selected nil) snapshot (plist-put snapshot :echo "message") snapshot (plist-put snapshot :mini-rows 1)) (tt-mirror-native-apply-frame frame snapshot) (setq second (list (with-current-buffer (window-buffer (frame-root-window frame)) (buffer-string)) (with-current-buffer (window-buffer (minibuffer-window frame)) (buffer-string)) (window-total-height (minibuffer-window frame)))) (tt-mirror-native-detach-frame frame) (prin1 (append first second (list (eq (window-buffer (minibuffer-window frame)) original-mini)))))' 2>/dev/null || echo missing)"

check "native minibuffer caps unserialized completion rows" '1' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-native-frame.el --eval '(let* ((frame (selected-frame)) (snapshot (list :host-id "h" :frame-id "f" :selected-window-id "w" :tree (list :type (quote leaf) :edges (list 0 0 80 23) :window-id "w") :windows (list (list :id "w" :buffer-id "b" :rows (list "alpha") :mode-line-present nil)) :minibuffer-active t :minibuffer-selected t :minibuffer "1/88 Switch to buffer: " :minibuffer-point 23 :mini-rows 11))) (tt-mirror-native-apply-frame frame snapshot) (prin1 (window-total-height (minibuffer-window frame))) (tt-mirror-native-detach-frame frame))' 2>/dev/null || echo missing)"

check "native leaves keep ordinary commands remote behind an explicit local prefix" '(tt-mirror-type tt-mirror-native-local-frame other-frame)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(with-temp-buffer (tt-mirror-native-input-mode 1) (prin1 (list (key-binding (kbd "a")) (key-binding (kbd "C-c l f")) (key-binding (kbd "C-c l o")))))' 2>/dev/null || echo missing)"

check "native C-x commands are sent as complete remote prefix pairs" '(tt-mirror-native-type-sequence tt-mirror-native-type-sequence tt-mirror-native-type-sequence)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(with-temp-buffer (tt-mirror-native-input-mode 1) (prin1 (list (key-binding (kbd "C-x 1")) (key-binding (kbd "C-x b")) (key-binding (kbd "M-x")))))' 2>/dev/null || echo missing)"

check "native leaf selection is sent by stable remote window id" '"SELECT 1 7732"' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(let* ((frame (selected-frame)) (window (selected-window)) (tt-mirror--keyboard-role (quote keyboard)) (tt-mirror--connected t) (tt-mirror--input-connection (quote fake)) (tt-mirror--sent 0) (tt-mirror--inflight-items nil) (tt-mirror--requested-window-id nil) sent) (set-frame-parameter frame (quote tt-mirror-projection-key) (cons "h" "f")) (set-window-parameter window (quote tt-mirror-remote-window-id) "w2") (cl-letf (((symbol-function (quote process-live-p)) (lambda (_) t)) ((symbol-function (quote tt-mirror--send-input-line)) (lambda (text) (setq sent (string-trim-right text)) t))) (tt-mirror-native--ensure-remote-selection frame)) (prin1 sent))' 2>/dev/null || echo missing)"

check "native Android tap selects its projected leaf before routing" 't' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(let* ((first (selected-window)) (second (split-window-right)) (last-command-event (list (quote mouse-1) (list second 1 (cons 0 0) 0))) selected) (select-window first) (cl-letf (((symbol-function (quote tt-mirror-native--ensure-remote-selection)) (lambda (&optional _) (setq selected (selected-window)))) ((symbol-function (quote tt-mirror--mouse-event)) (lambda (_) nil))) (tt-mirror-type)) (prin1 (eq selected second)))' 2>/dev/null || echo missing)"

check "native Android tap sends its frame-relative cell" 't' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(let* ((second (split-window-right)) (edges (window-edges second)) (event (list (quote mouse-1) (list second 1 (cons 2 3) 0))) sent expected) (set-window-parameter second (quote tt-mirror-remote-window-id) (symbol-name (quote w2))) (setq expected (tt-mirror--mouse-sequence (+ (nth 0 edges) 2) (+ (nth 1 edges) 3) event)) (cl-letf (((symbol-function (quote tt-mirror--send-bytes-now)) (lambda (bytes) (setq sent bytes)))) (tt-mirror--mouse-event event)) (prin1 (equal sent expected)))' 2>/dev/null || echo missing)"

check "native draft survives topology and waits for exact acknowledgement" '("bc" "bc" 7 "bc" t "abc" nil)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(let* ((tt-mirror-native-drafts-enabled t) (frame (selected-frame)) (leaf (list :type (quote leaf) :edges (list 0 0 80 23) :window-id "w1")) (payload (list :id "w1" :buffer-id "b1" :rows (list "abc") :point-row 0 :point-col 3 :mode-line-present nil :input-region (list :kind (quote agent-chat) :text "abc" :point 3 :revision "r1"))) (snapshot (list :host-id "h" :frame-id "f" :selected-window-id "w1" :tree leaf :windows (list payload) :acked 0 :minibuffer "" :mini-rows 1)) key before after commit waiting retired) (clrhash tt-mirror-native--drafts) (tt-mirror-native-apply-frame frame snapshot) (with-current-buffer (window-buffer (frame-root-window frame)) (tt-mirror-native-draft-event ?X) (tt-mirror-native-draft-event ?\C-a) (tt-mirror-native-draft-event ?\C-d) (tt-mirror-native-draft-event ?\C-e) (tt-mirror-native-draft-event 127) (setq key tt-mirror-native--draft-key before (buffer-string))) (let* ((tree (list :type (quote split) :axis (quote horizontal) :edges (list 0 0 80 23) :children (list (list :type (quote leaf) :edges (list 0 0 40 23) :window-id "w1") (list :type (quote leaf) :edges (list 40 0 80 23) :window-id "w2")))) (p2 (list :id "w2" :buffer-id "b2" :rows (list "other") :point-row 0 :point-col 0 :mode-line-present nil))) (setq snapshot (plist-put snapshot :tree tree) snapshot (plist-put snapshot :windows (list payload p2))) (tt-mirror-native-apply-frame frame snapshot)) (with-current-buffer (cdr (assoc "w1" (frame-parameter frame (quote tt-mirror-projection-leaves)))) (setq after (buffer-string)) (cl-letf (((symbol-function (quote tt-mirror--submit-bytes)) (lambda (_bytes _key) 7))) (tt-mirror-native-draft-event (quote return)))) (setq commit (plist-get (gethash key tt-mirror-native--drafts) :commit-n)) (tt-mirror-native-apply-frame frame (plist-put (copy-tree snapshot) :acked 6)) (setq waiting (and (gethash key tt-mirror-native--drafts) (with-current-buffer (cdr (assoc "w1" (frame-parameter frame (quote tt-mirror-projection-leaves)))) (buffer-string)))) (tt-mirror-native-apply-frame frame (plist-put (copy-tree snapshot) :acked 7)) (setq retired (gethash key tt-mirror-native--drafts)) (prin1 (list before after commit waiting (null retired) (with-current-buffer (cdr (assoc "w1" (frame-parameter frame (quote tt-mirror-projection-leaves)))) (buffer-string)) retired)) (tt-mirror-native-detach-frame frame))' 2>/dev/null || echo missing)"

check "native draft revision and leaf removal become retained conflicts" '("input revision changed on Zone" "remote window was removed" t)' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(let* ((tt-mirror-native-drafts-enabled t) (frame (selected-frame)) (payload (list :id "w1" :buffer-id "b1" :rows (list "abc") :point-row 0 :point-col 3 :mode-line-present nil :input-region (list :kind (quote agent-chat) :text "abc" :point 3 :revision "r1"))) (snapshot (list :host-id "h" :frame-id "f" :selected-window-id "w1" :tree (list :type (quote leaf) :edges (list 0 0 80 23) :window-id "w1") :windows (list payload) :acked 0 :minibuffer "" :mini-rows 1)) key first second) (clrhash tt-mirror-native--drafts) (tt-mirror-native-apply-frame frame snapshot) (with-current-buffer (window-buffer (frame-root-window frame)) (tt-mirror-native-draft-event ?X) (setq key tt-mirror-native--draft-key)) (setf (plist-get (plist-get payload :input-region) :revision) "r2") (tt-mirror-native-drafts-reconcile snapshot) (setq first (plist-get (gethash key tt-mirror-native--drafts) :conflict)) (setq snapshot (plist-put snapshot :tree (list :type (quote leaf) :edges (list 0 0 80 23) :window-id "w2")) snapshot (plist-put snapshot :windows (list (list :id "w2" :buffer-id "b2" :rows (list "other") :mode-line-present nil))) snapshot (plist-put snapshot :selected-window-id "w2")) (tt-mirror-native-drafts-reconcile snapshot) (setq second (plist-get (gethash key tt-mirror-native--drafts) :conflict)) (prin1 (list first second (and (gethash key tt-mirror-native--drafts) t))) (tt-mirror-native-detach-frame frame))' 2>/dev/null || echo missing)"

check "native draft owns editing keys after host input region disappears" '("input region is no longer editable on Zone" t "abcX")' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(let* ((tt-mirror-native-drafts-enabled t) (frame (selected-frame)) (payload (list :id "w1" :buffer-id "b1" :rows (list "abc") :point-row 0 :point-col 3 :mode-line-present nil :input-region (list :kind (quote agent-chat) :text "abc" :point 3 :revision "r1"))) (snapshot (list :host-id "h" :frame-id "f" :selected-window-id "w1" :tree (list :type (quote leaf) :edges (list 0 0 80 23) :window-id "w1") :windows (list payload) :acked 0 :minibuffer "" :mini-rows 1)) key owned text) (clrhash tt-mirror-native--drafts) (tt-mirror-native-apply-frame frame snapshot) (with-current-buffer (window-buffer (frame-root-window frame)) (tt-mirror-native-draft-event ?X) (setq key tt-mirror-native--draft-key text (buffer-string))) (setf (plist-get payload :input-region) nil) (tt-mirror-native-drafts-reconcile snapshot) (with-current-buffer (window-buffer (frame-root-window frame)) (setq owned (tt-mirror-native-draft-event ?Y))) (prin1 (list (plist-get (gethash key tt-mirror-native--drafts) :conflict) owned text)) (tt-mirror-native-detach-frame frame))' 2>/dev/null || echo missing)"

check "queued native draft receives its durable number on reconnect" '9' \
  "$(emacs --batch -Q -L "$HERE" -l tt-mirror-terminal.el --eval '(let ((key (cons "w1" "r1"))) (clrhash tt-mirror-native--drafts) (puthash key (list :commit-n (quote queued)) tt-mirror-native--drafts) (tt-mirror-native--number-queued-draft key 9) (prin1 (plist-get (gethash key tt-mirror-native--drafts) :commit-n)))' 2>/dev/null || echo missing)"

# A connection must authenticate before it can type or receive a snapshot.
curl -sS --max-time 1 -X POST --data-binary $'(:key 112)\n(:key 119)\n(:key 110)\n' \
  "http://127.0.0.1:$PORT/" >/dev/null 2>&1
CURL_RC=$?
sleep 0.3
check "curl POST types nothing and is closed" '("" closed)' \
  "$(emacsclient -s "$H" -e "(list (with-current-buffer \"*scratch*\" (buffer-string)) (if (= $CURL_RC 0) 'open 'closed))")"

FIRST=$(emacsclient -s "$H" -e "(let ((p (open-network-stream \"bad-first\" nil \"localhost\" $PORT)) (wire \"\")) (set-process-filter p (lambda (_ s) (setq wire (concat wire s)))) (process-send-string p \"(:key 112)\\n\") (accept-process-output p 0.3) (list wire (process-status p) (with-current-buffer \"*scratch*\" (buffer-string))))")
check "a key first gets no snapshot or input and closes" '("" closed "")' "$FIRST"

WRONG=$(emacsclient -s "$H" -e "(let ((p (open-network-stream \"wrong-token\" nil \"localhost\" $PORT)) (wire \"\")) (set-process-filter p (lambda (_ s) (setq wire (concat wire s)))) (process-send-string p \"(:hello \\\"wrong-token\\\")\\n\") (accept-process-output p 0.3) (list wire (process-status p)))")
check "a wrong token gets no snapshot and closes" '("" closed)' "$WRONG"

IDLE=$(emacsclient -s "$H" -e "(let ((p (open-network-stream \"idle-hello\" nil \"localhost\" $PORT))) (accept-process-output p 0.8) (process-status p))")
check "an idle snapshot connection times out" 'closed' "$IDLE"

emacs -Q --daemon="$T" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
emacsclient -s "$H" -e '(progn (setq ttr-host-key-lines 0) (advice-add (quote tt-mirror--host-line) :before (lambda (_ line) (when (string-match-p "\\`(:key" line) (setq ttr-host-key-lines (1+ ttr-host-key-lines))))))' >/dev/null
emacsclient -s "$T" -e "(progn (setq tt-mirror--want t tt-mirror--port $PORT tt-mirror-ssh-host nil) (tt-mirror-connect \"localhost\" $PORT))" >/dev/null; sleep 0.8
check "host transport processes do not query on exit" '(nil nil nil)' \
  "$(emacsclient -s "$H" -e '(mapcar (function process-query-on-exit-flag) (list (car tt-mirror--clients) tt-mirror--server tt-mirror--pty))')"
check "phoneclient control is private and no-query" '(t 384 nil)' \
  "$(emacsclient -s "$H" -e '(and (boundp (quote tt-mirror--phoneclient-control)) (process-live-p tt-mirror--phoneclient-control) (list (eq (process-type tt-mirror--phoneclient-control) (quote network)) (file-modes tt-mirror--phoneclient-socket) (process-query-on-exit-flag tt-mirror--phoneclient-control))))' 2>/dev/null || echo nil)"
check "host filter has no frame selection or key write" '(nil nil nil)' \
  "$(emacsclient -s "$H" -e '(let ((body (prin1-to-string (symbol-function (quote tt-mirror--host-line))))) (list (and (string-match-p "(select-frame\\_>" body) t) (and (string-match-p "(select-window\\_>" body) t) (and (string-match-p "KEY %" body) t)))')"
check "serving does not merge terminal keyboards" 'nil' \
  "$(emacsclient -s "$H" -e 'multiple-terminals-merge-keyboards')"

KEY_LINES=$(emacsclient -s "$H" -e 'ttr-host-key-lines')
send '?d' 0.5
NOW_KEY_LINES=$(emacsclient -s "$H" -e 'ttr-host-key-lines')
check "terminal keys use the authenticated input channel" '(t "d" 0)' \
  "($(emacsclient -s "$T" -e '(and (boundp (quote tt-mirror--input-connection)) (process-live-p tt-mirror--input-connection) t)' 2>/dev/null || echo nil) $(hostbuf '*scratch*') $((NOW_KEY_LINES - KEY_LINES)))"
check "first snapshot reports connected" 't' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*Messages*" (and (string-match-p "tt-mirror: connected" (buffer-string)) t))')"
check "terminal accepts identified frame into pure model" 't' \
  "$(emacsclient -s "$T" -e '(and (plist-get tt-mirror--remote-model :hosts) t)')"

# The default lifecycle attaches one whole local frame.  A second private
# terminal temporarily owns the keyboard while proving native topology and
# reversible local-frame restoration.  A viewer cannot use `tt-mirror-start'
# because phoneclient correctly rejects its direct input channel.
emacsclient -s "$T" -e '(tt-mirror-quit)' >/dev/null; sleep 0.3
emacs -Q --daemon="$N" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
emacsclient -s "$N" -e "(progn (setq tt-mirror-ssh-host nil) (switch-to-buffer (get-buffer-create \"phone-native-home\")) (erase-buffer) (insert \"LOCAL\") (tt-mirror-start $PORT))" >/dev/null; sleep 1
check "native start embodies the identified host frame, not *tt-mirror*" '(t t nil)' \
  "$(emacsclient -s "$N" -e '(list (and (frame-live-p tt-mirror--native-frame) t) (and (frame-parameter tt-mirror--native-frame (quote tt-mirror-projection-key)) t) (and (get-buffer-window "*tt-mirror*" tt-mirror--native-frame) t))')"
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (delete-other-windows) (let ((left (selected-window)) (right (split-window-right))) (set-window-buffer left (get-buffer-create "codex-24-proxy")) (set-window-buffer right (get-buffer-create "codex-23-proxy")) (with-current-buffer "codex-24-proxy" (erase-buffer) (insert "TWENTY-FOUR")) (with-current-buffer "codex-23-proxy" (erase-buffer) (insert "TWENTY-THREE"))))' >/dev/null; sleep 0.6
check "host publishes the two-window topology used by native start" '2' \
  "$(emacsclient -s "$H" -e '(length (window-list tt-mirror--frame (quote no-minibuf)))')"
for _ in $(seq 1 30); do
  [ "$(emacsclient -s "$N" -e '(length (window-list tt-mirror--native-frame (quote no-minibuf)))')" = 2 ] && break
  sleep 0.1
done
check "native start follows two real Zone windows side by side" '(2 ("TWENTY-FOUR" "TWENTY-THREE"))' \
  "$(emacsclient -s "$N" -e '(list (length (window-list tt-mirror--native-frame (quote no-minibuf))) (sort (mapcar (lambda (window) (with-current-buffer (window-buffer window) (buffer-string))) (window-list tt-mirror--native-frame (quote no-minibuf))) (function string<)))')"
emacsclient -s "$N" -e '(tt-mirror-quit)' >/dev/null
check "native quit restores the original local frame" '(nil 1 "phone-native-home" "LOCAL")' \
  "$(emacsclient -s "$N" -e '(let ((buffer (window-buffer (selected-window)))) (list tt-mirror--native-frame (length (window-list nil (quote no-minibuf))) (buffer-name buffer) (with-current-buffer buffer (buffer-string))))')"
for _ in $(seq 1 20); do
  [ "$(emacsclient -s "$H" -e '(length tt-mirror--clients)')" = 0 ] && break
  sleep 0.1
done
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (delete-other-windows) (switch-to-buffer "*scratch*") (set-frame-size tt-mirror--frame 70 14))' >/dev/null
emacsclient -s "$T" -e "(progn (setq tt-mirror--want t tt-mirror--port $PORT tt-mirror-ssh-host nil) (tt-mirror-connect \"localhost\" $PORT))" >/dev/null; sleep 0.8

# Phone taps travel as xterm SGR mouse bytes through phoneclient.  The decoder
# is terminal-local to the private mirror tty, never enabled on desk frames.
check "xterm mouse decoding is installed only on the mirror terminal" '(t t)' \
  "$(emacsclient -s "$H" -e '(list (eq tt-mirror--mouse-terminal (frame-terminal tt-mirror--frame)) (terminal-parameter (frame-terminal tt-mirror--frame) (quote xterm-mouse-mode)))' 2>/dev/null || echo missing)"
check "a tap encodes an SGR press and release at one-based coordinates" '"1b5b3c303b343b324d1b5b3c303b343b326d"' \
  "$(emacsclient -s "$T" -e '(tt-mirror--hex-bytes (tt-mirror--mouse-sequence 3 1 (quote mouse-1)))' 2>/dev/null || echo missing)"
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "mouse-test")) (erase-buffer) (insert "zero\none-two-three\ntwo") (goto-char (point-min)))' >/dev/null; sleep 0.4
emacsclient -s "$T" -e '(tt-mirror--send-bytes-now (tt-mirror--mouse-sequence 3 1 (quote mouse-1)))' >/dev/null 2>&1 || true; sleep 0.5
check "a terminal tap moves host point to the named frame cell" '(2 3)' \
  "$(emacsclient -s "$H" -e '(with-current-buffer "mouse-test" (list (line-number-at-pos) (current-column)))')"

# Multiple snapshot viewers receive pictures, but phoneclient accepts KEY/SIZE
# from exactly the explicitly granted client id.  A viewer may request the
# keyboard; only the host-side grant command changes the lease.
VIEWER_ID=22222222222222222222222222222222
VIEWER_HELLO=$(emacsclient -s "$H" -e "(progn (setq ttr-viewer-wire \"\" ttr-viewer (open-network-stream \"q13-viewer\" nil \"localhost\" $PORT)) (set-process-filter ttr-viewer (lambda (_ text) (setq ttr-viewer-wire (concat ttr-viewer-wire text)))) (process-send-string ttr-viewer (concat (prin1-to-string (list :hello tt-mirror--token :client \"$VIEWER_ID\")) \"\\n\")) (accept-process-output ttr-viewer 0.4) (setq ttr-viewer-server (seq-find (lambda (p) (equal (process-get p (quote tt-mirror-client-id)) \"$VIEWER_ID\")) tt-mirror--clients)) (list (process-get ttr-viewer-server (quote tt-mirror-role)) (and (string-match-p \"(:role viewer)\" ttr-viewer-wire) t) (process-get (seq-find (lambda (p) (not (eq p ttr-viewer-server))) tt-mirror--clients) (quote tt-mirror-role))))")
check "the first client owns the keyboard and a second is read-only" '(viewer t keyboard)' "$VIEWER_HELLO"
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "q13-roles")) (erase-buffer))' >/dev/null
VIEWER_DENIED=$(python3 - "$CACHE/$PORT.input.sock" "$(emacsclient -s "$H" -e 'tt-mirror--token' | tr -d '"')" "$VIEWER_ID" <<'PY'
import socket, sys, time
s=socket.socket(socket.AF_UNIX); s.settimeout(1); s.connect(sys.argv[1])
s.sendall(f"HELLO {sys.argv[2]} {sys.argv[3]}\nSIZE 33 9\nKEY 1 76\n".encode())
time.sleep(.2)
try: print("closed" if s.recv(1) == b"" else "open")
except (BrokenPipeError, ConnectionResetError): print("closed")
except socket.timeout: print("open")
s.close()
PY
)
check "phoneclient rejects key and size input from a viewer" '(closed "" 70 14)' \
  "($VIEWER_DENIED $(emacsclient -s "$H" -e '(with-current-buffer "q13-roles" (buffer-string))') $(emacsclient -s "$H" -e '(frame-width tt-mirror--frame)') $(emacsclient -s "$H" -e '(frame-height tt-mirror--frame)'))"
emacsclient -s "$H" -e '(process-send-string ttr-viewer "(:request-keyboard)\n")' >/dev/null; sleep 0.2
check "a viewer request waits for an explicit host grant" "(\"$VIEWER_ID\" viewer)" \
  "$(emacsclient -s "$H" -e '(list (car tt-mirror--keyboard-requests) (process-get ttr-viewer-server (quote tt-mirror-role)))')"
FIRST_ID=$(emacsclient -s "$T" -e 'tt-mirror--client-id' | tr -d '"')
emacsclient -s "$H" -e "(tt-mirror-grant-keyboard \"$VIEWER_ID\")" >/dev/null
python3 - "$CACHE/$PORT.input.sock" "$(emacsclient -s "$H" -e 'tt-mirror--token' | tr -d '"')" "$VIEWER_ID" <<'PY'
import socket, sys, time
s=socket.socket(socket.AF_UNIX); s.connect(sys.argv[1])
s.sendall(f"HELLO {sys.argv[2]} {sys.argv[3]}\nKEY 1 76\n".encode())
time.sleep(.2); s.close()
PY
sleep 0.5
check "an explicit grant transfers both the role and direct input" '(viewer keyboard "v")' \
  "$(emacsclient -s "$H" -e '(list (process-get (seq-find (lambda (p) (not (eq p ttr-viewer-server))) tt-mirror--clients) (quote tt-mirror-role)) (process-get ttr-viewer-server (quote tt-mirror-role)) (with-current-buffer "q13-roles" (buffer-string)))')"
emacsclient -s "$H" -e "(progn (tt-mirror-grant-keyboard \"$FIRST_ID\") (delete-process ttr-viewer))" >/dev/null; sleep 0.3

# Snapshot deltas are based only on a picture the terminal acknowledged.  A
# one-row edit carries that row alone, reconstructs the exact full picture,
# and a receiver without the named base asks for a full resync.
DELTA_UNIT=$(emacsclient -s "$T" -e '(let* ((rows (cl-loop for i below 30 collect (format "%02d %s" i (make-string 60 ?x)))) (old (list :size (cons 70 32) :windows (list (list :edges (list 0 0 70 31) :rows rows :point-row 0 :point-col 1)) :minibuffer "" :acked 0)) (new (copy-tree old)) delta rebuilt) (setf (nth 1 (plist-get (car (plist-get new :windows)) :rows)) "bXta") (setq delta (tt-mirror--snapshot-delta old new) rebuilt (tt-mirror--apply-snapshot-delta old delta)) (list (equal-including-properties rebuilt new) (< (length (prin1-to-string delta)) (length (prin1-to-string new))) (plist-get (cdr (assq 0 (plist-get delta :windows))) :rows)))' 2>/dev/null || echo missing)
check "one changed row makes a smaller exact snapshot delta" '(t t (:patch (1 "bXta")))' "$DELTA_UNIT"
check "a delta with no matching base requests a full resync" '(nil "(:resync 99)\n")' \
  "$(emacsclient -s "$T" -e '(let ((tt-mirror-last-snapshot nil) (tt-mirror--last-snapshot-seq nil) sent) (list (tt-mirror--accept-snapshot-message (quote (:seq 100 :base 99 :delta t :changes nil :windows nil)) (lambda (text) (setq sent text))) sent))' 2>/dev/null || echo missing)"
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "delta-test")) (erase-buffer) (dotimes (i 30) (insert (format "%02d %s\n" i (make-string 55 ?x)))))' >/dev/null; sleep 0.5
emacsclient -s "$H" -e '(with-current-buffer "delta-test" (goto-char (point-min)) (forward-char 4) (delete-char 1) (insert "Y"))' >/dev/null; sleep 0.5
check "a live one-row edit uses a smaller acknowledged delta" '(delta t t)' \
  "($(emacsclient -s "$H" -e '(process-get (car tt-mirror--clients) (quote tt-mirror-last-wire-kind))') $(emacsclient -s "$H" -e '(< (process-get (car tt-mirror--clients) (quote tt-mirror-last-wire-size)) (process-get (car tt-mirror--clients) (quote tt-mirror-last-full-wire-size)))') $(emacsclient -s "$T" -e '(and (string-match-p "00 xY" (substring-no-properties (car (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :rows)))) t)'))"

# Q6 advertises host-owned editable prompt regions; Q7 will use this contract
# to create the terminal's local line editor.  Agent REPLs expose the marker
# directly, while password minibuffers are deliberately never advertised.
check "an agent prompt reports exact editable bounds and text" '(agent-chat t "hello" 2)' \
  "$(emacsclient -s "$H" -e '(with-temp-buffer (insert "prompt> hello") (setq-local major-mode (quote codex-repl-mode) agent-chat--input-start (copy-marker 9)) (goto-char 11) (let ((r (tt-mirror--input-region))) (list (plist-get r :kind) (plist-get r :prompt) (plist-get r :text) (plist-get r :point))))' 2>/dev/null || echo missing)"
check "password minibuffers never advertise a local input region" 'nil' \
  "$(emacsclient -s "$H" -e '(with-temp-buffer (setq-local read-passwd-mode t) (cl-letf (((symbol-function (quote minibufferp)) (lambda (&optional _) t))) (tt-mirror--input-region)))' 2>/dev/null || echo missing)"
check "a live comint process mark starts its input region" '(comint "hi" 2)' \
  "$(emacsclient -s "$H" -e '(with-temp-buffer (let ((p (make-pipe-process :name "q6-comint" :buffer (current-buffer) :noquery t))) (unwind-protect (progn (insert "prompt> hi") (set-marker (process-mark p) 9) (setq major-mode (quote comint-mode)) (goto-char 11) (let ((r (tt-mirror--input-region))) (list (plist-get r :kind) (plist-get r :text) (plist-get r :point)))) (delete-process p))))')"
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "q6-agent-prompt")) (erase-buffer) (insert "prompt> hello") (setq-local agent-chat--input-start (copy-marker 9)) (goto-char 11))' >/dev/null; sleep 0.4
check "the selected prompt descriptor travels in the snapshot" '(agent-chat "hello" 2 t)' \
  "$(emacsclient -s "$T" -e '(let ((r (plist-get (car (seq-filter (lambda (w) (plist-get w :selected)) (plist-get tt-mirror-last-snapshot :windows))) :input-region))) (list (plist-get r :kind) (plist-get r :text) (plist-get r :point) (and (stringp (plist-get r :revision)) t)))')"

# Q7 edits an advertised single-line prompt entirely on the terminal.  The
# host is untouched until the idle handover, then ordinary numbered tty keys
# replace its input.  A host-side revision change wins over an uncommitted edit.
check "granted line mode is enabled by default on both ends" 't t' \
  "$(emacsclient -s "$H" -e 'tt-mirror-line-mode-enabled') $(emacsclient -s "$T" -e 'tt-mirror-line-mode-enabled')"
emacsclient -s "$H" -e '(setq tt-mirror-line-mode-enabled nil)' >/dev/null
emacsclient -s "$T" -e '(setq tt-mirror-line-mode-enabled nil)' >/dev/null
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "q7-line-mode")) (erase-buffer) (insert "prompt> abc") (setq-local agent-chat--input-start (copy-marker 9)) (use-local-map (let ((map (make-sparse-keymap))) (define-key map (kbd "C-a") (lambda () (interactive) (goto-char agent-chat--input-start))) (define-key map (kbd "C-k") (quote kill-line)) (define-key map (kbd "RET") (quote newline)) map)) (kill-new "host-kill") (goto-char (point-max)))' >/dev/null; sleep 0.5
check "explicitly disabled line replacement stays inactive" '(nil nil)' \
  "$(emacsclient -s "$T" -e '(list tt-mirror-line-mode-enabled (tt-mirror--line-edit-event ?X))')"
emacsclient -s "$T" -e '(progn (setq tt-mirror-line-mode-enabled t tt-mirror-line-mode-idle-delay 5) (tt-mirror--line-edit-event ?X))' >/dev/null
check "line mode edits locally without touching the host or showing a late underline" '("abc" "abcX" t nil)' \
  "($(emacsclient -s "$H" -e '(with-current-buffer "q7-line-mode" (buffer-substring-no-properties agent-chat--input-start (point-max)))') $(emacsclient -s "$T" -e '(plist-get tt-mirror--line-edit :text)') $(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (and (string-match-p "prompt> abcX" (buffer-string)) t))') $(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (text-property-any (point-min) (point-max) (quote face) (quote tt-mirror-prediction)))'))"
emacsclient -s "$T" -e '(progn (tt-mirror--line-edit-event (quote left)) (tt-mirror--line-edit-event 127) (tt-mirror--line-edit-event 31))' >/dev/null
check "line mode supports motion, deletion and undo" '"abcX"' "$(emacsclient -s "$T" -e '(plist-get tt-mirror--line-edit :text)')"
check "a pending handover cannot start again from a stale snapshot" '(nil 0 "committed")' \
  "$(emacsclient -s "$T" -e '(let ((saved tt-mirror--line-edit) (starts 0)) (unwind-protect (progn (setq tt-mirror--line-edit (list :text "committed" :commit-n 999)) (cl-letf (((symbol-function (quote tt-mirror--start-line-edit)) (lambda () (setq starts (1+ starts)) t))) (list (tt-mirror--line-edit-event ?Q) starts (plist-get tt-mirror--line-edit :text)))) (setq tt-mirror--line-edit saved)))')"
emacsclient -s "$T" -e '(progn (setq tt-mirror-line-mode-idle-delay 0.2) (tt-mirror--line-edit-schedule))' >/dev/null; sleep 0.8
check "idle handover replaces input, preserves kill ring, and clears on ack" '("abcX" "host-kill" nil)' \
  "($(emacsclient -s "$H" -e '(with-current-buffer "q7-line-mode" (buffer-substring-no-properties agent-chat--input-start (point-max)))') $(emacsclient -s "$H" -e '(current-kill 0 t)') $(emacsclient -s "$T" -e 'tt-mirror--line-edit'))"
emacsclient -s "$T" -e '(progn (setq tt-mirror-line-mode-idle-delay 5) (tt-mirror--line-edit-event ?Z))' >/dev/null
emacsclient -s "$H" -e '(with-current-buffer "q7-line-mode" (delete-region agent-chat--input-start (point-max)) (goto-char (point-max)) (insert "HOST"))' >/dev/null; sleep 0.5
check "a host revision change cancels an uncommitted local edit" '(nil "HOST")' \
  "($(emacsclient -s "$T" -e 'tt-mirror--line-edit') $(emacsclient -s "$T" -e '(plist-get (plist-get (car (seq-filter (lambda (w) (plist-get w :selected)) (plist-get tt-mirror-last-snapshot :windows))) :input-region) :text)'))"
emacsclient -s "$T" -e '(progn (kill-new "YY") (tt-mirror--line-edit-event 25) (tt-mirror--line-edit-event 13))' >/dev/null; sleep 0.8
check "line-mode yank and RET submit through the numbered tty path" '("HOSTYY\n" nil)' \
  "($(emacsclient -s "$H" -e '(with-current-buffer "q7-line-mode" (buffer-substring-no-properties agent-chat--input-start (point-max)))') $(emacsclient -s "$T" -e 'tt-mirror--line-edit'))"

# Recordings contain the same display-sanitized full snapshots as the wire,
# never raw password text, and replay through the ordinary terminal renderer.
RECORDING="$CACHE/q12.record"
emacsclient -s "$H" -e "(progn (tt-mirror-record-start \"$RECORDING\") (with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create \"q12-record\")) (erase-buffer) (insert \"hunter2\") (put-text-property (point-min) (point-max) (quote display) \"*******\") (goto-char (point-max))) (tt-mirror--tick) (with-current-buffer \"q12-record\" (let ((inhibit-read-only t)) (erase-buffer) (insert \"final replay\"))) (tt-mirror--tick) (tt-mirror-record-stop))" >/dev/null 2>&1 || true
check "recordings are private, replayable, and contain no masked plaintext" '600 no-secret masked final' \
  "$([ -f "$RECORDING" ] && stat -c %a "$RECORDING" || echo missing) $([ -f "$RECORDING" ] && ! grep -q hunter2 "$RECORDING" && echo no-secret || echo leaked) $([ -f "$RECORDING" ] && grep -q '\*\*\*\*\*\*\*' "$RECORDING" && echo masked || echo no-mask) $(emacsclient -s "$T" -e "(progn (tt-mirror-replay \"$RECORDING\") (and (string-match-p \"final replay\" (with-current-buffer \"*tt-mirror*\" (buffer-string))) (quote final)))" 2>/dev/null || echo missing)"

# A browse request caused by mirror-frame input opens on the terminal.  The
# advice is frame-scoped, malformed control messages are ignored, and no real
# browser is launched in this test.
emacsclient -s "$T" -e '(setq ttr-browsed nil tt-mirror-browse-url-function (lambda (url &rest _) (setq ttr-browsed url)))' >/dev/null
check "browse-url handoff advice is active only while serving" 't' \
  "$(emacsclient -s "$H" -e '(and (advice-member-p (function tt-mirror--browse-url) (quote browse-url)) t)')"
emacsclient -s "$H" -e '(let ((last-event-frame tt-mirror--frame)) (browse-url "https://example.test/from-host"))' >/dev/null; sleep 0.4
check "a mirror-frame URL opens through the terminal function" '"https://example.test/from-host"' \
  "$(emacsclient -s "$T" -e 'ttr-browsed')"
check "a desk-frame browse-url call keeps its original behavior" '("https://example.test/desk" (new-window))' \
  "$(emacsclient -s "$H" -e '(let ((last-event-frame (quote desk)) called) (tt-mirror--browse-url (lambda (url &rest args) (setq called (list url args))) "https://example.test/desk" (quote new-window)) called)')"
emacsclient -s "$T" -e '(progn (setq ttr-browsed nil) (tt-mirror--filter nil "(:browse 3)\n") (accept-process-output nil 0.1))' >/dev/null
check "a malformed browse control line is ignored" 'nil' "$(emacsclient -s "$T" -e 'ttr-browsed')"

# The public mode command always targets *tt-mirror*, even when evaluated
# elsewhere.  Its inactive header is local UI, so advertised host size stays
# unchanged while the picture is visibly dimmed.
SIZE_ON=$(emacsclient -s "$H" -e '(cons (frame-width tt-mirror--frame) (frame-height tt-mirror--frame))')
emacsclient -s "$T" -e '(with-current-buffer (get-buffer-create "before") (tt-mirror-input-mode -1))' >/dev/null; sleep 0.5
check "input mode off shows a header and dims the mirror" '(nil t t)' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (list tt-mirror--buffer-input-mode (and header-line-format t) (and tt-mirror--inactive-face-remap t)))')"
SIZE_OFF=$(emacsclient -s "$H" -e '(cons (frame-width tt-mirror--frame) (frame-height tt-mirror--frame))')
emacsclient -s "$T" -e '(with-current-buffer (get-buffer-create "before") (tt-mirror-input-mode 1))' >/dev/null; sleep 0.5
check "remote input-mode enable targets the mirror and clears both cues" '(t nil nil)' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (list tt-mirror--buffer-input-mode header-line-format tt-mirror--inactive-face-remap))')"
SIZE_AGAIN=$(emacsclient -s "$H" -e '(cons (frame-width tt-mirror--frame) (frame-height tt-mirror--frame))')
check "inactive header does not change advertised host size" "$SIZE_ON $SIZE_ON" "$SIZE_OFF $SIZE_AGAIN"

# C-z is `suspend-frame' on this tty.  The mirrored frame must refuse it
# without letting its pty hang up, while the advice is conditional elsewhere.
check "C-z is suspend-frame in the mirror tty" 'suspend-frame' \
  "$(emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (key-binding (kbd "C-z")))')"
send '?\C-z' 0.5
check "C-z leaves the mirror and helper alive and explains why" '(t t t)' \
  "$(emacsclient -s "$H" -e '(list (and (process-live-p tt-mirror--server) t) (and (process-live-p tt-mirror--phoneclient) t) (with-current-buffer "*Messages*" (and (string-match-p "C-z: the mirror frame cannot be suspended" (buffer-string)) t)))')"
check "suspend advice is inactive outside the mirror frame" 't' \
  "$(emacsclient -s "$H" -e '(cl-letf (((symbol-function (quote selected-frame)) (lambda () (quote desk)))) (let (called) (tt-mirror--suspend (lambda (&rest _) (setq called t))) called))')"

# Pin xterm modifyOtherKeys decoding, including after C-x.  The two prefixed
# bindings are test commands so success means Emacs received exactly those
# two-event sequences rather than the old C-x @ c bytes.
emacsclient -s "$H" -e '(progn (setq ttr-modified-key nil) (global-set-key (kbd "C-x C--") (lambda () (interactive) (setq ttr-modified-key (quote cx-minus)))) (global-set-key (kbd "C-x C-/") (lambda () (interactive) (setq ttr-modified-key (quote cx-slash)))))' >/dev/null
send '?\C-x (aref (kbd "C--") 0)' 0.4
check "C-x C-- is decoded as one prefixed sequence" 'cx-minus' "$(emacsclient -s "$H" -e 'ttr-modified-key')"
emacsclient -s "$H" -e '(setq ttr-modified-key nil)' >/dev/null
send '?\C-x (aref (kbd "C-/") 0)' 0.4
check "C-x C-/ is decoded as one prefixed sequence" 'cx-slash' "$(emacsclient -s "$H" -e 'ttr-modified-key')"
check "C-- keeps its default negative-argument binding" 'negative-argument' \
  "$(emacsclient -s "$H" -e '(key-binding (kbd "C--"))')"
send '(aref (kbd "C--") 0)' 0.3
check "C-- runs negative-argument" '-' "$(emacsclient -s "$H" -e 'prefix-arg')"
send '?\C-g' 0.2
send '?\C-x ?b ?u ?n ?d ?o ?- ?k ?e ?y (quote return) ?a ?b ?c' 0.4
send '(aref (kbd "C-/") 0)' 0.4
check "C-/ runs undo" '("" undo)' "$(emacsclient -s "$H" -e '(list (with-current-buffer "undo-key" (buffer-string)) last-command)')"

# A real second tty frame exercises normal command-loop routing.  While an
# eval waits with the desk frame selected, direct phone input must queue for
# and then run in the mirror frame without changing the eval's frame.
DESK=ttr-desk-$$
tmux new-session -d -s "$DESK" -x 70 -y 14 "TERM=xterm-256color emacsclient -s $H -t"; sleep 1
emacsclient -s "$H" -e '(setq ttr-desk-frame (seq-find (lambda (f) (and (frame-live-p f) (not (eq f tt-mirror--frame)) (not (eq f terminal-frame)))) (frame-list)))' >/dev/null
tmux send-keys -t "$DESK" C-x b d e s k - r o u t e Enter; sleep 0.3
send '?\C-x ?b ?m ?i ?r ?r ?o ?r ?- ?r ?o ?u ?t ?e (quote return)' 0.4
# Make the desk tty the most recent input source before its waiting eval.
tmux send-keys -t "$DESK" C-g; sleep 0.2
emacsclient -s "$H" -e '(select-frame ttr-desk-frame)' >/dev/null
ROUTE_OUT=/tmp/tt-d1d-route-$$.out
emacsclient -s "$H" -e '(let ((before (selected-frame))) (sit-for 2) (list (eq before (selected-frame)) (eq before ttr-desk-frame)))' >"$ROUTE_OUT" & ROUTE_PID=$!
sleep 0.4; emacsclient -s "$T" -e '(tt-mirror-send-event ?x)' >/dev/null; wait "$ROUTE_PID"; sleep 0.3
check "desk eval keeps its selected frame while phone input waits" '(t t)' "$(cat "$ROUTE_OUT")"
check "queued phone input lands in the mirror frame" '"x"' "$(hostbuf mirror-route)"
tmux send-keys -t "$DESK" -l D; sleep 0.2
emacsclient -s "$T" -e '(tt-mirror-send-event ?P)' >/dev/null; sleep 0.5
check "desk and phone type-ahead stay in their own buffers" '("D" "xP")' \
  "$(emacsclient -s "$H" -e '(list (with-current-buffer "desk-route" (buffer-string)) (with-current-buffer "mirror-route" (buffer-string)))')"
tmux kill-session -t "$DESK" 2>/dev/null; DESK=
sleep 0.3
emacsclient -s "$H" -e '(select-frame tt-mirror--frame)' >/dev/null
send '?\C-x ?b ?* ?s ?c ?r ?a ?t ?c ?h ?* (quote return)' 0.4

# Dropping direct input tears down the paired snapshot connection.  A key
# typed while they are down is not sent, and the normal retry recreates both.
emacsclient -s "$T" -e '(when (and (boundp (quote tt-mirror--input-connection)) (process-live-p tt-mirror--input-connection)) (delete-process tt-mirror--input-connection))' >/dev/null; sleep 0.3
send '?f' 0.5
NOW_KEY_LINES=$(emacsclient -s "$H" -e 'ttr-host-key-lines')
check "input loss disconnects both channels and queues typed keys" '(nil nil "d" 0 1 t)' \
  "($(emacsclient -s "$T" -e '(process-live-p tt-mirror--input-connection)' 2>/dev/null || echo nil) $(emacsclient -s "$T" -e '(process-live-p tt-mirror--connection)' 2>/dev/null || echo nil) $(hostbuf '*scratch*') $((NOW_KEY_LINES - KEY_LINES)) $(emacsclient -s "$T" -e '(length tt-mirror--queued-events)') $(emacsclient -s "$T" -e '(with-current-buffer "*Messages*" (and (string-match-p "tt-mirror: connecting…" (buffer-string)) t))'))"
sleep 2.5
send '?g' 0.5
NOW_KEY_LINES=$(emacsclient -s "$H" -e 'ttr-host-key-lines')
check "retry restores both channels and flushes queued input" '(t t "dfg" 0 0)' \
  "($(emacsclient -s "$T" -e '(and (process-live-p tt-mirror--input-connection) t)' 2>/dev/null || echo nil) $(emacsclient -s "$T" -e '(and (process-live-p tt-mirror--connection) t)' 2>/dev/null || echo nil) $(hostbuf '*scratch*') $((NOW_KEY_LINES - KEY_LINES)) $(emacsclient -s "$T" -e '(length tt-mirror--queued-events)'))"

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "display-test")) (erase-buffer) (insert "abcdef") (add-text-properties 2 6 (list (quote display) (propertize "XY" (quote face) (quote bold)))) (goto-char 6))' >/dev/null; sleep 0.5
check "string display replaces its whole run" '"aXYf"' \
  "$(emacsclient -s "$T" -e '(substring-no-properties (car (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :rows)))')"
check "display replacement keeps its face" 'bold' \
  "$(emacsclient -s "$T" -e '(plist-get (get-text-property 1 (quote face) (car (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :rows))) :weight)')"
check "cursor column follows displayed width" '3' \
  "$(emacsclient -s "$T" -e '(plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :point-col)')"

# Effective display faces include overlay spans and the active region, but a
# window-restricted overlay must not paint another view of the same buffer.
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "overlay-face-test")) (erase-buffer) (insert "abcdef") (let ((a (make-overlay 2 4)) (b (make-overlay 4 6))) (overlay-put a (quote face) (quote isearch)) (overlay-put b (quote face) (quote hl-line))) (goto-char (point-max)))' >/dev/null; sleep 0.5
check "isearch and hl-line overlay faces keep exact spans" '(nil t t t nil)' \
  "$(emacsclient -s "$T" -e '(let* ((row (car (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :rows))) (faces (mapcar (lambda (i) (get-text-property i (quote face) row)) (number-sequence 0 5)))) (list (nth 0 faces) (equal (nth 1 faces) (nth 2 faces)) (not (equal (nth 2 faces) (nth 3 faces))) (equal (nth 3 faces) (nth 4 faces)) (nth 5 faces)))')"
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (with-current-buffer "overlay-face-test" (remove-overlays) (goto-char 5) (set-mark 2) (setq mark-active t deactivate-mark nil transient-mark-mode t)) (set-window-point (selected-window) 5))' >/dev/null; sleep 0.5
check "the active region is a face span" '(nil t t t nil nil)' \
  "$(emacs -Q --batch -l "$HERE/tt-mirror.el" --eval '(with-temp-buffer (insert "abcdef") (let ((w (selected-window)) (old (window-buffer))) (set-window-buffer w (current-buffer)) (goto-char 5) (set-mark 2) (setq mark-active t transient-mark-mode t) (let ((row (car (tt-mirror--displayed-region 1 7 5 w)))) (prin1 (mapcar (lambda (i) (and (get-text-property i (quote face) row) t)) (number-sequence 0 5)))) (set-window-buffer w old)))')"
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (with-current-buffer "overlay-face-test" (setq mark-active nil)) (let* ((left (selected-window)) (right (split-window-right)) (buffer (get-buffer "overlay-face-test")) (ov (make-overlay 1 4 buffer))) (set-window-buffer right buffer) (overlay-put ov (quote window) left) (overlay-put ov (quote face) (quote underline))))' >/dev/null; sleep 0.5
check "a window-restricted overlay paints only its window" '(t nil)' \
  "$(emacsclient -s "$T" -e '(let ((windows (plist-get tt-mirror-last-snapshot :windows))) (list (and (get-text-property 0 (quote face) (car (plist-get (nth 0 windows) :rows))) t) (get-text-property 0 (quote face) (car (plist-get (nth 1 windows) :rows)))))')"
send '?\C-x ?1' 0.4

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "invisible-test")) (erase-buffer) (insert "abHIDDENcd") (put-text-property 3 9 (quote invisible) t) (setq buffer-invisibility-spec t) (goto-char (point-max)))' >/dev/null; sleep 0.5
check "plain invisible text is omitted" '"abcd"' \
  "$(emacsclient -s "$T" -e '(substring-no-properties (car (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :rows)))')"
check "cursor column follows invisible text" '4' \
  "$(emacsclient -s "$T" -e '(plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :point-col)')"

# Display prefixes occupy real host columns but are not buffer text.
emacsclient -s "$H" -e '(progn (tt-mirror--resize 20 12) (with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "prefix-test")) (erase-buffer) (insert (make-string 45 ?x)) (setq-local line-prefix (propertize "> " (quote face) (quote bold)) wrap-prefix (propertize "| " (quote face) (quote italic))) (goto-char 5)))' >/dev/null; sleep 0.6
check "line-prefix and wrap-prefix occupy their host rows" '(t t)' \
  "$(emacsclient -s "$T" -e '(let ((rows (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :rows))) (list (string-prefix-p "> " (nth 0 rows)) (string-prefix-p "| " (nth 1 rows))))')"
check "row prefixes retain their faces" '(bold italic)' \
  "$(emacsclient -s "$T" -e '(let ((rows (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :rows))) (list (plist-get (get-text-property 0 (quote face) (nth 0 rows)) :weight) (plist-get (get-text-property 0 (quote face) (nth 1 rows)) :slant)))')"
check "cursor column includes the line prefix" '6' \
  "$(emacsclient -s "$T" -e '(plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :point-col)')"
emacsclient -s "$H" -e '(tt-mirror--resize 70 14)' >/dev/null; sleep 0.4

# Tty line numbers consume `line-number-display-width' plus Emacs's two
# padding columns.  They precede text but continuation rows keep that gutter
# blank, while vertical-motion still chooses the host's exact wrap points.
emacsclient -s "$H" -e '(progn (tt-mirror--resize 53 12) (with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "line-number-test")) (erase-buffer) (insert (make-string 90 ?a)) (goto-char 11) (setq-local display-line-numbers t)))' >/dev/null; sleep 0.6
check "line-number gutter width includes tty padding" 't' \
  "$(emacsclient -s "$T" -e '(let* ((w (car (plist-get tt-mirror-last-snapshot :windows))) (n (plist-get w :line-number-width)) (gutter (substring (car (car (tt-mirror--compose tt-mirror-last-snapshot))) 0 n))) (and (= n 4) (equal (substring-no-properties gutter) "  1 ") (eq (get-text-property 0 (quote face) gutter) (quote line-number-current-line))))')"
check "numbered text wraps at the host wrap point" 't' \
  "$(emacsclient -s "$H" -e '(let* ((w (frame-selected-window tt-mirror--frame)) (snap (tt-mirror--window w)) (row (car (plist-get snap :rows)))) (and (= (1- (string-width row)) (window-max-chars-per-line w)) (string-suffix-p "\\" row)))')"
check "a continuation row has a blank line-number gutter" '"    "' \
  "$(emacsclient -s "$T" -e '(let* ((w (car (plist-get tt-mirror-last-snapshot :windows))) (n (plist-get w :line-number-width)) (line (nth 1 (car (tt-mirror--compose tt-mirror-last-snapshot))))) (substring-no-properties line 0 n))')"
check "cursor column includes the line-number gutter" 't' \
  "$(emacsclient -s "$T" -e '(let* ((w (car (plist-get tt-mirror-last-snapshot :windows))) (composed (tt-mirror--compose tt-mirror-last-snapshot))) (= (nth 2 composed) (+ (plist-get w :line-number-width) (plist-get w :point-col))))')"

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (with-current-buffer "line-number-test" (erase-buffer) (insert "one\ntwo\nthree\nfour\nfive\n") (goto-char (point-min)) (forward-line 2) (setq-local display-line-numbers (quote relative) display-line-numbers-current-absolute t)))' >/dev/null; sleep 0.5
check "relative line numbers use distance and absolute current line" '((2) (1) (3 . t) (1) (2))' \
  "$(emacsclient -s "$T" -e '(seq-take (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :line-numbers) 5)')"
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (with-current-buffer "line-number-test" (setq-local display-line-numbers nil) (erase-buffer) (insert "plain") (goto-char (point-max))))' >/dev/null; sleep 0.5
check "rows are unchanged when line numbers are off" '(nil nil "plain" 5)' \
  "$(emacsclient -s "$T" -e '(let ((w (car (plist-get tt-mirror-last-snapshot :windows)))) (list (plist-get w :line-number-width) (plist-get w :line-numbers) (substring-no-properties (car (plist-get w :rows))) (plist-get w :point-col)))')"
emacsclient -s "$H" -e '(tt-mirror--resize 70 14)' >/dev/null; sleep 0.4

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "outline-test")) (erase-buffer) (insert "* One\nbody one\nbody two\n* Two\n* Three\n") (outline-mode) (goto-char (point-min)) (outline-hide-subtree))' >/dev/null; sleep 0.5
check "folded outline stays one frame high" '14' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (1+ (cl-count ?\n (buffer-string))))')"
check "folded outline shows ellipsis and following headings" 'yes' \
  "$(case "$(mirror)" in *'* One...'*'* Two'*'* Three'*) echo yes;; *) echo no;; esac)"
check "folded outline sends no body text" 'no' \
  "$(case "$(mirror)" in *'body one'*|*'body two'*) echo yes;; *) echo no;; esac)"

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "display-newline-test")) (erase-buffer) (insert "LXR") (put-text-property 2 3 (quote display) "a\nb") (goto-char (point-max)))' >/dev/null; sleep 0.5
check "a display newline cannot split a snapshot row" 'nil' \
  "$(emacsclient -s "$T" -e '(string-match-p "\n" (car (plist-get (car (plist-get tt-mirror-last-snapshot :windows)) :rows)))')"

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "chrome-test")) (erase-buffer) (dotimes (i 20) (insert (format "L%02d\n" (1+ i)))) (setq-local header-line-format "HDR" tab-line-format nil mode-line-format "MODE") (goto-char (point-min)) (set-window-start nil (point-min)))' >/dev/null; sleep 0.5
check "header occupies the first window row" 'yes' \
  "$(case "$(mirrorline 1)" in *'HDR'*) echo yes;; *) echo no;; esac)"
check "text follows the header" 'yes' \
  "$(case "$(mirrorline 2)" in *'L01'*) echo yes;; *) echo no;; esac)"
check "mode line stays at the window bottom" 'yes' \
  "$(case "$(mirrorline 13)" in *'MODE'*) echo yes;; *) echo no;; esac)"
check "header layout keeps the frame height" '14' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (1+ (cl-count ?\n (buffer-string))))')"

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (with-current-buffer "chrome-test" (setq-local header-line-format nil) (tab-line-mode 1) (setq-local tab-line-format "TAB" mode-line-format "MODE")) (set-window-start nil (point-min)))' >/dev/null; sleep 0.5
check "tab line is above the text" 'yes' \
  "$(case "$(mirrorline 1)|$(mirrorline 2)|$(mirrorline 13)" in *'TAB'*'L01'*'MODE'*) echo yes;; *) echo no;; esac)"

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (with-current-buffer "chrome-test" (tab-line-mode -1) (setq-local tab-line-format nil mode-line-format nil)) (set-window-start nil (point-min)))' >/dev/null; sleep 0.5
check "no-mode-line window keeps its last text row" 'yes' \
  "$(case "$(mirrorline 13)" in *'L13'*) echo yes;; *) echo no;; esac)"
check "no-mode-line layout keeps the frame height" '14' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (1+ (cl-count ?\n (buffer-string))))')"

emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (delete-other-windows) (let ((left (selected-window)) (right (split-window-right)) (lb (get-buffer-create "chrome-left")) (rb (get-buffer-create "chrome-right"))) (set-window-buffer left lb) (set-window-buffer right rb) (with-current-buffer lb (erase-buffer) (insert "LEFT1\nLEFT2\n") (setq-local header-line-format "HDR-L" mode-line-format "LMODE")) (with-current-buffer rb (erase-buffer) (insert "RIGHT1\nRIGHT2\n") (setq-local header-line-format nil mode-line-format "RMODE")) (set-window-start left 1) (set-window-start right 1)))' >/dev/null; sleep 0.5
check "side-by-side header columns stay aligned" 'yes' \
  "$(case "$(mirrorline 1)|$(mirrorline 2)" in *'HDR-L'*'RIGHT1'*'|'*'LEFT1'*'RIGHT2'*) echo yes;; *) echo no;; esac)"
check "side-by-side chrome keeps the frame height" '14' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (1+ (cl-count ?\n (buffer-string))))')"
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (delete-other-windows) (switch-to-buffer (get-buffer-create "display-newline-test")))' >/dev/null; sleep 0.3

# Capture incoming bytes before the terminal filter parses them: the password
# must be absent from the wire itself, not merely hidden by terminal drawing.
emacsclient -s "$T" -e '(progn (setq ttr-wire "") (set-process-filter tt-mirror--connection (lambda (p s) (setq ttr-wire (concat ttr-wire s)) (tt-mirror--filter p s))))' >/dev/null
emacsclient -s "$T" -e '(dolist (e (append (kbd "M-:") (string-to-list "(setq pw (read-passwd \"pw: \"))") (list (quote return)))) (tt-mirror-send-event e))' >/dev/null; sleep 0.6
emacsclient -s "$T" -e '(dolist (e (string-to-list "hunter2")) (tt-mirror-send-event e))' >/dev/null; sleep 0.6
check "password plaintext is absent from raw snapshots" 'nil' \
  "$(emacsclient -s "$T" -e '(and (string-match-p "hunter2" ttr-wire) t)')"
check "no local echo at a password prompt" 'nil' \
  "$(emacsclient -s "$T" -e '(plist-get tt-mirror-last-snapshot :self-insert)')"
check "password prompt shows stars" 'yes' \
  "$(case "$(mirror)" in *'pw: *******'*) echo yes;; *) echo no;; esac)"
check "password cursor is after the stars" '"pw: *******"' \
  "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (tt-mirror--cursor-pos)) (buffer-substring-no-properties (line-beginning-position) (point))))')"
send '?\C-g' 0.5

# phoneclient closes the key channel when its key queue overflows; the host
# must then stop mirroring rather than drop keys silently.
emacsclient -s "$H" -e '(delete-process tt-mirror--phoneclient-control)' >/dev/null; sleep 0.5
check "a closed key channel stops mirroring" '(nil nil)' \
  "$(emacsclient -s "$H" -e '(list tt-mirror--server (process-live-p tt-mirror--phoneclient))')"
emacsclient -s "$H" -e "(tt-mirror-host-start $PORT 70 14)" >/dev/null
wait_frame "$H" || true
emacsclient -s "$T" -e "(tt-mirror-connect \"localhost\" $PORT)" >/dev/null; sleep 0.8

# The terminal side must not need openssl (Android Emacs has none).
check "terminal client id needs no external program" '(t 32)' \
  "$(emacsclient -s "$T" -e '(cl-letf (((symbol-function (quote call-process)) (lambda (&rest _) (error "no programs")))) (let ((id (tt-mirror--new-client-id))) (list (and (string-match-p "\\`[[:xdigit:]]+\\'"'"'" id) t) (length id))))')"

check "host and terminal interactive defaults agree" '((7097) (7097) 7097)' \
  "$(emacsclient -s "$T" -e '(condition-case nil (cl-letf (((symbol-function (quote read-number)) (lambda (_ default) default))) (list (eval (cadr (interactive-form (quote tt-mirror-host-start)))) (eval (cadr (interactive-form (quote tt-mirror-start)))) tt-mirror-default-port)) (error nil))')"

# Stub start-process so this inspects the ssh argv without contacting a host.
check "tunnel ssh is noninteractive, bounded, and forwards input" '(yes yes yes)' \
  "$(emacsclient -s "$T" -e '(let ((args (and (fboundp (quote tt-mirror--ssh-arguments)) (tt-mirror--ssh-arguments)))) (list (if (member "BatchMode=yes" args) (quote yes) (quote no)) (if (seq-some (lambda (x) (and (stringp x) (string-prefix-p "ConnectTimeout=" x))) args) (quote yes) (quote no)) (if (seq-some (lambda (x) (and (stringp x) (string-match-p "input\\.sock" x))) args) (quote yes) (quote no))))' 2>/dev/null || echo nil)"

# Replace ssh with a local shell that fails immediately.  Its two failures are
# one streak, so exactly one diagnostic points at the tunnel buffer.
check "fast tunnel failures are reported once per streak" '1' \
  "$(emacsclient -s "$T" -e '(let ((real (symbol-function (quote start-process))) (start (with-current-buffer (get-buffer-create "*Messages*") (point-max)))) (when (get-buffer "*tt-tunnel*") (kill-buffer "*tt-tunnel*")) (setq tt-mirror--want t tt-mirror--tunnel-failure-reported nil) (cl-letf (((symbol-function (quote start-process)) (lambda (name buffer &rest _) (funcall real name buffer "sh" "-c" "echo stub-tunnel-error; exit 255")))) (dotimes (_ 2) (let ((p (tt-mirror--start-tunnel))) (while (process-live-p p) (accept-process-output p 0.1)) (accept-process-output p 0.1)))) (setq tt-mirror--want nil) (when (timerp tt-mirror--retry-timer) (cancel-timer tt-mirror--retry-timer)) (setq tt-mirror--retry-timer nil) (with-current-buffer "*Messages*" (how-many "tt-mirror: ssh tunnel failed; see \\*tt-tunnel\\*" start (point-max))))')"

# Bad snapshot lines and legacy snapshot keys are ignored.  Invalid sizes
# must neither resize the frame nor interfere with later direct input.
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer (get-buffer-create "bad-input")) (erase-buffer))' >/dev/null
emacsclient -s "$T" -e '(process-send-string tt-mirror--connection "(:key [1 2])\n(:key\ngarbage)\n(:key 86 :n 1)\n")' >/dev/null; sleep 0.3
check "snapshot key lines are ignored" '""' "$(hostbuf bad-input)"
send '?V ?W' 0.5
check "direct input still runs after bad snapshot lines" '"W"' "$(hostbuf bad-input)"
OLD_SIZE=$(emacsclient -s "$H" -e '(cons (frame-width tt-mirror--frame) (frame-height tt-mirror--frame))')
emacsclient -s "$T" -e '(process-send-string tt-mirror--connection "(:size nil :cols \"x\" :lines 5)\n(:size nil :cols 999999999 :lines 999999999)\n")' >/dev/null
send '?X' 0.5
check "bad sizes are ignored and a later key runs" "(\"WX\" $OLD_SIZE)" \
  "$(emacsclient -s "$H" -e '(list (with-current-buffer "bad-input" (buffer-string)) (cons (frame-width tt-mirror--frame) (frame-height tt-mirror--frame)))')"
CLIENT_ID=$(emacsclient -s "$T" -e 'tt-mirror--client-id' | tr -d '"')
emacsclient -s "$H" -e "(let ((proc (seq-find (lambda (p) (equal (process-get p 'tt-mirror-client-id) \"$CLIENT_ID\")) tt-mirror--clients))) (process-put proc 'tt-mirror-client-id \"viewer-test\"))" >/dev/null
emacsclient -s "$T" -e '(process-send-string tt-mirror--connection "(:size nil :cols 51 :lines 13)\n")' >/dev/null; sleep 0.4
check "a viewer cannot resize the host frame" "$OLD_SIZE" \
  "$(emacsclient -s "$H" -e '(cons (frame-width tt-mirror--frame) (frame-height tt-mirror--frame))')"
emacsclient -s "$H" -e "(let ((proc (seq-find (lambda (p) (equal (process-get p 'tt-mirror-client-id) \"viewer-test\")) tt-mirror--clients))) (process-put proc 'tt-mirror-client-id \"$CLIENT_ID\"))" >/dev/null
emacsclient -s "$T" -e '(process-send-string tt-mirror--connection "(:key 85)\n")' >/dev/null; sleep 0.4
check "an old unnumbered key is ignored" '"WX"' "$(hostbuf bad-input)"

check "wide characters always make wrapping progress" 't' \
  "$(timeout 2 emacs -Q --batch -l "$HERE/tt-mirror.el" --eval '(princ (let ((wide (tt-mirror--wrap "日本語" 2)) (one (tt-mirror--wrap "abc" 1))) (and (equal (apply (function concat) (mapcar (function car) wide)) "日本語") (seq-every-p (lambda (r) (<= (string-width (car r)) 2)) wide) (equal (mapcar (function car) one) (list "a" "b" "c")) (condition-case nil (progn (tt-mirror--wrap "x" 0) nil) (error t)))))' 2>/dev/null || echo timed-out)"

check "terminal filter recovers after a malformed line" 't' \
  "$(emacsclient -s "$T" -e '(condition-case nil (let ((snap tt-mirror-last-snapshot)) (with-current-buffer "*tt-mirror*" (let ((inhibit-read-only t)) (erase-buffer) (setq tt-mirror--shown nil))) (tt-mirror--filter tt-mirror--connection (concat "(:seq\n" (prin1-to-string snap) "\n")) (and (equal tt-mirror-last-snapshot snap) (> (with-current-buffer "*tt-mirror*" (buffer-size)) 0))) (error nil))')"

# Exercise tick containment synchronously: one message per failure streak,
# recovery resets the count, and the configured limit cancels the timer.
check "tick failures are contained, reset, and stop mirroring" '(2 1 0 nil t)' \
  "$(emacsclient -s "$H" -e '(let* ((start (with-current-buffer "*Messages*" (point-max))) first-count first-logs reset reset-reported stopped) (cancel-timer tt-mirror--timer) (setq tt-mirror--timer (run-at-time 60 60 (function ignore)) tt-mirror-tick-error-limit 3 tt-mirror--tick-errors 0) (cl-letf (((symbol-function (quote tt-mirror-snapshot)) (lambda (_) (error "tick-boom")))) (dotimes (_ 2) (condition-case nil (tt-mirror--tick) (error nil)))) (setq first-count tt-mirror--tick-errors first-logs (with-current-buffer "*Messages*" (how-many "tt-mirror: tick failed" start (point-max)))) (tt-mirror--tick) (setq reset tt-mirror--tick-errors reset-reported tt-mirror--tick-error-reported) (cl-letf (((symbol-function (quote tt-mirror-snapshot)) (lambda (_) (error "tick-boom"))) ((symbol-function (quote tt-mirror-stop)) (lambda () (setq stopped t)))) (dotimes (_ 3) (condition-case nil (tt-mirror--tick) (error nil)))) (setq tt-mirror-tick-error-limit 20 tt-mirror--tick-errors 0 tt-mirror--tick-error-reported nil tt-mirror--timer (run-at-time 0 tt-mirror-interval (function tt-mirror--tick))) (list first-count first-logs reset reset-reported stopped))')"

send '?\C-x ?b ?n ?o ?t ?e ?s (quote return)' 0.6
send '?h ?e ?l ?l ?o ?\s ?w ?o ?r ?l ?d'
check "typing lands in the host buffer"      '"hello world"'          "$(hostbuf notes)"
check "and the mirror shows it"              'yes' "$(case "$(mirror)" in *'hello world'*) echo yes;; *) echo no;; esac)"

send '?\C-a ?\M-x' 0.6
check "M-x prompt appears in the mirror"     'yes' "$(case "$(mirror)" in *'M-x '*) echo yes;; *) echo no;; esac)"
send '?u ?p ?c' 0.6
check "cursor follows into the minibuffer"   '"M-x upc"' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (tt-mirror--cursor-pos)) (buffer-substring-no-properties (line-beginning-position) (point))))')"
send '?a ?s ?e ?- ?w ?o ?r ?d (quote return)' 0.6
check "M-x upcase-word runs on the host"     '"HELLO world"'          "$(hostbuf notes)"

send '(quote end) (aref (kbd "H-a") 0) (aref (kbd "s-a") 0) (quote C-up)'
check "Hyper, Super and C-<up> arrive"       '"HELLO world[hyper][super][C-up]"' "$(hostbuf notes)"

send '(quote left) (quote left) ?X ?é'
check "arrows, capitals and non-ASCII"       '"HELLO world[hyper][super][C-uXép]"' "$(hostbuf notes)"

send '?\C-x' 2; send '?\C-w' 0.6
check "C-x, 2 s pause, C-w: prefix waits"  'yes' "$(case "$(mirror)" in *'Write file'*) echo yes;; *) echo no;; esac)"
send '?\C-g' 0.4

send '?\C-x' 0.5
check "a paused prefix disables self-insert echo" 'nil' \
  "$(emacsclient -s "$T" -e '(plist-get tt-mirror-last-snapshot :self-insert)')"
(emacsclient -s "$H" -e '(sleep-for 1.2)' >/dev/null &) ; sleep 0.2
check "the key completing a prefix is not predicted" 'nil' \
  "$(emacsclient -s "$T" -e '(progn (tt-mirror-send-event ?b) (with-current-buffer "*tt-mirror*" (text-property-any (point-min) (point-max) (quote tt-mirror-prediction) t)))')"
sleep 1.3; send '?\C-g' 0.4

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
check "cursor on the second row, after the x" '2' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (tt-mirror--cursor-pos)) (line-number-at-pos)))')"

check "point stays at column 0 (no sideways scroll)" '0' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (current-column))')"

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
check "cursor in the right window, after b"  "$((RL + 9))" "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (tt-mirror--cursor-pos)) (current-column)))')"
emacsclient -s "$T" -e '(dolist (e (append (make-string 40 ?y) nil)) (tt-mirror-send-event e))' >/dev/null; sleep 0.8
check "narrow window: cut line ends in \$"   'yes' "$(case "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (save-excursion (goto-char (point-min)) (buffer-substring-no-properties (point) (line-end-position))))')" in *'y$"') echo yes;; *) echo no;; esac)"
send '?\C-x ?1' 0.4

# Latency.  The host sends a snapshot right after each command, not on its
# poll; slow the poll to 5 s and the key must still come back at once.
emacsclient -s "$H" -e '(progn (cancel-timer tt-mirror--timer) (setq tt-mirror--timer (run-at-time 5 5 (function tt-mirror--tick))))' >/dev/null
send '?\C-x ?b ?f ?a ?s ?t (quote return)' 0.5
send '?z' 0.3
check "snapshot pushed after a command, not polled" 't' "$(emacsclient -s "$T" -e '(= (plist-get tt-mirror-last-snapshot :acked) tt-mirror--sent)')"
# phoneclient can write a burst while Emacs is busy, but :acked means the
# commands ran, not merely that their bytes reached the pty master.
BURST_BASE=$(emacsclient -s "$T" -e 'tt-mirror--sent')
(emacsclient -s "$H" -e '(sleep-for 1.2)' >/dev/null &) ; sleep 0.2
emacsclient -s "$T" -e '(dolist (e (string-to-list "ABC")) (tt-mirror-send-event e))' >/dev/null; sleep 0.3
check "a written burst is not acked while Emacs is busy" "$BURST_BASE" \
  "$(emacsclient -s "$T" -e '(plist-get tt-mirror-last-snapshot :acked)')"
sleep 1.2
check "the burst is acked after all commands run" "$(emacsclient -s "$T" -e 'tt-mirror--sent')" \
  "$(emacsclient -s "$T" -e '(plist-get tt-mirror-last-snapshot :acked)')"
# One phoneclient item may contain a complete minibuffer command.  The last
# post-command hook can still observe queued bytes; the idle tick must advance
# that item's ack even though this-command-keys still names the completed RET.
emacsclient -s "$T" -e '(let ((events (append (kbd "C-x b") (string-to-list "*tt-ack-idle*") (list (quote return))))) (tt-mirror--submit-bytes (apply (function concat) (mapcar (function tt-mirror-encode) events)) nil))' >/dev/null
sleep 0.5
check "an atomic minibuffer command switches buffers" '"*tt-ack-idle*"' \
  "$(emacsclient -s "$H" -e '(buffer-name (window-buffer (frame-selected-window tt-mirror--frame)))')"
check "an idle tick acknowledges the completed atomic command" "$(emacsclient -s "$T" -e 'tt-mirror--sent')" \
  "$(emacsclient -s "$T" -e '(plist-get tt-mirror-last-snapshot :acked)')"
send '?\C-x ?b ?f ?a ?s ?t (quote return)' 0.4
send '(quote backspace) (quote backspace) (quote backspace)' 0.4
# Local echo: a printable key shows before the host has answered (one eval,
# so no host output can arrive in between), marked as a guess ...
check "printable key echoed before the host answers" '(81 t)' "$(emacsclient -s "$T" -e '(progn (tt-mirror-send-event ?Q) (with-current-buffer "*tt-mirror*" (save-excursion (goto-char (tt-mirror--cursor-pos)) (list (char-before) (get-text-property (1- (point)) (quote tt-mirror-prediction))))))')"
sleep 0.4
# ... and the host's answer replaces the guess.
check "the guess is replaced by the host's text"  '("zQ" nil)' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (list (save-excursion (goto-char (point-min)) (buffer-substring-no-properties (point) (+ (point) 2))) (text-property-any (point-min) (point-max) (quote tt-mirror-prediction) t)))')"
# The guess is plain text while the host answers in its usual time, and
# underlined only once it is late: hold the host up for 1.5 s.
(emacsclient -s "$H" -e '(sleep-for 1.5)' >/dev/null &) ; sleep 0.2
check "a guess starts plain"                       'nil' "$(emacsclient -s "$T" -e '(progn (tt-mirror-send-event ?R) (with-current-buffer "*tt-mirror*" (save-excursion (goto-char (tt-mirror--cursor-pos)) (get-text-property (1- (point)) (quote face)))))')"
sleep 0.7
check "and is underlined when the host is late"    'tt-mirror-prediction' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (get-text-property (text-property-any (point-min) (point-max) (quote tt-mirror-prediction) t) (quote face)))')"
sleep 1.2
check "until the host's text replaces it"          'nil' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (text-property-any (point-min) (point-max) (quote tt-mirror-prediction) t))')"
send '(quote backspace)' 0.4
# DEL and common motion are predicted only when their current host bindings
# resolve to the advertised primitive.  Hold the host so the combined local
# edit is observable before any confirming snapshot can arrive.
send '?\C-x ?b ?p ?r ?e ?d ?i ?c ?t ?- ?e ?d ?i ?t (quote return) ?a ?b ?c ?d' 0.5
check "host advertises safe delete and motion bindings" 't' \
  "$(emacsclient -s "$T" -e '(let ((keys (plist-get tt-mirror-last-snapshot :predict-keys))) (and (eq (cdr (assq 127 keys)) (quote :backward-delete)) (eq (cdr (assq (quote left) keys)) (quote :backward-char)) (eq (cdr (assq ?\C-a keys)) (quote :beginning-of-line)) t))')"
(emacsclient -s "$H" -e '(sleep-for 1.5)' >/dev/null &) ; sleep 0.2
check "delete, motion and insert compose before the host answers" '("abXc" 4)' \
  "$(emacsclient -s "$T" -e '(progn (dolist (e (list (quote backspace) (quote left) ?X)) (tt-mirror-send-event e)) (with-current-buffer "*tt-mirror*" (list (string-trim-right (buffer-substring-no-properties (point-min) (line-end-position))) (tt-mirror--cursor-pos))))')"
sleep 1.6
check "the host confirmation replaces the editing predictions" '("abXc" nil)' \
  "$(emacsclient -s "$T" -e '(list (with-current-buffer "*tt-mirror*" (string-trim-right (buffer-substring-no-properties (point-min) (line-end-position)))) tt-mirror--predictions)')"
# Box drawing the terminal's font lacks is drawn in ASCII, as a tty would.
check "undisplayable box drawing shown as ASCII"   '([45] [124] [43] [35] nil)' "$(emacsclient -s "$T" -e '(let ((tb (cl-letf (((symbol-function (quote char-displayable-p)) (lambda (c) (eq c ?a)))) (tt-mirror--fallback-table)))) (list (aref tb ?─) (aref tb ?│) (aref tb ?┌) (aref tb ?█) (aref tb ?a)))')"
# No guess after a key whose effect is unknown until the host answers ...
check "no echo while a prefix key is unanswered"  'nil' "$(emacsclient -s "$T" -e '(progn (tt-mirror-send-event ?\C-x) (tt-mirror-send-event ?Q) (with-current-buffer "*tt-mirror*" (text-property-any (point-min) (point-max) (quote tt-mirror-prediction) t)))')"
send '?\C-g' 0.4
# ... or where the key would not insert itself.
send '?\C-x ?b ?* ?M ?e ?s ?s ?a ?g ?e ?s ?* (quote return)' 0.5
check "no echo in a read-only buffer"             'nil' "$(emacsclient -s "$T" -e '(progn (tt-mirror-send-event ?a) (with-current-buffer "*tt-mirror*" (text-property-any (point-min) (point-max) (quote tt-mirror-prediction) t)))')"
send '?\C-x ?b ?f ?a ?s ?t (quote return)' 0.5
# Only changed lines are redrawn: a marker on the bottom line survives a
# keystroke (erasing the buffer would send it to the start).
emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (setq ttr-m (copy-marker (save-excursion (goto-char (point-max)) (line-beginning-position)))))' >/dev/null
send '?w' 0.4
check "unchanged lines are left alone"            't' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (= ttr-m (save-excursion (goto-char (point-max)) (line-beginning-position))))')"
emacsclient -s "$T" -e '(tt-mirror-ping 2)' >/dev/null; sleep 2.5
check "ping measures round trips"                 '2' "$(emacsclient -s "$T" -e '(length tt-mirror--pings)')"
emacsclient -s "$H" -e '(progn (cancel-timer tt-mirror--timer) (setq tt-mirror--timer (run-at-time 0 tt-mirror-interval (function tt-mirror--tick))))' >/dev/null

# Another authenticated client must not reset this terminal's key/ack state.
emacsclient -s "$H" -e "(progn (setq ttr-second (open-network-stream \"second-terminal\" nil \"localhost\" $PORT)) (set-process-filter ttr-second (lambda (_ _))) (process-send-string ttr-second (format \"(:hello %S)\\n\" tt-mirror--token)))" >/dev/null; sleep 0.5
(emacsclient -s "$H" -e '(sleep-for 1.2)' >/dev/null &) ; sleep 0.2
check "a second client does not stop first-client echo" 't' \
  "$(emacsclient -s "$T" -e '(progn (tt-mirror-send-event ?S) (with-current-buffer "*tt-mirror*" (and (text-property-any (point-min) (point-max) (quote tt-mirror-prediction) t) t)))')"
sleep 1.3; emacsclient -s "$H" -e '(when (process-live-p ttr-second) (delete-process ttr-second))' >/dev/null
send '(quote backspace)' 0.4

# A real wheel event contains an unreadable window object.  It must not be
# written or counted, and therefore must not suppress the next prediction.
check "an unreadable wheel event is dropped" '(t t nil)' \
  "$(emacsclient -s "$T" -e '(let ((sent tt-mirror--sent) (hold tt-mirror--hold) wrote) (cl-letf (((symbol-function (quote process-send-string)) (lambda (_ s) (setq wrote s)))) (let ((last-command-event (list (quote wheel-up) (list (selected-window) 1 (cons 0 0) 0)))) (tt-mirror-type))) (list (= sent tt-mirror--sent) (= hold tt-mirror--hold) wrote))')"
(emacsclient -s "$H" -e '(sleep-for 1.2)' >/dev/null &) ; sleep 0.2
check "echo still works after the dropped wheel" 't' \
  "$(emacsclient -s "$T" -e '(progn (tt-mirror-send-event ?Q) (with-current-buffer "*tt-mirror*" (and (text-property-any (point-min) (point-max) (quote tt-mirror-prediction) t) t)))')"
sleep 1.3; send '(quote backspace)' 0.4

# A second terminal on the host (Joe's desk) must not change the mirrored
# frame.  The desk opens a three-line prompt; snapshots taken meanwhile used
# to drag it into the mirrored frame, whose minibuffer grew and pushed its
# mode line up.  And the desk's "Quit" is the desk's, not the phone's.
D=ttr-desk-$$
emacsclient -s "$H" -e '(setq resize-mini-windows (quote grow-only))' >/dev/null
tmux new-session -d -s "$D" -x 80 -y 20 "TERM=xterm-256color emacsclient -s $H -t"; sleep 1.2
tmux send-keys -t "$D" M-: ; sleep 0.3; tmux send-keys -t "$D" -l '(read-string "one\ntwo\nthree: ")'; tmux send-keys -t "$D" Enter; sleep 0.8
check "desk prompt is open on the desk"            'yes' "$(case "$(tmux capture-pane -p -t "$D")" in *'three:'*) echo yes;; *) echo no;; esac)"
check "mirrored minibuffer stays one line"         '1' "$(emacsclient -s "$H" -e '(window-height (minibuffer-window tt-mirror--frame))')"
tmux send-keys -t "$D" C-g
for _ in $(seq 1 20); do
  [ "$(emacsclient -s "$H" -e '(and (active-minibuffer-window) t)')" = nil ] && break
  sleep 0.1
done
check "the desk's Quit does not reach the mirror"  'nil' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (and (string-match-p "Quit" (buffer-string)) t))')"
tmux kill-session -t "$D" 2>/dev/null; sleep 0.3
FIRST_SENT=$(emacsclient -s "$T" -e 'tt-mirror--sent')
check "first client's direct-input ack stays exact" "(t $FIRST_SENT)" \
  "$(emacsclient -s "$H" -e '(let ((c (car tt-mirror--clients))) (list (and (process-get c (quote tt-mirror-client-id)) t) (process-get c (quote tt-mirror-key-acked))))')"

# The host's bottom line in the terminal's own minibuffer window: one
# minibuffer line on screen, not the mirrored one plus the local one.
emacsclient -s "$T" -e '(progn (setq tt-mirror-own-minibuffer t) (tt-mirror-render tt-mirror-last-snapshot))' >/dev/null
send '?\M-x ?u ?p ?c' 0.6
check "numbered M-x keys are acked from phoneclient" "$((FIRST_SENT + 4))" "$(emacsclient -s "$H" -e '(process-get (car tt-mirror--clients) (quote tt-mirror-key-acked))')"
check "host is reading the mirrored M-x prompt" 't' "$(emacsclient -s "$H" -e '(and (active-minibuffer-window) (eq (window-frame (active-minibuffer-window)) tt-mirror--frame) t)')"
check "an active minibuffer advertises only its editable input" '(minibuffer "upc" 3)' \
  "$(emacsclient -s "$T" -e '(let ((r (plist-get tt-mirror-last-snapshot :input-region))) (list (plist-get r :kind) (plist-get r :text) (plist-get r :point)))')"
check "host minibuffer shown in the local one"      '"M-x upc"' "$(emacsclient -s "$T" -e '(with-current-buffer " *tt-mirror-mini*" (buffer-substring-no-properties (point-min) (point-max)))')"
check "and that window shows it"                    't' "$(emacsclient -s "$T" -e '(eq (window-buffer (minibuffer-window)) (get-buffer " *tt-mirror-mini*"))')"
check "mirror keeps only the host's windows"        "$(emacsclient -s "$H" -e '(window-total-height (frame-root-window tt-mirror--frame))')" "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (1+ (cl-count ?\n (buffer-string))))')"
check "cursor drawn after upc, none in the mirror"  '(8 nil)' "$(emacsclient -s "$T" -e '(list (with-current-buffer " *tt-mirror-mini*" (tt-mirror--cursor-pos)) (with-current-buffer "*tt-mirror*" (tt-mirror--cursor-pos)))')"
check "a guess typed there lands there"             '"M-x upcQ"' "$(emacsclient -s "$T" -e '(progn (tt-mirror-send-event ?Q) (with-current-buffer " *tt-mirror-mini*" (buffer-substring-no-properties (point-min) (point-max))))')"
sleep 0.4
# Completion packages put their candidate rows in minibuffer overlay affixes,
# not in the minibuffer's buffer text.  Both directions, their faces and the
# cursor boundary before an after-string must survive the snapshot.
emacsclient -s "$H" -e '(let ((mini (minibuffer-window tt-mirror--frame))) (with-current-buffer (window-buffer mini) (setq-local ttr-mini-before (make-overlay (point-min) (point-min)) ttr-mini-after (make-overlay (point-min) (point-max))) (overlay-put ttr-mini-before (quote before-string) (propertize "candidate-a\ncandidate-b\n" (quote face) (quote bold))) (overlay-put ttr-mini-after (quote after-string) "\ncompletion-footer")) (with-selected-frame tt-mirror--frame (redisplay t)) (tt-mirror--tick))' >/dev/null; sleep 0.6
check "minibuffer overlay affixes and faces enter the snapshot" '(t t bold)' \
  "$(emacsclient -s "$T" -e '(let* ((text (plist-get tt-mirror-last-snapshot :minibuffer)) (a (string-match "candidate-a" text))) (list (and a t) (and (string-match-p "completion-footer" text) t) (and a (plist-get (get-text-property a (quote face) text) :weight))))')"
check "minibuffer cursor stays before an overlay after-string" 't' \
  "$(emacsclient -s "$T" -e '(let ((text (plist-get tt-mirror-last-snapshot :minibuffer)) (pt (plist-get tt-mirror-last-snapshot :minibuffer-point))) (= pt (string-match "\ncompletion-footer" text)))')"
check "multiline completion candidates are drawn on terminal rows" 't' \
  "$(emacsclient -s "$T" -e '(pcase-let ((`(,lines . ,_) (tt-mirror--lines tt-mirror-last-snapshot))) (and (seq-some (lambda (line) (string-match-p "candidate-a" line)) lines) (seq-some (lambda (line) (string-match-p "candidate-b" line)) lines) t))')"
emacsclient -s "$H" -e '(with-current-buffer (window-buffer (minibuffer-window tt-mirror--frame)) (delete-overlay ttr-mini-before) (delete-overlay ttr-mini-after))' >/dev/null; sleep 0.4
send '?\C-g' 0.6
# A long message wraps on the host and its minibuffer window grows.  When the
# terminal lends its own minibuffer window to the host, every echo row belongs
# there: none may leak into the bottom of *tt-mirror*.
emacsclient -s "$H" -e '(progn (setq resize-mini-windows (quote grow-only)) (run-at-time 0.1 nil (lambda () (message "Evidence emacs-0b4622598514222c4494fb2b58e267d6 queued for durable retry (substrate busy, attempt 3 of 10)"))))' >/dev/null; sleep 1
HM=$(emacsclient -s "$H" -e '(window-height (minibuffer-window tt-mirror--frame))')
check "long message: host minibuffer grew"          'yes' "$([ "$HM" -gt 1 ] && echo yes || echo no)"
check "host echo rows do not leak into mirror"      'nil' "$(emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (and (string-match-p "Evidence" (buffer-string)) t))')"
check "visible host message stays in local mini"    't' "$(emacsclient -s "$T" -e '(with-current-buffer " *tt-mirror-mini*" (and (string-match-p "Evidence" (buffer-string)) (= (1+ (cl-count ?\n (buffer-string))) (plist-get tt-mirror-last-snapshot :mini-rows)) t))')"
check "mirror plus local mini = host frame height"  "$(emacsclient -s "$H" -e '(frame-height tt-mirror--frame)')" "$(emacsclient -s "$T" -e '(+ (with-current-buffer "*tt-mirror*" (1+ (cl-count ?\n (buffer-string)))) (with-current-buffer " *tt-mirror-mini*" (1+ (cl-count ?\n (buffer-string)))))')"
emacsclient -s "$T" -e '(progn (tt-mirror-quit) (setq tt-mirror-own-minibuffer nil))' >/dev/null
check "quitting gives the minibuffer window back"   '" *Minibuf-0*"' "$(emacsclient -s "$T" -e '(buffer-name (window-buffer (minibuffer-window)))')"
emacsclient -s "$T" -e "(tt-mirror-connect \"localhost\" $PORT)" >/dev/null; sleep 0.8

# Staying connected: a terminal started with `tt-mirror-start' (no tunnel)
# reconnects after the host drops it, and typing works again.
emacsclient -s "$T" -e "(progn (tt-mirror-quit) (setq tt-mirror-native-frame-enabled nil tt-mirror-ssh-host nil) (switch-to-buffer \"before\") (tt-mirror-start $PORT))" >/dev/null; sleep 1
emacsclient -s "$H" -e '(dolist (c tt-mirror--clients) (delete-process c))' >/dev/null; sleep 3.5
check "reconnects after the host drops it"   '1' "$(emacsclient -s "$H" -e '(length (seq-filter (function process-live-p) tt-mirror--clients))')"
send '?\C-x ?b ?n ?o ?t ?e ?s (quote return) (quote end) ?!' 0.8
check "typing works after reconnecting"      'yes' "$(case "$(hostbuf notes)" in *'!"') echo yes;; *) echo no;; esac)"

# Model the acknowledgement-loss edge precisely: the helper has already
# written r, but the terminal retains its numbered bytes as though the ack was
# lost with the socket.  Reconnect must reuse the logical client id, replay the
# same number without a second r, then accept the next numbered y.
emacsclient -s "$H" -e '(with-selected-frame tt-mirror--frame (switch-to-buffer "*scratch*") (erase-buffer))' >/dev/null
send '?r' 0.8
REPLAY_N=$(emacsclient -s "$T" -e 'tt-mirror--sent')
REPLAY_ID=$(emacsclient -s "$T" -e 'tt-mirror--client-id')
emacsclient -s "$T" -e '(setq tt-mirror--inflight-items (list (list :n tt-mirror--sent :bytes (tt-mirror-encode ?r) :event ?r)))' >/dev/null
emacsclient -s "$T" -e '(delete-process tt-mirror--input-connection)' >/dev/null
sleep 3.5
send '?y' 0.8
check "unacknowledged replay types exactly once after reconnect" '"ry"' \
  "$(hostbuf '*scratch*')"
check "reconnect preserves identity, numbering, and clears the acked item" \
  "($REPLAY_ID $((REPLAY_N + 1)) 0)" \
  "$(emacsclient -s "$T" -e '(list tt-mirror--client-id tt-mirror--sent (length tt-mirror--inflight-items))')"

# A client that authenticates and then never reads must neither fill the
# host's socket buffer nor linger.  Give it a tiny receive buffer, make a
# large frame change rapidly, and keep the check bounded so a regression
# fails instead of hanging this suite.
TOKEN=$(emacsclient -s "$H" -e 'tt-mirror--token' | tr -d '"')
python3 -c 'import socket,sys,time
s=socket.socket(); s.setsockopt(socket.SOL_SOCKET,socket.SO_RCVBUF,1024)
s.connect(("127.0.0.1",int(sys.argv[1])))
s.sendall(("(:hello \"%s\")\n" % sys.argv[2]).encode())
time.sleep(20)' "$PORT" "$TOKEN" &
SLOW_PID=$!
emacsclient -s "$H" -e '(progn
  (setq tt-mirror-client-timeout 1 tt-mirror-heartbeat-interval 0.2)
  (tt-mirror--resize 250 80)
  (with-current-buffer (get-buffer-create "slow-flood")
    (erase-buffer)
    (dotimes (_ 80) (insert (make-string 248 ?x) "\n")))
  (with-selected-frame tt-mirror--frame
    (switch-to-buffer "slow-flood")
    (goto-char (point-max)))
  (setq ttr-flood-timer
        (run-at-time 0 0.01 (lambda ()
          (with-current-buffer "slow-flood"
            (save-excursion (goto-char (point-min))
              (let ((c (char-after)))
                (delete-char 1) (insert (if (eq c ?x) "y" "x")))))))))' >/dev/null
sleep 2
send '?\C-x ?b ?s ?l ?o ?w ?- ?c ?h ?e ?c ?k (quote return) ?Z' 0.8
check "a stalled reader does not block healthy keys" '"Z"' \
  "$(timeout 3 emacsclient -s "$H" -e '(with-current-buffer "slow-check" (buffer-string))' || echo timed-out)"
check "the stalled reader is dropped" '1' \
  "$(timeout 3 emacsclient -s "$H" -e '(length (seq-filter (function process-live-p) tt-mirror--clients))' || echo timed-out)"
kill "$SLOW_PID" >/dev/null 2>&1; wait "$SLOW_PID" 2>/dev/null; SLOW_PID=
emacsclient -s "$H" -e '(progn
  (cancel-timer ttr-flood-timer)
  (setq tt-mirror-client-timeout 5 tt-mirror-heartbeat-interval 1)
  (tt-mirror--resize 50 12))' >/dev/null
sleep 1.5
check "a healthy terminal survives an idle timeout" '1' \
  "$(emacsclient -s "$H" -e '(length (seq-filter (function process-live-p) tt-mirror--clients))')"

# A phone command may intentionally select a different frame.  With no
# after-command buffer resync, that desk buffer must not be copied into the
# mirror window.
DESK=ttr-switch-desk-$$
tmux new-session -d -s "$DESK" -x 50 -y 12 "TERM=xterm-256color emacsclient -s $H -t"; sleep 1
emacsclient -s "$H" -e '(setq ttr-desk-frame (seq-find (lambda (f) (and (frame-live-p f) (not (eq f tt-mirror--frame)) (not (eq f terminal-frame)))) (frame-list)))' >/dev/null
tmux send-keys -t "$DESK" C-g; sleep 0.2
MIRROR_BUFFER=$(emacsclient -s "$H" -e '(buffer-name (window-buffer (frame-selected-window tt-mirror--frame)))')
send '?\C-x ?5 ?o' 0.5
check "phone frame switch does not replace the mirror window buffer" "$MIRROR_BUFFER" \
  "$(emacsclient -s "$H" -e '(buffer-name (window-buffer (frame-selected-window tt-mirror--frame)))')"
tmux kill-session -t "$DESK" 2>/dev/null; DESK=; sleep 0.3
emacsclient -s "$H" -e '(select-frame tt-mirror--frame)' >/dev/null

# Disconnected: input mode keeps the key until the paired reconnect.
emacsclient -s "$T" -e '(delete-process tt-mirror--connection)' >/dev/null
check "a key during reconnect is queued"           '(1 t)' "$(emacsclient -s "$T" -e '(progn (tt-mirror-send-event ?x) (list (length tt-mirror--queued-events) (with-current-buffer "*Messages*" (and (string-match-p "tt-mirror: connecting…" (buffer-string)) t))))')"
sleep 3
check "and it reconnects and flushes"              '(t 0)' "$(emacsclient -s "$T" -e '(list (and (process-live-p tt-mirror--connection) t) (length tt-mirror--queued-events))')"
check "mirror tty is an ordinary emacsclient-owned frame" '(t nil)' \
  "$(emacsclient -s "$H" -e '(list (processp (frame-parameter tt-mirror--frame (quote client))) (advice-member-p (quote tt-mirror--kill-terminal) (quote save-buffers-kill-terminal)))')"

# C-x C-c, followed by y in case the old kill-emacs process prompt appears,
# must stop the mirror but not this host daemon.  Bound every host probe so a
# killed or wedged daemon fails instead of hanging the suite.
emacsclient -s "$T" -e '(with-current-buffer "*tt-mirror*" (tt-mirror-input-mode 1))' >/dev/null
CLEAN_SOCKET=$(emacsclient -s "$H" -e '(and (boundp (quote tt-mirror--phoneclient-socket)) tt-mirror--phoneclient-socket)' 2>/dev/null | tr -d '"')
CLEAN_TOKEN=$(emacsclient -s "$H" -e 'tt-mirror--token-file' | tr -d '"')
send '?\C-x ?\C-c ?y' 1.5
check "C-x C-c leaves the host daemon alive"      'alive' "$(timeout 3 emacsclient -s "$H" -e '(emacs-pid)' >/dev/null 2>&1 && echo alive || echo dead)"
check "host stopped serving"                       'nil' "$(timeout 3 emacsclient -s "$H" -e 'tt-mirror--server' || echo dead)"
check "host minor mode is off after its resources stop" 'nil' "$(emacsclient -s "$H" -e 'tt-mirror-host-mode')"
check "client-frame close needs no kill-terminal advice" 'nil' "$(emacsclient -s "$H" -e '(advice-member-p (quote tt-mirror--kill-terminal) (quote save-buffers-kill-terminal))')"
check "suspend advice is removed on stop"         '(nil nil)' "$(emacsclient -s "$H" -e '(list (advice-member-p (function tt-mirror--suspend) (quote suspend-frame)) (and (fboundp (quote suspend-tty)) (advice-member-p (function tt-mirror--suspend) (quote suspend-tty))))')"
check "mirror-terminal mouse decoding is released on stop" 'nil' "$(emacsclient -s "$H" -e 'tt-mirror--mouse-terminal')"
check "browse-url handoff advice is removed on stop" 'nil' "$(emacsclient -s "$H" -e '(advice-member-p (function tt-mirror--browse-url) (quote browse-url))')"
check "terminal detached: no retry, no connection" '(nil nil nil)' "$(emacsclient -s "$T" -e '(list tt-mirror--want (timerp tt-mirror--retry-timer) (process-live-p tt-mirror--connection))')"
check "and the share is off the screen"           '(nil nil "before")' "$(emacsclient -s "$T" -e '(list (get-buffer "*tt-mirror*") (get-buffer " *tt-mirror-mini*") (buffer-name (window-buffer (selected-window))))')"
check "and says why"                               't' "$(emacsclient -s "$T" -e '(with-current-buffer "*Messages*" (and (string-match-p "stopped mirroring" (buffer-substring (max (point-min) (- (point-max) 300)) (point-max))) t))')"
check "host stop removes phoneclient and private files" '(t nil) gone gone' \
  "$(emacsclient -s "$H" -e '(list (boundp (quote tt-mirror--phoneclient)) (and (boundp (quote tt-mirror--phoneclient)) (process-live-p tt-mirror--phoneclient)))' 2>/dev/null) $([ -z "$CLEAN_SOCKET" ] || [ ! -e "$CLEAN_SOCKET" ] && echo gone || echo present) $([ -n "$CLEAN_TOKEN" ] && [ ! -e "$CLEAN_TOKEN" ] && echo gone || echo present)"

# Start the terminal two seconds before its host.  Input mode owns the keys
# immediately, queues them without prediction, and flushes them in order only
# after the first authenticated snapshot marks both channels connected.
Q=ttr-delay-host-$$; V=ttr-delay-term-$$; QPORT=$(free_port)
emacs -Q --daemon="$V" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
emacsclient -s "$V" -e "(progn (setq tt-mirror-native-frame-enabled nil tt-mirror-ssh-host nil) (set-window-buffer (selected-window) (get-buffer-create \"phone-home\")) (with-selected-window (selected-window) (erase-buffer) (tt-mirror-start $QPORT)))" >/dev/null
check "mirror navigation is scoped and starts on the host side" '(t "*tt-mirror*" t tt-mirror-type)' \
  "$(emacsclient -s "$V" -e '(with-selected-window (selected-window) (list tt-mirror-navigation-mode (buffer-name) tt-mirror--buffer-input-mode (lookup-key tt-mirror-input-mode-map [t])))')"
check "window-layout keys are explicitly phone-local" \
  't' \
  "$(emacsclient -s "$V" -e '(equal (mapcar (lambda (key) (lookup-key tt-mirror-input-mode-map (kbd key))) (list "C-x 0" "C-x 1" "C-x 2" "C-x 3")) (list (quote tt-mirror-local-delete-window) (quote tt-mirror-local-delete-other-windows) (quote tt-mirror-local-split-window-below) (quote tt-mirror-local-split-window-right)))')"
check "phone-local C-x 1 removes a companion window without sending a key" \
  '(1 "*tt-mirror*" t)' \
  "$(emacsclient -s "$V" -e '(let* ((mirror (selected-window)) (other (split-window-right)) (sent tt-mirror--sent)) (set-window-buffer other (get-buffer-create "phone-eww-proxy")) (select-window mirror) (tt-mirror-local-delete-other-windows) (list (length (window-list nil (quote no-minibuffer))) (buffer-name (window-buffer (selected-window))) (= sent tt-mirror--sent)))')"
emacsclient -s "$V" -e '(tt-mirror-switch-view)' >/dev/null
check "C-] view switch gives ordinary keys to a phone-local buffer" '("phone-home" nil self-insert-command tt-mirror-switch-view)' \
  "$(emacsclient -s "$V" -e '(with-selected-window (selected-window) (list (buffer-name) tt-mirror--buffer-input-mode (key-binding "a") (key-binding (kbd "C-]"))))')"
emacsclient -s "$V" -e '(with-selected-window (selected-window) (insert "local-only"))' >/dev/null
emacsclient -s "$V" -e '(tt-mirror-switch-view)' >/dev/null
check "the phone-local switch returns to the existing mirror" '("*tt-mirror*" "local-only")' \
  "$(emacsclient -s "$V" -e '(list (buffer-name (window-buffer (selected-window))) (with-current-buffer "phone-home" (buffer-string)))')"
check "C-] keeps its prior minibuffer command" 't' \
  "$(emacsclient -s "$V" -e '(let ((tt-mirror--local-c-bracket-binding (quote ttr-old-c-bracket)) called) (cl-letf (((symbol-function (quote minibufferp)) (lambda (&optional _) t)) ((symbol-function (quote ttr-old-c-bracket)) (lambda () (interactive) (setq called t)))) (tt-mirror-switch-view) called))')"
check "side-by-side switching selects windows without replacing either" '("phone-local" "*tt-mirror*" "phone-local" "*tt-mirror*")' \
  "$(emacsclient -s "$V" -e '(let* ((mirror (selected-window)) (local (split-window-right))) (set-window-buffer local (get-buffer-create "phone-local")) (setq tt-mirror--local-window local) (tt-mirror-switch-view) (let ((first (buffer-name (window-buffer (selected-window)))) (mirror-buffer (buffer-name (window-buffer mirror))) (local-buffer (buffer-name (window-buffer local)))) (tt-mirror-switch-view) (prog1 (list first (buffer-name (window-buffer (selected-window))) local-buffer mirror-buffer) (delete-other-windows)))))')"
emacsclient -s "$V" -e '(let ((tt-mirror-input-queue-limit 3)) (dolist (e (string-to-list "abcd")) (tt-mirror-send-event e)))' >/dev/null
check "keys wait bounded and without local echo while connecting" '("abc" nil t t)' \
  "$(emacsclient -s "$V" -e '(list (concat tt-mirror--queued-events) tt-mirror--predictions (with-current-buffer "*Messages*" (and (string-match-p "tt-mirror: connecting…" (buffer-string)) t)) (with-current-buffer "*Messages*" (and (string-match-p "input queue full; key dropped" (buffer-string)) t)))')"
check "start replaces rather than splits the terminal window" '1' \
  "$(emacsclient -s "$V" -e '(length (window-list nil (quote no-minibuffer)))')"
sleep 2
emacs -Q --daemon="$Q" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
emacsclient -s "$Q" -e "(tt-mirror-host-start $QPORT 50 12)" >/dev/null
wait_frame "$Q" || true
emacsclient -s "$Q" -e '(with-current-buffer "*scratch*" (erase-buffer))' >/dev/null
sleep 3
check "queued connecting keys arrive in order after the first snapshot" '("abc" 0 t)' \
  "($(emacsclient -s "$Q" -e '(with-current-buffer "*scratch*" (buffer-substring-no-properties (point-min) (point-max)))') $(emacsclient -s "$V" -e '(length tt-mirror--queued-events)') $(emacsclient -s "$V" -e '(with-current-buffer "*Messages*" (let ((text (buffer-string))) (and (string-match "tt-mirror: connecting…" text) (string-match "tt-mirror: connected" text (match-end 0)) t)))'))"
emacsclient -s "$V" -e '(tt-mirror-quit)' >/dev/null
check "quit drops queued input and removes navigation" '(nil nil)' "$(emacsclient -s "$V" -e '(list tt-mirror--queued-events tt-mirror-navigation-mode)')"
emacsclient -s "$Q" -e '(kill-emacs)' >/dev/null 2>&1; Q=
emacsclient -s "$V" -e '(kill-emacs)' >/dev/null 2>&1; V=

# Kill a helper in its own mirror so this destructive lifecycle check cannot
# perturb the longstanding relay/P3 sequence above.
K=ttr-helper-host-$$; U=ttr-helper-term-$$; KPORT=$(free_port)
emacs -Q --daemon="$K" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
emacs -Q --daemon="$U" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
emacsclient -s "$K" -e "(tt-mirror-host-start $KPORT 50 12)" >/dev/null
wait_frame "$K" || true
emacsclient -s "$U" -e "(tt-mirror-connect \"localhost\" $KPORT)" >/dev/null; sleep 0.8
HELPER_PID=$(emacsclient -s "$K" -e '(and (boundp (quote tt-mirror--phoneclient)) (process-live-p tt-mirror--phoneclient) (process-id tt-mirror--phoneclient))' 2>/dev/null | tr -dc '0-9')
HELPER_SOCKET=$(emacsclient -s "$K" -e '(and (boundp (quote tt-mirror--phoneclient-socket)) tt-mirror--phoneclient-socket)' 2>/dev/null | tr -d '"')
if [ -n "$HELPER_PID" ]; then kill -KILL "$HELPER_PID"; fi
sleep 1
check "phoneclient death cleanly detaches without killing host" '(alive nil (nil nil) gone)' \
  "($(timeout 3 emacsclient -s "$K" -e '(emacs-pid)' >/dev/null 2>&1 && echo alive || echo dead) $(emacsclient -s "$K" -e '(frame-live-p tt-mirror--frame)') $(emacsclient -s "$U" -e '(list tt-mirror--want (process-live-p tt-mirror--connection))') $([ -n "$HELPER_SOCKET" ] && [ ! -e "$HELPER_SOCKET" ] && echo gone || echo present))"
emacsclient -s "$K" -e '(kill-emacs)' >/dev/null 2>&1; K=
emacsclient -s "$U" -e '(kill-emacs)' >/dev/null 2>&1; U=

# Every startup stage rolls back resources.  Five missing-helper failures and
# a late port-conflict failure exercise both ends of the transaction.
R=ttr-rollback-$$; RPORT=$(free_port)
emacs -Q --daemon="$R" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
ROLLBACK=$(emacsclient -s "$R" -e "(let (errors) (dotimes (_ 5) (push (condition-case e (let ((tt-mirror--phoneclient-program \"/no/such/phoneclient\")) (tt-mirror--host-start-now $RPORT) \"no-error\") (error (error-message-string e))) errors)) (list (length (seq-filter (lambda (s) (string-match-p \"phoneclient executable\" s)) errors)) (seq-count (lambda (p) (string-prefix-p \"tt-mirror-phoneclient\" (process-name p))) (process-list)) (frame-live-p tt-mirror--frame)))")
check "repeated early startup failures roll back and name the step" '(5 0 nil) no-files' \
  "$ROLLBACK $([ -n "$(find "$CACHE" -maxdepth 1 -name "$RPORT.*" -print -quit)" ] && echo files || echo no-files)"
emacsclient -s "$R" -e "(make-network-process :name \"tt-mirror-port-blocker\" :server t :host (quote local) :service $RPORT :family (quote ipv4) :noquery t)" >/dev/null
emacsclient -s "$R" -e "(tt-mirror-host-start $RPORT 40 10)" >/dev/null
for _ in $(seq 1 100); do
  [ "$(emacsclient -s "$R" -e '(process-live-p tt-mirror--phoneclient)' 2>/dev/null)" = nil ] && \
    emacsclient -s "$R" -e '(with-current-buffer "*Messages*" (string-match-p "snapshot port listen" (buffer-string)))' 2>/dev/null | grep -q t && break
  sleep 0.1
done
PORT_FAIL=$(emacsclient -s "$R" -e '(with-current-buffer "*Messages*" (if (string-match-p "snapshot port listen" (buffer-string)) "snapshot port listen" "missing"))')
emacsclient -s "$R" -e '(when-let ((blocker (get-process "tt-mirror-port-blocker"))) (delete-process blocker))' >/dev/null
check "late startup failure rolls back and names the listen step" 'yes nil no-files' \
  "$(case "$PORT_FAIL" in *'snapshot port listen'*) echo yes;; *) echo no;; esac) $(emacsclient -s "$R" -e '(or (process-live-p tt-mirror--phoneclient) (frame-live-p tt-mirror--frame))') $([ -n "$(find "$CACHE" -maxdepth 1 -name "$RPORT.*" -print -quit)" ] && echo files || echo no-files)"
emacsclient -s "$R" -e '(kill-emacs)' >/dev/null 2>&1; R=

# Starting the host from M-: in a terminal frame must not lock that terminal
# (with `emacsclient -t' it did: typing went nowhere until C-g).
L=ttr-lock-$$; LPORT=$(free_port)
emacs -Q --daemon="$L" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
tmux new-session -d -s "$L" -x 80 -y 20 "TERM=xterm-256color emacsclient -s $L -t"
for _ in $(seq 1 50); do tmux capture-pane -p -t "$L" 2>/dev/null | grep -q 'scratch' && break; sleep 0.1; done
tmux send-keys -t "$L" M-:
for _ in $(seq 1 30); do tmux capture-pane -p -t "$L" | grep -q 'Eval:' && break; sleep 0.1; done
tmux send-keys -t "$L" -l "(tt-mirror-host-start $LPORT)"; tmux send-keys -t "$L" Enter
for _ in $(seq 1 50); do [ "$(emacsclient -s "$L" -e '(frame-live-p tt-mirror--frame)' 2>/dev/null)" = t ] && break; sleep 0.1; done
tmux send-keys -t "$L" -l 'still typing'
for _ in $(seq 1 30); do tmux capture-pane -p -t "$L" | grep -q 'still typing' && break; sleep 0.1; done
check "host-start from M-: leaves the terminal usable" 'yes' "$(case "$(tmux capture-pane -p -t "$L")" in *'still typing'*) echo yes;; *) echo no;; esac)"
check "and the host frame is not selected"   'nil' "$(emacsclient -s "$L" -e '(eq (selected-frame) tt-mirror--frame)')"
emacsclient -s "$L" -e '(kill-emacs)' >/dev/null 2>&1
tmux kill-session -t "$L" 2>/dev/null; L=

# Forced redisplay gets its own daemon, so a slow tmux startup cannot consume
# any of its bound or make the two checks fail together.
M=ttr-m1-$$; MPORT=$(free_port)
emacs -Q --daemon="$M" -l "$HERE/tt-mirror.el" >/dev/null 2>&1
emacsclient -s "$M" -e "(tt-mirror-host-start $MPORT 250 80)" >/dev/null
wait_frame "$M" || true
M_PID=$(emacsclient -s "$M" -e '(emacs-pid)' | tr -dc '0-9')
M1=$(timeout 25 emacsclient -s "$M" -e '(with-selected-frame tt-mirror--frame (dotimes (i 60000) (message "%05d %s" i (make-string 240 ?x)) (redisplay t)) (list 59999 t))' 2>/dev/null || echo timed-out)
check "phoneclient drains 60000 forced redisplays" '(59999 t)' "$M1"
check "host answers after forced redisplay" 'alive' "$(timeout 3 emacsclient -s "$M" -e '(emacs-pid)' >/dev/null 2>&1 && echo alive || echo dead)"
if timeout 2 emacsclient -s "$M" -e '(kill-emacs)' >/dev/null 2>&1; then :; else kill -KILL "$M_PID" 2>/dev/null; fi
M=

[ $fail = 0 ] && echo "all passed" || echo "SOME FAILED"
exit $fail
