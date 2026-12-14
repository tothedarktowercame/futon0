;;; tt-mirror.el --- Show one Emacs frame inside another Emacs  -*- lexical-binding: t -*-

;; SPIKE, 2026-12-14 (claude-29, for Joe).  Part of the teletype terminal
;; model (README-teletype.md, "Teletype as a terminal"): one Emacs holds all
;; the state; another Emacs is a terminal onto it.  This file is the OUTPUT
;; half only: a read-only mirror.  Input relay is the next step.
;;
;; Host side (the Emacs with the state, e.g. a daemon on Zone):
;;
;;   (tt-mirror-serve FRAME 7099)
;;
;; Every `tt-mirror-interval' seconds the host takes a snapshot of FRAME: its
;; windows (buffer, visible text with faces, point, mode line) and its
;; minibuffer/echo area.  When the snapshot changed, it is sent to every
;; connected terminal as one line of printed Lisp.
;;
;; Terminal side (e.g. Emacs on a phone, with `ssh -L 7099:localhost:7099 zone'):
;;
;;   (tt-mirror-connect "localhost" 7099)
;;
;; draws the snapshots into the buffer *tt-mirror*.
;;
;; The transport is a plain TCP socket on localhost, reached through ssh.  In
;; the stack, the canonical seam would be the Agency WS; it carries
;; `peripheral_event' frames server -> client only, so a terminal <-> host
;; relay there needs server work.  The snapshot format does not depend on the
;; transport.
;;
;; Known limits of the spike: windows are drawn stacked, not side by side;
;; only the `face' text property travels (overlays such as the region and
;; hl-line do not); faces travel by name, so a face the terminal does not
;; define shows as default text.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defgroup tt-mirror nil
  "Show one Emacs frame inside another Emacs."
  :group 'convenience)

;;;; Host side

(defvar tt-mirror-interval 0.1
  "Seconds between snapshot checks on the host.")

(defvar tt-mirror--server nil "The listening process.")
(defvar tt-mirror--clients nil "Connected terminal processes.")
(defvar tt-mirror--frame nil "The frame being mirrored.")
(defvar tt-mirror--timer nil)
(defvar tt-mirror--last nil "The last snapshot sent (without :seq).")
(defvar tt-mirror--seq 0)

(defun tt-mirror--faces-only (string)
  "Return a copy of STRING keeping only its `face' property."
  (let ((out (substring-no-properties string))
        (pos 0)
        (len (length string)))
    (while (< pos len)
      (let ((next (next-single-property-change pos 'face string len))
            (face (get-text-property pos 'face string)))
        (when face
          (put-text-property pos next 'face face out))
        (setq pos next)))
    out))

(defun tt-mirror--expand-tabs (row start-col)
  "Return ROW with tabs replaced by spaces, as if it began at START-COL.
Faces are kept.  Needed because a window's rows are drawn inside a
wider line on the terminal, where the tab stops would fall elsewhere."
  (if (not (string-search "\t" row))
      row
    (let ((col start-col) (parts nil) (i 0) (len (length row)))
      (while (< i len)
        (let ((c (aref row i)))
          (if (eq c ?\t)
              (let ((n (- tab-width (% col tab-width))))
                (push (propertize (make-string n ?\s)
                                  'face (get-text-property i 'face row))
                      parts)
                (setq col (+ col n)))
            (push (substring row i (1+ i)) parts)
            (setq col (+ col (char-width c)))))
        (setq i (1+ i)))
      (apply #'concat (nreverse parts)))))

(defun tt-mirror--rows (w)
  "Return W's screen rows as a list of strings, and where point is.
The value is (ROWS POINT-ROW POINT-COL), POINT-COL in display columns.
A row that continues on the next one ends in a backslash, as a tty
draws it.  Rows come from `vertical-motion', so they wrap exactly where
the host wraps them."
  (with-current-buffer (window-buffer w)
    (save-excursion
      (let* ((body (window-body-height w))
             (end (or (window-end w t) (point-max)))
             (pt (window-point w))
             rows point-row point-col)
        (goto-char (window-start w))
        (while (and (< (length rows) body) (<= (point) end)
                    (not (and rows (eobp))))
          (let* ((b (point))
                 (start-col (current-column))
                 (moved (vertical-motion 1 w))
                 (e (point))
                 (eol (and (> e b) (eq (char-before e) ?\n)))
                 (text-end (if eol (1- e) e))
                 (row (tt-mirror--expand-tabs
                       (tt-mirror--faces-only (buffer-substring b text-end))
                       start-col)))
            (when (and (null point-row) (<= b pt)
                       (or (< pt e) (= moved 0) (and (= pt e) (eobp))))
              (setq point-row (length rows)
                    point-col (- (save-excursion (goto-char pt) (current-column))
                                 start-col)))
            (push (if (or eol (= moved 0) (= e b)) row (concat row "\\")) rows)
            (when (or (= moved 0) (= e b)) (goto-char (1+ end)))))
        (list (nreverse rows) point-row point-col)))))

(defun tt-mirror--window (w)
  "Snapshot of window W."
  (pcase-let ((`(,rows ,prow ,pcol) (tt-mirror--rows w)))
    (list :buffer (buffer-name (window-buffer w))
          :edges (window-edges w)
          ;; Long lines are cut, not wrapped: by `truncate-lines', or
          ;; because the window is narrow (`truncate-partial-width-windows').
          :truncate (with-current-buffer (window-buffer w)
                      (or truncate-lines (truncated-partial-width-window-p w)))
          :rows rows
          :point-row prow
          :point-col pcol
          :mode-line (with-current-buffer (window-buffer w)
                       (tt-mirror--faces-only
                        (format-mode-line mode-line-format nil w))))))

(defun tt-mirror-snapshot (frame)
  "Return a snapshot of FRAME as a plist."
  (let* ((mini (minibuffer-window frame))
         (selected (frame-selected-window frame))
         (windows (sort (window-list frame 'no-minibuf)
                        (lambda (a b)
                          (let ((ea (window-edges a)) (eb (window-edges b)))
                            (or (< (nth 1 ea) (nth 1 eb))
                                (and (= (nth 1 ea) (nth 1 eb))
                                     (< (nth 0 ea) (nth 0 eb)))))))))
    (list :size (cons (frame-width frame) (frame-height frame))
          :windows (mapcar (lambda (w)
                             (append (tt-mirror--window w)
                                     (list :selected (eq w selected))))
                           windows)
          :minibuffer (with-current-buffer (window-buffer mini)
                        (tt-mirror--faces-only (buffer-string)))
          :minibuffer-active (minibuffer-window-active-p mini)
          :minibuffer-selected (eq selected mini)
          :minibuffer-point (with-current-buffer (window-buffer mini)
                              (- (window-point mini) (point-min)))
          :echo (with-selected-frame frame (or (current-message) "")))))

(defun tt-mirror--send (proc snapshot)
  "Send SNAPSHOT to PROC as one line."
  (let ((print-escape-newlines t)
        (print-escape-control-characters t)
        (print-length nil)
        (print-level nil))
    (process-send-string
     proc (concat (prin1-to-string (append (list :seq tt-mirror--seq) snapshot))
                  "\n"))))

(defun tt-mirror--tick ()
  "Send a snapshot to all clients if the frame changed."
  (when (and tt-mirror--clients (frame-live-p tt-mirror--frame))
    (let ((snap (tt-mirror-snapshot tt-mirror--frame)))
      (unless (equal-including-properties snap tt-mirror--last)
        (setq tt-mirror--last snap
              tt-mirror--seq (1+ tt-mirror--seq))
        (dolist (c tt-mirror--clients)
          (if (process-live-p c)
              (tt-mirror--send c snap)
            (setq tt-mirror--clients (delq c tt-mirror--clients))))))))

(defun tt-mirror--accept (proc _msg)
  "Sentinel for the server: track new and closed connections."
  (if (process-live-p proc)
      (progn
        (push proc tt-mirror--clients)
        ;; A new terminal gets the current picture straight away.
        (when (frame-live-p tt-mirror--frame)
          (tt-mirror--send proc (tt-mirror-snapshot tt-mirror--frame))))
    (setq tt-mirror--clients (delq proc tt-mirror--clients))))

(defun tt-mirror-serve (frame port)
  "Mirror FRAME to terminals connecting on localhost PORT."
  (tt-mirror-stop)
  ;; The tty menu bar line is not mirrored; drop it so the frame's lines
  ;; match what the terminal shows.
  (set-frame-parameter frame 'menu-bar-lines 0)
  (setq tt-mirror--frame frame
        tt-mirror--last nil
        tt-mirror--server
        (make-network-process :name "tt-mirror" :server t
                              :host 'local :service port
                              :family 'ipv4 :noquery t :coding 'utf-8
                              :sentinel #'tt-mirror--accept
                              :filter #'tt-mirror--host-filter)
        tt-mirror--timer (run-at-time 0 tt-mirror-interval #'tt-mirror--tick))
  tt-mirror--server)

(defun tt-mirror-stop ()
  "Stop serving (the frame stays; see `tt-mirror-host-stop')."
  (interactive)
  (when tt-mirror--timer (cancel-timer tt-mirror--timer))
  (dolist (c tt-mirror--clients) (ignore-errors (delete-process c)))
  (when tt-mirror--server (delete-process tt-mirror--server))
  (setq tt-mirror--timer nil tt-mirror--clients nil tt-mirror--server nil))

;;;; Host side: a frame with its own terminal, and key input into it
;;;
;;; `tt-mirror-host-start' makes the mirrored frame itself, on a
;;; pseudo-terminal that this Emacs holds.  Keys from a
;;; terminal are encoded as the bytes an xterm would send and written into
;;; that pty, so the frame's own command loop reads them: prompts, prefix
;;; keys and recursive edits behave exactly as on a real tty.  Modifiers a tty
;;; cannot encode (Super, Hyper, Alt, Shift on non-letters, Control on
;;; non-ASCII) go through Emacs's own `C-x @' prefixes, which
;;; `function-key-map' turns back into modifiers.

(defvar tt-mirror--pty nil "Process holding the host frame's pseudo-terminal.")

(defconst tt-mirror--xterm-keys
  '((up . "A") (down . "B") (right . "C") (left . "D")
    (home . "H") (end . "F")
    (insert . "2~") (delete . "3~") (deletechar . "3~")
    (prior . "5~") (next . "6~")
    (f1 . "P") (f2 . "Q") (f3 . "R") (f4 . "S")
    (f5 . "15~") (f6 . "17~") (f7 . "18~") (f8 . "19~")
    (f9 . "20~") (f10 . "21~") (f11 . "23~") (f12 . "24~"))
  "xterm CSI suffixes for function keys.")

(defconst tt-mirror--plain-keys
  '((return . "\r") (tab . "\t") (backspace . "\177") (escape . "\e")
    (linefeed . "\n"))
  "Function keys that a tty sends as one control character.")

(defun tt-mirror--modifier-prefixes (mods)
  "The `C-x @' prefix sequences for MODS."
  (mapconcat (lambda (m)
               (concat "\C-x@" (cdr (assq m '((super . "s") (hyper . "h")
                                              (alt . "a") (shift . "S")
                                              (control . "c") (meta . "m"))))))
             mods ""))

(defun tt-mirror-encode (event)
  "Return the bytes a terminal would send for EVENT, as a unibyte string."
  (let* ((mods (event-modifiers event))
         (base (event-basic-type event))
         (mods (cl-remove-if (lambda (m) (memq m '(click down drag double triple)))
                             mods)))
    (encode-coding-string
     (cond
      ;; Characters.
      ((integerp base)
       (let* ((c (if (and (memq 'shift mods) (<= ?a base ?z)) (upcase base) base))
              (mods (if (and (memq 'shift mods) (<= ?a base ?z))
                        (remq 'shift mods) mods))
              (ctrl (memq 'control mods))
              (ctrl-char (and ctrl (cond ((= c ?\s) 0)
                                         ((= c ??) 127)
                                         ((<= ?@ (upcase c) ?_)
                                          (logand (upcase c) 31)))))
              (rest (cl-set-difference mods (if ctrl-char '(control meta) '(meta))))
              (meta (memq 'meta mods)))
         (concat (tt-mirror--modifier-prefixes rest)
                 (if meta "\e" "")
                 (string (or ctrl-char c)))))
      ;; Function keys with an xterm sequence; Shift, Meta and Control go in
      ;; the CSI modifier parameter, the rest through `C-x @'.
      ((assq base tt-mirror--xterm-keys)
       (let* ((suffix (cdr (assq base tt-mirror--xterm-keys)))
              (code (+ 1 (if (memq 'shift mods) 1 0) (if (memq 'meta mods) 2 0)
                       (if (memq 'control mods) 4 0)))
              (rest (cl-set-difference mods '(shift meta control)))
              (ss3 (and (memq base '(f1 f2 f3 f4)) (= code 1))))
         (concat (tt-mirror--modifier-prefixes rest)
                 (cond (ss3 (concat "\eO" suffix))
                       ((string-suffix-p "~" suffix)
                        (if (= code 1) (concat "\e[" suffix)
                          (format "\e[%s;%d~" (substring suffix 0 -1) code)))
                       ((memq base '(f1 f2 f3 f4))
                        (format "\e[1;%d%s" code suffix))
                       ;; Unmodified Home and End are SS3 in xterm.el.
                       ((and (= code 1) (memq base '(home end)))
                        (concat "\eO" suffix))
                       ((= code 1) (concat "\e[" suffix))
                       (t (format "\e[1;%d%s" code suffix))))))
      ((assq base tt-mirror--plain-keys)
       (let ((meta (memq 'meta mods)))
         (concat (tt-mirror--modifier-prefixes (remq 'meta mods))
                 (if meta "\e" "")
                 (cdr (assq base tt-mirror--plain-keys)))))
      (t ""))
     'utf-8)))

(defun tt-mirror--host-filter (proc string)
  "Handle lines from a terminal: (:key EVENT) is typed into the host frame."
  (let ((buf (concat (or (process-get proc 'partial) "") string)))
    (while (string-match "\n" buf)
      (let ((line (substring buf 0 (match-beginning 0))))
        (setq buf (substring buf (match-end 0)))
        (let ((msg (ignore-errors (car (read-from-string line)))))
          (when (process-live-p tt-mirror--pty)
            (pcase (car-safe msg)
              (:key
               ;; Emacs inserts a switch-frame only when input comes from a
               ;; frame other than the last one input came from, so if
               ;; something else (an emacsclient --eval, say) selected another
               ;; frame since, these keys would run there.  Select ours.
               (when (frame-live-p tt-mirror--frame)
                 (select-frame tt-mirror--frame 'norecord))
               (process-send-string tt-mirror--pty
                                    (tt-mirror-encode (plist-get msg :key))))
              ;; The terminal's window size: the host frame takes it.
              (:size (tt-mirror--resize (plist-get msg :cols)
                                        (plist-get msg :lines))))))))
    (process-put proc 'partial buf)))

(defun tt-mirror-host-start (port &optional cols lines)
  "Make a frame on a pseudo-terminal held by this Emacs and mirror it on PORT.
The frame is COLS by LINES (default 80 by 30) and is not selected.

The pty is held by a `sleep' that never reads it, so every byte written
to it is read by the frame alone.  The frame is made with `make-frame'
on that tty rather than with `emacsclient -t': a server-made frame is
selected on arrival, and when this was called from a terminal (M-: in
a tty frame) that terminal stopped taking input until C-g (2026-12-14,
emacs-graph)."
  (interactive (list (read-number "Port: " 7097)))
  (tt-mirror-host-stop)
  (let* ((proc (make-process :name "tt-mirror-pty"
                             :command '("sleep" "infinity")
                             :connection-type 'pty
                             :noquery t
                             :filter #'ignore))
         (frame nil))
    (set-process-window-size proc (or lines 30) (or cols 80))
    (setq tt-mirror--pty proc)
    (let ((default-minibuffer-frame nil))
      (setq frame (make-frame `((window-system . nil)
                                (tty . ,(process-tty-name proc))
                                (tty-type . "xterm-256color")
                                (name . "tt-mirror")))))
    (tt-mirror-serve frame port)
    frame))

(defun tt-mirror--resize (cols lines)
  "Make the host frame COLS by LINES.
Resize the pty, then tell Emacs: the pty's SIGWINCH goes to the `sleep'
holding it, not to Emacs."
  (when (process-live-p tt-mirror--pty)
    (set-process-window-size tt-mirror--pty lines cols)
    (signal-process (emacs-pid) 'sigwinch)))

(defun tt-mirror-host-stop ()
  "Stop serving, and delete the host frame and its pty."
  (interactive)
  (tt-mirror-stop)
  (when (frame-live-p tt-mirror--frame)
    (delete-frame tt-mirror--frame t))
  (when (process-live-p tt-mirror--pty)
    (delete-process tt-mirror--pty))
  (setq tt-mirror--frame nil tt-mirror--pty nil))

;;;; Terminal side

(defvar tt-mirror--connection nil "The connection to the host.")
(defvar tt-mirror--want nil "Non-nil while `tt-mirror-start' should keep things up.")

(defvar tt-mirror--partial "" "Unparsed input from the host.")
(defvar tt-mirror-last-snapshot nil "The last snapshot received.")

(defun tt-mirror--fit (string width)
  "STRING cut or padded with spaces to exactly WIDTH columns."
  (truncate-string-to-width string width nil ?\s))

(defun tt-mirror--cut (row width truncate)
  "ROW fitted to WIDTH; when TRUNCATE and ROW is too long, end it in `$'.
That is how a tty marks a line cut at the window's edge."
  (if (and truncate (> (string-width row) width))
      (concat (truncate-string-to-width row (1- width) nil ?\s) "$")
    (tt-mirror--fit row width)))

(defun tt-mirror--compose (snap)
  "Lay SNAP out as the host frame's lines.
Returns (LINES CURSOR-LINE CURSOR-COL).  Each window occupies the
rectangle given by its edges, so windows side by side share lines; a
window with another to its right gives its last column to the `|'
divider, as a tty does.  The minibuffer is the last line."
  (let* ((windows (plist-get snap :windows))
         (frame-cols (car (plist-get snap :size)))
         (nlines (1+ (apply #'max 0 (mapcar (lambda (w) (nth 3 (plist-get w :edges)))
                                            windows))))
         (segs (make-vector nlines nil))
         cursor-line cursor-col)
    (dolist (w windows)
      (pcase-let* ((`(,left ,top ,right ,bottom) (plist-get w :edges))
                   (width (- right left))
                   (divider (< right frame-cols))
                   (body-width (if divider (1- width) width))
                   (rows (plist-get w :rows)))
        (cl-loop for line from top below (1- bottom)
                 for i from 0
                 do (aset segs line
                          (cons (cons left
                                      (concat (tt-mirror--cut (or (nth i rows) "")
                                                              body-width
                                                              (plist-get w :truncate))
                                              (if divider "|" "")))
                                (aref segs line))))
        (let ((ml (tt-mirror--fit (plist-get w :mode-line) width)))
          (add-face-text-property 0 (length ml) 'mode-line t ml)
          (aset segs (1- bottom) (cons (cons left ml) (aref segs (1- bottom)))))
        (when (and (plist-get w :selected) (plist-get w :point-row))
          (setq cursor-line (+ top (plist-get w :point-row))
                cursor-col (+ left (plist-get w :point-col))))))
    (let ((lines
           (cl-loop for line below (1- nlines)
                    collect
                    (let ((col 0) (out ""))
                      (dolist (seg (sort (aref segs line)
                                         (lambda (a b) (< (car a) (car b)))))
                        (when (> (car seg) col)
                          (setq out (concat out (make-string (- (car seg) col) ?\s))))
                        (setq out (concat out (cdr seg))
                              col (+ (car seg) (string-width (cdr seg)))))
                      out))))
      (list lines cursor-line cursor-col))))

(defun tt-mirror-render (snap)
  "Draw SNAP into the buffer *tt-mirror*."
  (with-current-buffer (get-buffer-create "*tt-mirror*")
    (let ((inhibit-read-only t)
          (point-pos nil))
      (erase-buffer)
      (pcase-let ((`(,lines ,cline ,ccol) (tt-mirror--compose snap)))
        (dolist (line lines) (insert line "\n"))
        (when cline
          (save-excursion
            (goto-char (point-min))
            (forward-line cline)
            (move-to-column ccol)
            (setq point-pos (point)))))
      (let ((mini (plist-get snap :minibuffer))
            (echo (plist-get snap :echo))
            (mini-start (point)))
        (insert (if (plist-get snap :minibuffer-active) mini
                  (if (string-empty-p echo) mini echo)))
        ;; In the minibuffer, the host's cursor is there.
        (when (plist-get snap :minibuffer-selected)
          (setq point-pos (min (point-max)
                               (+ mini-start (plist-get snap :minibuffer-point))))))
      ;; Show the host's cursor with this Emacs's own cursor, and keep the
      ;; view anchored at the top so it is the host frame, not a scroll of it.
      (setq-local mode-line-format nil
                  truncate-lines t
                  cursor-in-non-selected-windows nil)
      (goto-char (if (and point-pos (<= (point-min) point-pos (point-max)))
                     point-pos (point-min)))
      (dolist (w (get-buffer-window-list (current-buffer) nil t))
        (set-window-point w (point))
        (set-window-start w (point-min) t))
      (setq buffer-read-only t))))

(defun tt-mirror--filter (_proc string)
  "Read complete snapshot lines from STRING and draw the latest."
  (setq tt-mirror--partial (concat tt-mirror--partial string))
  (let (latest)
    (while (string-match "\n" tt-mirror--partial)
      (let ((line (substring tt-mirror--partial 0 (match-beginning 0))))
        (setq tt-mirror--partial (substring tt-mirror--partial (match-end 0)))
        (setq latest (car (read-from-string line)))))
    (when latest
      (setq tt-mirror-last-snapshot latest)
      (tt-mirror-render latest))))

(defun tt-mirror-connect (host port)
  "Connect to a mirroring host at HOST PORT and show *tt-mirror*."
  (interactive (list (read-string "Host: " "localhost")
                     (read-number "Port: " 7099)))
  (setq tt-mirror--partial "")
  (let ((proc (open-network-stream "tt-mirror-client" nil host port)))
    (set-process-coding-system proc 'utf-8 'utf-8)
    (set-process-filter proc #'tt-mirror--filter)
    (set-process-query-on-exit-flag proc nil)
    (setq tt-mirror--connection proc)
    (run-at-time 0.5 nil #'tt-mirror-send-size)
    (when (called-interactively-p 'any)
      (pop-to-buffer "*tt-mirror*")
      (tt-mirror-input-mode 1))
    proc))

;;;; Terminal side: input

(defun tt-mirror-send-event (event)
  "Send EVENT to the host, where it is typed into the mirrored frame."
  (when (process-live-p tt-mirror--connection)
    (let ((print-escape-newlines t) (print-escape-control-characters t))
      (process-send-string tt-mirror--connection
                           (concat (prin1-to-string (list :key event)) "\n")))))

(defun tt-mirror-type ()
  "Send the key just typed to the host."
  (interactive)
  (let ((ev last-command-event))
    (unless (or (mouse-event-p ev)
                (memq (car-safe ev) '(touchscreen-begin touchscreen-update
                                      touchscreen-end mouse-movement)))
      (tt-mirror-send-event ev))))

(defun tt-mirror-send-size (&optional _frame)
  "Tell the host the size of the window showing *tt-mirror*.
The host frame is made that size, less one line for the minibuffer."
  (let ((w (get-buffer-window "*tt-mirror*" t)))
    (when (and w (process-live-p tt-mirror--connection))
      (let ((print-escape-newlines t))
        (process-send-string
         tt-mirror--connection
         (concat (prin1-to-string
                  (list :size nil :cols (window-body-width w)
                        :lines (window-body-height w)))
                 "\n"))))))

(add-hook 'window-size-change-functions #'tt-mirror-send-size)

(defvar tt-mirror-input-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [t] #'tt-mirror-type)
    ;; Leave clicks on the bars, and the way out, to this Emacs.
    (dolist (area '(tab-bar tool-bar menu-bar mode-line header-line
                    vertical-scroll-bar horizontal-scroll-bar))
      (define-key map (vector area) nil))
    (define-key map (kbd "C-]") #'tt-mirror-input-mode)
    map)
  "Every key goes to the host, except C-] and clicks on the bars.")

(define-minor-mode tt-mirror-input-mode
  "Type into the mirrored host frame.  C-] stops."
  :lighter " ⌨→host"
  (when tt-mirror-input-mode
    (unless (or tt-mirror--want (process-live-p tt-mirror--connection))
      (setq tt-mirror-input-mode nil)
      (user-error "Not connected; use M-x tt-mirror-connect"))))

;;;; Terminal side: staying connected
;;;
;;; A phone drops connections whenever the network changes or Android
;;; pauses the app.  `tt-mirror-start' keeps an ssh tunnel and the mirror
;;; connection up, restarting either one when it dies, until
;;; `tt-mirror-quit'.

(defvar tt-mirror-ssh-host "zone"
  "ssh host the tunnel goes to; nil means connect directly, with no tunnel.")
(defvar tt-mirror--port 7099)
(defvar tt-mirror--retry-timer nil)

(defvar tt-mirror-hide-menu-bar t
  "Non-nil means hide this frame's menu bar while `tt-mirror-start' runs.
The host frame has its own; the line is better given to the mirror.")

(defvar tt-mirror--saved-menu-bar nil
  "(FRAME . MENU-BAR-LINES) to restore on `tt-mirror-quit'.")

(defun tt-mirror--start-tunnel ()
  "Start the ssh tunnel to `tt-mirror-ssh-host'."
  (let ((proc (start-process
               "tt-tunnel" "*tt-tunnel*" "ssh" "-N"
               "-o" "ExitOnForwardFailure=yes"
               "-o" "ServerAliveInterval=15" "-o" "ServerAliveCountMax=2"
               "-L" (format "%d:localhost:%d" tt-mirror--port tt-mirror--port)
               tt-mirror-ssh-host)))
    (set-process-query-on-exit-flag proc nil)
    (set-process-sentinel proc (lambda (_p _e) (tt-mirror--schedule-retry)))
    proc))

(defun tt-mirror--schedule-retry ()
  "Try to restore the tunnel and connection in a moment."
  (when (and tt-mirror--want (not (timerp tt-mirror--retry-timer)))
    (setq tt-mirror--retry-timer (run-at-time 2 nil #'tt-mirror--ensure))))

(defun tt-mirror--ensure ()
  "Bring up whichever of the tunnel and the connection is down."
  (setq tt-mirror--retry-timer nil)
  (when tt-mirror--want
    (when (and tt-mirror-ssh-host
               (not (process-live-p (get-process "tt-tunnel"))))
      (tt-mirror--start-tunnel))
    (unless (process-live-p tt-mirror--connection)
      (condition-case nil
          (let ((proc (tt-mirror-connect "localhost" tt-mirror--port)))
            (set-process-sentinel proc (lambda (_p _e) (tt-mirror--schedule-retry))))
        ;; The tunnel may not be listening yet.
        (error (tt-mirror--schedule-retry))))))

(defun tt-mirror-start (&optional port)
  "Mirror and type into the host on PORT (default 7099), staying connected.
Opens an ssh tunnel to `tt-mirror-ssh-host', shows *tt-mirror* with
input on, and reconnects whenever the tunnel or connection drops."
  (interactive)
  (setq tt-mirror--want t
        tt-mirror--port (or port 7099))
  (when (and tt-mirror-hide-menu-bar (null tt-mirror--saved-menu-bar))
    (setq tt-mirror--saved-menu-bar
          (cons (selected-frame) (frame-parameter nil 'menu-bar-lines)))
    (set-frame-parameter nil 'menu-bar-lines 0))
  (tt-mirror--ensure)
  (pop-to-buffer (get-buffer-create "*tt-mirror*"))
  (tt-mirror-input-mode 1))

(defun tt-mirror-quit ()
  "Stop mirroring: close the connection and the tunnel."
  (interactive)
  (setq tt-mirror--want nil)
  (when (timerp tt-mirror--retry-timer) (cancel-timer tt-mirror--retry-timer))
  (setq tt-mirror--retry-timer nil)
  (when (process-live-p tt-mirror--connection) (delete-process tt-mirror--connection))
  (when (get-process "tt-tunnel") (delete-process "tt-tunnel"))
  (when (and tt-mirror--saved-menu-bar (frame-live-p (car tt-mirror--saved-menu-bar)))
    (set-frame-parameter (car tt-mirror--saved-menu-bar) 'menu-bar-lines
                         (cdr tt-mirror--saved-menu-bar)))
  (setq tt-mirror--saved-menu-bar nil))

(provide 'tt-mirror)
;;; tt-mirror.el ends here
