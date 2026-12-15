;;; tt-mirror.el --- Show one Emacs frame inside another Emacs  -*- lexical-binding: t -*-

;; SPIKE, 2026-12-14 (claude-29, for Joe).  Part of the teletype terminal
;; model (README-teletype.md, "Teletype as a terminal"): one Emacs holds all
;; the state; another Emacs is a terminal onto it.  This file is the OUTPUT
;; half only: a read-only mirror.  Input relay is the next step.
;;
;; Host side (the Emacs with the state, e.g. a daemon on Zone):
;;
;;   (tt-mirror-serve FRAME 7097)
;;
;; The host writes a per-run token under ~/.cache/tt-mirror/.  A terminal
;; must send (:hello "TOKEN" :client "ID") as its first line (the old
;; two-field hello remains compatible); only then does the host send snapshots
;; or accept input.  Every `tt-mirror-interval' seconds the host
;; takes a snapshot of FRAME: its
;; windows (buffer, visible text with faces, point, mode line) and its
;; minibuffer/echo area.  When the snapshot changed, it is sent to every
;; connected terminal as one line of printed Lisp.
;;
;; Terminal side (e.g. Emacs on a phone, with `ssh -L 7097:localhost:7097 zone'):
;;
;;   (tt-mirror-connect "localhost" 7097)
;;
;; draws the snapshots into the buffer *tt-mirror*.
;;
;; The transport is a plain TCP socket on localhost, reached through ssh.  In
;; the stack, the canonical seam would be the Agency WS; it carries
;; `peripheral_event' frames server -> client only, so a terminal <-> host
;; relay there needs server work.  The snapshot format does not depend on the
;; transport.
;;
;; Faces travel by name, so a face the terminal does not define shows as
;; default text.  Margins, image display values and multiline local line-mode
;; editing remain outside the protocol.

;;; Code:

(require 'cl-lib)
(require 'face-remap)
(require 'seq)

(declare-function turn-on-xterm-mouse-tracking-on-terminal "xt-mouse"
                  (&optional terminal))
(declare-function turn-off-xterm-mouse-tracking-on-terminal "xt-mouse"
                  (terminal))

(defgroup tt-mirror nil
  "Show one Emacs frame inside another Emacs."
  :group 'convenience)

(defvar tt-mirror-default-port 7097
  "Default TCP port used by both the mirror host and terminal.")

;;;; Host side

(defvar tt-mirror-interval 0.1
  "Seconds between snapshot checks on the host.")

(defvar tt-mirror--server nil "The listening process.")
(defvar tt-mirror--clients nil "Connected terminal processes.")
(defvar tt-mirror--frame nil "The frame being mirrored.")
(defvar tt-mirror--timer nil)
(defvar tt-mirror--last nil "The last snapshot sent (without :seq).")
(defvar tt-mirror--seq 0)
(defvar tt-mirror-client-timeout 5
  "Seconds to wait for a terminal to acknowledge an outstanding message.")
(defvar tt-mirror-hello-timeout 5
  "Seconds a new connection may wait without authenticating.")
(defvar tt-mirror-cache-directory
  (or (getenv "TT_MIRROR_CACHE_DIRECTORY") "~/.cache/tt-mirror")
  "Directory for host-side tt-mirror tokens, sockets, and ack state.")
(defvar tt-mirror-heartbeat-interval 1
  "Idle seconds before sending a heartbeat to a terminal.")
(defvar tt-mirror-tick-error-limit 20
  "Consecutive snapshot tick errors before the host timer is cancelled.")
(defvar tt-mirror--tick-errors 0)
(defvar tt-mirror--tick-error-reported nil)
(defvar tt-mirror--host-filter-error-reported nil)
(defvar tt-mirror--terminal-filter-error-reported nil)
(defvar tt-mirror--tick-soon nil "Timer for a snapshot right after a command.")
(defvar tt-mirror--token nil "Current host authentication token.")
(defvar tt-mirror--token-file nil "File holding the current host token.")
(defvar tt-mirror--phoneclient-acks-file nil "Its written-key state file.")
(defvar tt-mirror--phoneclient-control nil "Its Unix control connection.")
(defvar tt-mirror--keyboard-owner nil "Client id holding the input lease.")
(defvar tt-mirror--keyboard-requests nil "Viewer client ids awaiting a grant.")

(defun tt-mirror--publish-keyboard-owner ()
  "Publish the current keyboard owner to phoneclient and snapshot clients."
  (when (and tt-mirror--keyboard-owner
             (process-live-p tt-mirror--phoneclient-control))
    (process-send-string tt-mirror--phoneclient-control
                         (format "OWNER %s\n" tt-mirror--keyboard-owner)))
  (dolist (client tt-mirror--clients)
    (when (and (process-live-p client)
               (process-get client 'tt-mirror-authenticated))
      (let ((role (if (equal (process-get client 'tt-mirror-client-id)
                             tt-mirror--keyboard-owner)
                      'keyboard 'viewer)))
        (process-put client 'tt-mirror-role role)
        (ignore-errors
          (process-send-string client (format "(:role %S)\n" role)))))))

(defun tt-mirror-grant-keyboard (client-id)
  "Grant the direct input lease to authenticated CLIENT-ID."
  (interactive
   (list (completing-read "Grant keyboard to client: "
                          tt-mirror--keyboard-requests nil t)))
  (unless (seq-some (lambda (client)
                      (and (process-live-p client)
                           (equal (process-get client 'tt-mirror-client-id)
                                  client-id)))
                    tt-mirror--clients)
    (user-error "No authenticated tt-mirror client %s" client-id))
  (setq tt-mirror--keyboard-owner client-id
        tt-mirror--keyboard-requests
        (delete client-id tt-mirror--keyboard-requests))
  (tt-mirror--publish-keyboard-owner)
  (message "tt-mirror: keyboard granted to %s" client-id))
(defvar tt-mirror-record-directory "~/storage/tt-mirror-recordings"
  "Directory in which explicit host snapshot recordings are created.")
(defvar tt-mirror--record-file nil "Active snapshot recording file, or nil.")
(defvar tt-mirror--record-last-time nil "Time of the previous recorded snapshot.")

(defun tt-mirror-record-start (&optional file)
  "Begin recording changed full snapshots to FILE.
Recording is explicit and stores the already display-sanitized snapshot, never
transport tokens or raw buffer text hidden by display/invisibility handling."
  (interactive)
  (let* ((directory (file-name-as-directory
                     (expand-file-name tt-mirror-record-directory)))
         (file (or file
                   (expand-file-name
                    (format-time-string "tt-mirror-%Y%m%dT%H%M%S.record")
                    directory))))
    (make-directory (file-name-directory (expand-file-name file)) t)
    (set-file-modes (file-name-directory (expand-file-name file)) #o700)
    (write-region ";; tt-mirror recording v1\n" nil file nil 'silent)
    (set-file-modes file #o600)
    (setq tt-mirror--record-file file tt-mirror--record-last-time nil)
    file))

(defun tt-mirror-record-stop ()
  "Stop recording snapshots and return the file that was active."
  (interactive)
  (prog1 tt-mirror--record-file
    (setq tt-mirror--record-file nil tt-mirror--record-last-time nil)))

(defun tt-mirror--record-snapshot (snapshot)
  "Append display-sanitized full SNAPSHOT to the active recording."
  (when tt-mirror--record-file
    (let ((print-length nil) (print-level nil)
          (print-escape-newlines t) (print-escape-control-characters t)
          (now (float-time)))
      (write-region
       (concat (prin1-to-string
                (list :after (if tt-mirror--record-last-time
                                 (- now tt-mirror--record-last-time) 0.0)
                      :snapshot snapshot))
               "\n")
       nil tt-mirror--record-file t 'silent)
      (setq tt-mirror--record-last-time now))))

(defun tt-mirror-token-file (port)
  "Return the token file name for PORT."
  (expand-file-name (format "%d.token" port)
                    (file-name-as-directory tt-mirror-cache-directory)))

(defun tt-mirror--new-token ()
  "Return a fresh 128-bit token encoded as 32 hexadecimal characters."
  (with-temp-buffer
    (unless (zerop (call-process "openssl" nil t nil "rand" "-hex" "16"))
      (error "tt-mirror: openssl could not generate an authentication token"))
    (string-trim (buffer-string))))

(defun tt-mirror--new-client-id ()
  "Return a random 32-hex-digit connection id, with no external program.
Unlike the token it is not a secret (the token still guards every channel),
and the terminal side may have no openssl: Android Emacs does not, and a
client id made with `tt-mirror--new-token' failed there after the snapshot
connection had opened, leaving it open with no hello on every retry."
  (substring (secure-hash 'sha256
                          (format "%S %S %S %S" (random t) (float-time)
                                  (emacs-pid) (random most-positive-fixnum)))
             0 32))

(defun tt-mirror--same-token-p (a b)
  "Return non-nil if strings A and B are equal, comparing all their bytes."
  (when (and (stringp a) (stringp b) (= (length a) (length b)))
    (let ((different 0))
      (dotimes (i (length a))
        (setq different (logior different (logxor (aref a i) (aref b i)))))
      (zerop different))))

(defun tt-mirror--write-token (port)
  "Generate and securely store the host token for PORT."
  (let* ((name (expand-file-name (tt-mirror-token-file port)))
         (dir (file-name-directory name))
         (token (tt-mirror--new-token))
         temp)
    (make-directory dir t)
    (set-file-modes dir #o700)
    (unwind-protect
        (progn
          ;; `make-temp-file' creates mode 600; rename it atomically so the
          ;; token is never briefly readable with a broader default mode.
          (setq temp (make-temp-file (expand-file-name ".token-" dir)))
          (write-region token nil temp nil 'silent)
          (set-file-modes temp #o600)
          (rename-file temp name t)
          (setq temp nil))
      (when temp (ignore-errors (delete-file temp))))
    (setq tt-mirror--token token tt-mirror--token-file name)))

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

(defun tt-mirror--displayed-string (string &optional point depth)
  "Return (DISPLAYED MAPPED-POINT) for STRING.
Each run whose `display' property is an eq-identical string is replaced
once by that string.  POINT, when non-nil, is a character offset in
STRING and is mapped to the corresponding offset in DISPLAYED."
  (let ((pos 0) (len (length string)) (out "") mapped
        (depth (or depth 0)))
    (while (< pos len)
      (let* ((display (get-text-property pos 'display string))
             (next (next-single-property-change pos 'display string len)))
        ;; Be explicit about Emacs's one replacement for an eq-identical run.
        (while (and (< next len)
                    (eq (get-text-property next 'display string) display))
          (setq next (next-single-property-change next 'display string len)))
        (let* ((replacement
                (if (and (stringp display) (< depth 8))
                    (car (tt-mirror--displayed-string display nil (1+ depth)))
                  (substring string pos next)))
               (face (get-text-property pos 'face string))
               (out-start (length out)))
          ;; A replacement keeps its own faces; inherit the covered text's
          ;; face only when the replacement supplies none.
          (when (and face (> (length replacement) 0)
                     (not (text-property-not-all
                           0 (length replacement) 'face nil replacement)))
            (setq replacement (copy-sequence replacement))
            (put-text-property 0 (length replacement) 'face face replacement))
          (when (and point (null mapped))
            (cond
             ((<= point pos) (setq mapped out-start))
             ((<= point next)
              (setq mapped (+ out-start (length replacement))))))
          (setq out (concat out replacement)
                pos next))))
    (list out (and point (or mapped (length out))))))

(defun tt-mirror--displayed-faces (string &optional point)
  "Apply string-valued display properties in STRING, retaining faces.
Return (STRING MAPPED-POINT); see `tt-mirror--displayed-string'."
  (pcase-let ((`(,shown ,mapped) (tt-mirror--displayed-string string point)))
    (list (tt-mirror--faces-only shown) mapped)))

(defun tt-mirror--one-line (string)
  "Return STRING with embedded newlines replaced by spaces.
A snapshot row is a wire-protocol row even when a `display' string is
malformed for that use, so it must never contain a literal newline."
  (let ((out (copy-sequence string))
        (pos 0))
    (while (setq pos (string-search "\n" out pos))
      (aset out pos ?\s)
      (setq pos (1+ pos)))
    out))

(defun tt-mirror--face-at (pos window &optional region-point)
  "Return the effective face at buffer POS as displayed in WINDOW."
  (let ((faces nil)
        (base (get-text-property pos 'face)))
    (dolist (ov (overlays-at pos))
      (let ((face (overlay-get ov 'face)) (ow (overlay-get ov 'window)))
        (when (and face (or (null ow) (eq ow window)))
          (push face faces))))
    (when base (setq faces (append (nreverse faces) (list base))))
    (when (and window (eq window (frame-selected-window (window-frame window)))
               region-point transient-mark-mode mark-active (mark t)
               (<= (min region-point (mark t)) pos)
               (< pos (max region-point (mark t))))
      (push 'region faces))
    (pcase faces (`nil nil) (`(,one) one) (_ faces))))

(defun tt-mirror--region-with-faces (begin end window region-point)
  "Return buffer text BEGIN through END with effective WINDOW faces."
  (let ((out (buffer-substring-no-properties begin end)) (pos begin))
    (while (< pos end)
      (let* ((region-boundaries
              (and window region-point transient-mark-mode mark-active (mark t)
                   (seq-filter (lambda (p) (> p pos))
                               (list region-point (mark t)))))
             (next (min end (next-single-char-property-change
                             pos 'face nil end)
                        (if region-boundaries
                            (apply #'min region-boundaries) end)))
             (face (tt-mirror--face-at pos window region-point)))
        (when face (put-text-property (- pos begin) (- next begin)
                                      'face face out))
        (setq pos next)))
    out))

(defun tt-mirror--next-boundary (pos end)
  "The next position after POS, at most END, where display may change.
This counts invisibility, display strings and faces from text or overlays."
  (min (next-single-char-property-change pos 'invisible nil end)
       (next-single-char-property-change pos 'display nil end)
       (next-single-char-property-change pos 'face nil end)))

(defun tt-mirror--displayed-region (begin end &optional point window)
  "Return (DISPLAYED MAPPED-POINT) for buffer text BEGIN through END.
This applies string-valued `display' properties and buffer invisibility
in one pass.  Invisible runs whose `invisible-p' value is 2 become one
ellipsis; other invisible runs disappear.  Character properties are
read from buffer positions so overlay invisibility is honored."
  (let ((pos begin) (out "") mapped)
    (while (< pos end)
      (let* ((invisible (invisible-p pos))
             (ellipsis (eq invisible 2))
             (display (and (not invisible)
                           (get-char-property pos 'display)))
             (next (tt-mirror--next-boundary pos end)))
        ;; A display string is drawn once over its eq-identical run.  Likewise
        ;; one contiguous invisible run contributes at most one ellipsis.
        ;; Step between property boundaries, not characters: a folded
        ;; section can hide hundreds of kilobytes inside one row.
        (while (and (< next end)
                    (if invisible
                        (let ((next-invisible (invisible-p next)))
                          (when (eq next-invisible 2) (setq ellipsis t))
                          next-invisible)
                      (and (not (invisible-p next))
                           (eq (get-char-property next 'display) display))))
          (setq next (tt-mirror--next-boundary next end)))
        (let* ((replacement
                (cond
                 (ellipsis "...")
                 (invisible "")
                 ((stringp display)
                  (car (tt-mirror--displayed-faces display)))
                 (t (tt-mirror--region-with-faces pos next window point))))
               (replacement (tt-mirror--one-line replacement))
               ;; Only a display replacement borrows the covered text's
               ;; face; plain runs keep their own text-property faces.
               ;; (A run can span several faces, and overlay faces such
               ;; as the region are not mirrored yet.)
               (face (and (not invisible) (stringp display)
                          (tt-mirror--face-at pos window point)))
               (out-start (length out)))
          (when (and face (> (length replacement) 0)
                     (not (text-property-not-all
                           0 (length replacement) 'face nil replacement)))
            (setq replacement (copy-sequence replacement))
            (put-text-property 0 (length replacement) 'face face replacement))
          (when (and point (null mapped))
            (cond
             ((<= point pos) (setq mapped out-start))
             ((<= point next)
              (setq mapped
                    (if (or invisible (stringp display))
                        (+ out-start (length replacement))
                      (+ out-start (- point pos)))))))
          (setq out (concat out replacement)
                pos next))))
    (list out (and point (or mapped (length out))))))

(defun tt-mirror--overlay-affix (overlay property)
  "Return OVERLAY's string PROPERTY ready for a snapshot, or nil.
String display properties and faces on the affix are retained.  When the
string has no face of its own, inherit OVERLAY's face."
  (let ((string (overlay-get overlay property)))
    (when (stringp string)
      (setq string (car (tt-mirror--displayed-faces string)))
      (let ((face (overlay-get overlay 'face)))
        (when (and face (> (length string) 0)
                   (not (text-property-not-all
                         0 (length string) 'face nil string)))
          (setq string (copy-sequence string))
          (put-text-property 0 (length string) 'face face string)))
      string)))

(defun tt-mirror--minibuffer-displayed (window &optional point)
  "Return WINDOW's displayed minibuffer text and mapped POINT.
Unlike ordinary buffer rows, the minibuffer includes string-valued overlay
`before-string' and `after-string' affixes.  Completion UIs use those strings
for their candidate rows."
  (with-current-buffer (window-buffer window)
    (let* ((begin (point-min)) (end (point-max))
           (overlays (delete-dups
                      (append (car (overlay-lists)) (cdr (overlay-lists)))))
           (overlays
            (seq-filter
             (lambda (ov)
               (and (overlay-buffer ov)
                    (let ((ow (overlay-get ov 'window)))
                      (or (null ow) (eq ow window)))
                    (or (and (tt-mirror--overlay-affix ov 'before-string)
                             (<= begin (overlay-start ov) end))
                        (and (tt-mirror--overlay-affix ov 'after-string)
                             (<= begin (overlay-end ov) end)))))
             overlays))
           (boundaries
            (sort (delete-dups
                   (append (list begin end)
                           (mapcar #'overlay-start overlays)
                           (mapcar #'overlay-end overlays)))
                  #'<))
           (out "") mapped)
      (while boundaries
        (let* ((pos (pop boundaries))
               (next (car boundaries))
               (ending (seq-filter (lambda (ov) (= (overlay-end ov) pos))
                                   overlays))
               (starting (seq-filter (lambda (ov) (= (overlay-start ov) pos))
                                     overlays)))
          ;; Point at an overlay's end precedes its after-string.
          (when (and point (= point pos) (null mapped))
            (setq mapped (length out)))
          (dolist (ov ending)
            (let ((string (tt-mirror--overlay-affix ov 'after-string)))
              (when string (setq out (concat out string)))))
          ;; Point at an overlay's start follows its before-string.
          (dolist (ov starting)
            (let ((string (tt-mirror--overlay-affix ov 'before-string)))
              (when string (setq out (concat out string)))))
          (when (and point (= point pos) starting)
            (setq mapped (length out)))
          (when next
            (pcase-let ((`(,shown ,segment-point)
                         (tt-mirror--displayed-region
                          pos next (and point (> point pos) (< point next)
                                        point)
                          window)))
              (when segment-point
                (setq mapped (+ (length out) segment-point)))
              (setq out (concat out shown))))))
      (list out (and point (or mapped (length out)))))))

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

(defun tt-mirror--row-prefix (pos continuation)
  "Return the displayed string prefix at POS for this visual row.
CONTINUATION chooses `wrap-prefix'; otherwise use `line-prefix'."
  (let* ((property (if continuation 'wrap-prefix 'line-prefix))
         (value (or (get-char-property pos property)
                    (symbol-value property))))
    (if (stringp value)
        (tt-mirror--one-line (car (tt-mirror--displayed-faces value)))
      "")))

(defun tt-mirror--rows (w)
  "Return W's screen rows as a list of strings, and where point is.
The value is (ROWS POINT-ROW POINT-COL LINE-NUMBERS LINE-NUMBER-WIDTH).
POINT-COL is in buffer-text display columns.  Each LINE-NUMBERS entry
is (NUMBER . CURRENT), or nil for a continuation row.
A row that continues on the next one ends in a backslash, as a tty
draws it.  Rows come from `vertical-motion', so they wrap exactly where
the host wraps them."
  (with-current-buffer (window-buffer w)
    (save-excursion
      (let* ((body (window-body-height w))
             (end (or (window-end w t) (point-max)))
             (pt (window-point w))
             (numbers-on display-line-numbers)
             (number-width
              (and numbers-on
                   (+ 2 (with-selected-window w
                          (line-number-display-width)))))
             (current-number (and numbers-on (line-number-at-pos pt t)))
             rows row-positions point-row point-col)
        (goto-char (window-start w))
        (while (and (< (length rows) body) (<= (point) end)
                    (not (and rows (eobp))))
          (let* ((b (point))
                 (start-col (current-column))
                 (continuation (/= b (line-beginning-position)))
                 (prefix (tt-mirror--row-prefix b continuation))
                 (moved (vertical-motion 1 w))
                 (e (point))
                 (eol (and (> e b) (eq (char-before e) ?\n)))
                 (text-end (if eol (1- e) e))
                 (displayed (tt-mirror--displayed-region b text-end pt w))
                 (row (concat prefix
                              (tt-mirror--expand-tabs (car displayed)
                                                      start-col))))
            (when (and (null point-row) (<= b pt)
                       (or (< pt e) (= moved 0) (and (= pt e) (eobp))))
              (setq point-row (length rows)
                    point-col
                    (+ (string-width prefix)
                       (string-width
                        (tt-mirror--expand-tabs
                         (substring (car displayed) 0 (cadr displayed))
                         start-col)))))
            (push b row-positions)
            (push (if (or eol (= moved 0) (= e b)) row (concat row "\\")) rows)
            (when (or (= moved 0) (= e b)) (goto-char (1+ end)))))
        (setq rows (nreverse rows) row-positions (nreverse row-positions))
        (let ((i 0) numbers)
          (dolist (pos row-positions)
            (let* ((continuation (/= pos (save-excursion
                                            (goto-char pos)
                                            (line-beginning-position))))
                   (line (and numbers-on (not continuation)
                              (line-number-at-pos pos t)))
                   (current (and line (= line current-number)))
                   (number
                    (and line
                         (pcase display-line-numbers
                           ('relative
                            (if current
                                (if display-line-numbers-current-absolute line 0)
                              (abs (- line current-number))))
                           ('visual
                            (if current
                                (if display-line-numbers-current-absolute line 0)
                              (abs (- i (or point-row 0)))))
                           (_ line)))))
              (push (and number (cons number current)) numbers)
              (setq i (1+ i))))
          (list rows point-row point-col
                (and numbers-on (nreverse numbers)) number-width))))))

(defun tt-mirror--window (w)
  "Snapshot of window W."
  (pcase-let ((`(,rows ,prow ,pcol ,line-numbers ,line-number-width)
               (tt-mirror--rows w)))
    (with-current-buffer (window-buffer w)
      (let ((tab (and (> (window-tab-line-height w) 0)
                      tab-line-format))
            (header (and (> (window-header-line-height w) 0)
                         header-line-format))
            (mode (> (window-mode-line-height w) 0)))
        (list :buffer (buffer-name)
              :edges (window-edges w)
              ;; Long lines are cut, not wrapped: by `truncate-lines', or
              ;; because the window is narrow (`truncate-partial-width-windows').
              :truncate (or truncate-lines
                            (truncated-partial-width-window-p w))
              :tab-line (and tab (tt-mirror--faces-only
                                  (format-mode-line tab 'tab-line w)))
              :header-line (and header (tt-mirror--faces-only
                                        (format-mode-line header
                                                          'header-line w)))
              :rows rows
              :line-numbers line-numbers
              :line-number-width line-number-width
              :point-row prow
              :point-col pcol
              :mode-line-present mode
              :mode-line (and mode (tt-mirror--faces-only
                                    (format-mode-line mode-line-format nil w))))))))

(defun tt-mirror--input-region ()
  "Describe the editable prompt region at point in the current buffer.
The returned :point is relative to :start.  Password minibuffers are never
eligible: their underlying text must remain host-only even though P7 masks it
in ordinary snapshots."
  (unless (or buffer-read-only (bound-and-true-p read-passwd-mode))
    (let (kind start)
      (cond
       ((minibufferp)
        (setq kind 'minibuffer
              start (condition-case nil (minibuffer-prompt-end) (error nil))))
       ((and (boundp 'agent-chat--input-start)
             (markerp agent-chat--input-start)
             (eq (marker-buffer agent-chat--input-start) (current-buffer)))
        (setq kind 'agent-chat start (marker-position agent-chat--input-start)))
       ((derived-mode-p 'comint-mode)
        (let ((process (get-buffer-process (current-buffer))))
          (when (process-live-p process)
            (setq kind 'comint start (marker-position (process-mark process)))))))
      (let ((end (point-max)) (position (point)))
        (when (and kind (integer-or-marker-p start)
                   (<= (point-min) start position end))
          (let ((text (buffer-substring-no-properties start end)))
            (list :kind kind :prompt t :start start :end end
                  :point (- position start) :text text
                  :revision (secure-hash 'sha1 text))))))))

(defun tt-mirror--window-input-region (window)
  "Return the prompt input descriptor at WINDOW's point, if eligible."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (goto-char (window-point window))
      (tt-mirror--input-region))))

(defconst tt-mirror--predictable-bindings
  `((,(aref (kbd "DEL") 0) :backward-delete
     backward-delete-char-untabify backward-delete-char delete-backward-char)
    (,(aref (kbd "C-b") 0) :backward-char backward-char)
    (,(aref (kbd "<left>") 0) :backward-char backward-char)
    (,(aref (kbd "C-f") 0) :forward-char forward-char)
    (,(aref (kbd "<right>") 0) :forward-char forward-char)
    (,(aref (kbd "C-a") 0) :beginning-of-line move-beginning-of-line)
    (,(aref (kbd "C-e") 0) :end-of-line move-end-of-line)
    (,(aref (kbd "M-b") 0) :backward-word backward-word)
    (,(aref (kbd "M-f") 0) :forward-word forward-word))
  "Events, prediction operations, and host commands safe to predict.")

(defun tt-mirror--predictable-keys (window in-key-sequence)
  "Return safe (EVENT . OPERATION) predictions for WINDOW."
  (unless in-key-sequence
    (with-current-buffer (window-buffer window)
      (let ((position (window-point window)) result)
        (dolist (spec tt-mirror--predictable-bindings)
          (let ((event (nth 0 spec)) (operation (nth 1 spec)))
            (when (and (or (not (eq operation :backward-delete))
                           (not buffer-read-only))
                       (memq (key-binding (vector event) nil nil position)
                             (cddr spec)))
              (push (cons event operation) result))))
        ;; xterm turns the arrow bytes into terminal events, but their safe
        ;; semantics here are the same C-b/C-f bindings just verified.
        (when (assq ?\C-b result) (push (cons 'left :backward-char) result))
        (when (assq ?\C-f result) (push (cons 'right :forward-char) result))
        (nreverse result)))))

(defmacro tt-mirror--minibuffer-stays (&rest body)
  "Run BODY without letting a frame switch move an active minibuffer.
`format-mode-line' on another frame's window selects that frame on the
way out.  With `minibuffer-follows-selected-frame' t, each such switch
carried the minibuffer open in another frame (the desk's C-x b) over to
the mirrored frame and back, and the mirrored frame's minibuffer window
grew a line and pushed its mode line up (2026-12-14, emacs-graph with
vertico).  Emacs reads the variable's top-level value, so `let' does
not reach it."
  (declare (indent 0))
  `(let ((old (default-toplevel-value 'minibuffer-follows-selected-frame)))
     (unwind-protect
         (progn (set-default-toplevel-value 'minibuffer-follows-selected-frame nil)
                ,@body)
       (set-default-toplevel-value 'minibuffer-follows-selected-frame old))))

(defun tt-mirror-snapshot (frame)
  "Return a snapshot of FRAME as a plist."
  (tt-mirror--minibuffer-stays (tt-mirror--snapshot-1 frame)))

(defun tt-mirror--snapshot-1 (frame)
  "The body of `tt-mirror-snapshot'."
  (let* ((mini (minibuffer-window frame))
         (selected (frame-selected-window frame))
         (mini-display
          (tt-mirror--minibuffer-displayed mini (window-point mini)))
         (in-key-sequence (and (eq (selected-frame) frame)
                               (> (length (this-command-keys-vector)) 0)))
         (windows (sort (window-list frame 'no-minibuf)
                        (lambda (a b)
                          (let ((ea (window-edges a)) (eb (window-edges b)))
                            (or (< (nth 1 ea) (nth 1 eb))
                                (and (= (nth 1 ea) (nth 1 eb))
                                     (< (nth 0 ea) (nth 0 eb)))))))))
    (list :size (cons (frame-width frame) (frame-height frame))
          :windows (mapcar (lambda (w)
                             (append (tt-mirror--window w)
                                     (list :selected (eq w selected)
                                           :input-region
                                           (and (eq w selected)
                                                (tt-mirror--window-input-region w)))))
                           windows)
          :minibuffer (car mini-display)
          :minibuffer-active (minibuffer-window-active-p mini)
          ;; How many lines the bottom area has: a long message makes the
          ;; minibuffer window grow (`resize-mini-windows').
          :mini-rows (window-height mini)
          :minibuffer-selected (eq selected mini)
          :minibuffer-point (cadr mini-display)
          :input-region (and (eq selected mini)
                             (with-current-buffer (window-buffer mini)
                               (save-excursion
                                 (goto-char (window-point mini))
                                 (tt-mirror--input-region))))
          :predict-keys (tt-mirror--predictable-keys selected in-key-sequence)
          ;; The echo area is one for the whole Emacs.  Show it only when
          ;; the last input came from this frame, as a terminal of its own
          ;; would; otherwise the desk's "Quit" turns up on the phone.
          :echo (if (eq last-event-frame frame) (or (current-message) "") "")
          ;; Whether a printable key would just insert itself where the
          ;; cursor is; the terminal echoes such keys before the host
          ;; answers (see `tt-mirror--predict').
          :self-insert (with-current-buffer (window-buffer selected)
                         (and (not in-key-sequence)
                              (not buffer-read-only)
                              ;; Never echo plaintext where the host masks
                              ;; it (read-passwd, or any display string
                              ;; at point): the local guess would show the
                              ;; password until the host's answer came.
                              (not (bound-and-true-p read-passwd-mode))
                              (let ((pt (window-point selected)))
                                (not (or (get-char-property pt 'display)
                                         (and (> pt (point-min))
                                              (get-char-property
                                               (1- pt) 'display)))))
                              (eq (key-binding "a") 'self-insert-command))))))

(defun tt-mirror--client-snapshot (proc snapshot)
  "Return SNAPSHOT with PROC's executed key number."
  (append snapshot (list :acked (or (process-get proc 'tt-mirror-key-acked) 0))))

(defun tt-mirror--plist-delta (old new &optional rows)
  "Return changed properties from plist OLD to NEW.
When ROWS is non-nil, encode a same-length :rows value as indexed changes."
  (let (changes tail)
    (setq tail new)
    (while tail
      (let* ((key (pop tail)) (value (pop tail)) (before (plist-get old key)))
        (unless (equal-including-properties before value)
          (setq changes
                (append changes
                        (list key
                              (if (and rows (eq key :rows)
                                       (listp before) (listp value)
                                       (= (length before) (length value)))
                                  (cl-loop for a in before for b in value
                                           for i from 0
                                           unless (equal-including-properties a b)
                                           collect (list i b) into edits
                                           finally return (cons :patch edits))
                                value)))))))
    changes))

(defun tt-mirror--snapshot-delta (old new)
  "Return a row-oriented delta which changes full snapshot OLD into NEW."
  (let ((old-windows (plist-get old :windows))
        (new-windows (plist-get new :windows))
        window-changes)
    (if (/= (length old-windows) (length new-windows))
        (list :changes (tt-mirror--plist-delta old new) :windows nil)
      (cl-loop for a in old-windows for b in new-windows for i from 0
               for change = (tt-mirror--plist-delta a b t)
               when change do (push (cons i change) window-changes))
      (list :changes (tt-mirror--plist-delta
                      (let ((copy (copy-sequence old)))
                        (plist-put copy :windows nil))
                      (let ((copy (copy-sequence new)))
                        (plist-put copy :windows nil)))
            :windows (nreverse window-changes)))))

(defun tt-mirror--apply-plist-delta (old changes &optional rows)
  "Apply plist CHANGES to a copy of OLD.
When ROWS is non-nil, an indexed :rows value patches the old row list."
  (let ((result (copy-tree old)) tail)
    (setq tail changes)
    (while tail
      (let ((key (pop tail)) (value (pop tail)))
        (when (and rows (eq key :rows) (eq (car-safe value) :patch))
          (let ((patched (copy-tree (plist-get result :rows))))
            (dolist (entry (cdr value))
              (setf (nth (car entry) patched) (cadr entry)))
            (setq value patched)))
        (setq result (plist-put result key value))))
    result))

(defun tt-mirror--apply-snapshot-delta (old delta)
  "Reconstruct a full snapshot by applying DELTA to OLD."
  (let ((result (tt-mirror--apply-plist-delta old (plist-get delta :changes))))
    (dolist (entry (plist-get delta :windows))
      (let* ((i (car entry))
             (windows (copy-tree (plist-get result :windows))))
        (setf (nth i windows)
              (tt-mirror--apply-plist-delta (nth i windows) (cdr entry) t))
        (setq result (plist-put result :windows windows))))
    result))

(defun tt-mirror--send (proc snapshot)
  "Send SNAPSHOT to PROC as its single outstanding numbered message."
  (let ((print-escape-newlines t)
        (print-escape-control-characters t)
        (print-length nil)
        (print-level nil)
        (seq (1+ (or (process-get proc 'tt-mirror-next-seq) 0))))
    (process-put proc 'tt-mirror-next-seq seq)
    ;; A snapshot may overtake an unanswered heartbeat (see
    ;; `tt-mirror--slot-free-p'); keep the older time so a dead terminal
    ;; is still dropped on schedule.
    (unless (process-get proc 'tt-mirror-outstanding)
      (process-put proc 'tt-mirror-outstanding-at (float-time)))
    (process-put proc 'tt-mirror-outstanding seq)
    (process-put proc 'tt-mirror-heartbeat-outstanding nil)
    (process-put proc 'tt-mirror-last-send (float-time))
    (process-put proc 'tt-mirror-last-snapshot snapshot)
    (process-put proc 'tt-mirror-sent-snapshot snapshot)
    (process-put proc 'tt-mirror-sent-seq seq)
    (let* ((full (append (list :seq seq) snapshot))
           (base (process-get proc 'tt-mirror-acked-snapshot))
           (base-seq (process-get proc 'tt-mirror-acked-snapshot-seq))
           (delta (and base base-seq (tt-mirror--snapshot-delta base snapshot)))
           (delta-message (and delta (append (list :seq seq :base base-seq :delta t)
                                             delta)))
           (message (if (and delta-message
                             (< (length (prin1-to-string delta-message))
                                (length (prin1-to-string full))))
                        delta-message full))
           (wire (concat (prin1-to-string message) "\n")))
      (process-put proc 'tt-mirror-last-wire-kind
                   (if (plist-get message :delta) 'delta 'full))
      (process-put proc 'tt-mirror-last-wire-size (string-bytes wire))
      (process-put proc 'tt-mirror-last-full-wire-size
                   (1+ (string-bytes (prin1-to-string full))))
      (process-send-string proc wire))))

(defun tt-mirror--send-heartbeat (proc)
  "Send a numbered heartbeat to idle PROC."
  (let ((seq (1+ (or (process-get proc 'tt-mirror-next-seq) 0))))
    (process-put proc 'tt-mirror-next-seq seq)
    (process-put proc 'tt-mirror-outstanding seq)
    (process-put proc 'tt-mirror-heartbeat-outstanding t)
    (process-put proc 'tt-mirror-outstanding-at (float-time))
    (process-put proc 'tt-mirror-last-send (float-time))
    (process-send-string proc (format "(:heartbeat %d)\n" seq))))

(defun tt-mirror--slot-free-p (proc)
  "Non-nil if PROC may be sent a snapshot now.
Only a snapshot occupies the slot.  An unanswered heartbeat does not, or
the first key typed after an idle second would wait a whole round trip
for the heartbeat's answer before its snapshot could go."
  (or (not (process-get proc 'tt-mirror-outstanding))
      (process-get proc 'tt-mirror-heartbeat-outstanding)))

(defun tt-mirror--offer (proc snapshot)
  "Send latest SNAPSHOT to PROC if its one-message slot is free."
  (let ((snapshot (tt-mirror--client-snapshot proc snapshot)))
    (when (and (process-live-p proc)
               (tt-mirror--slot-free-p proc)
               (not (equal-including-properties
                     snapshot (process-get proc 'tt-mirror-last-snapshot))))
      (tt-mirror--send proc snapshot))))

(defun tt-mirror--tick ()
  "Run one protected host tick, cancelling its timer after repeated errors."
  (condition-case err
      (prog1 (tt-mirror--tick-1)
        (setq tt-mirror--tick-errors 0
              tt-mirror--tick-error-reported nil))
    (error
     (setq tt-mirror--tick-errors (1+ tt-mirror--tick-errors))
     (unless tt-mirror--tick-error-reported
       (setq tt-mirror--tick-error-reported t)
       (message "tt-mirror: tick failed: %s" (error-message-string err)))
     (when (>= tt-mirror--tick-errors tt-mirror-tick-error-limit)
       ;; Stop serving altogether: with no snapshots the terminals would
       ;; show a frozen picture while their keys still ran here unseen.
       ;; `tt-mirror-stop' sends (:bye), so they detach and say so.
       (message "tt-mirror: %d tick failures in a row; stopped mirroring"
                tt-mirror--tick-errors)
       (tt-mirror-stop))
     nil)))

(defun tt-mirror--tick-1 ()
  "Offer the latest snapshot to clients and enforce client liveness."
  (when (and tt-mirror--clients (frame-live-p tt-mirror--frame))
    ;; phoneclient publishes only after write(2) completes; a very fast Emacs
    ;; command can reach post-command-hook just before the atomic rename.  The
    ;; delayed tick closes that race, under the same complete-input guard.
    (when (and (or (eq (selected-frame) tt-mirror--frame)
                   (eq last-event-frame tt-mirror--frame))
               (not (input-pending-p))
               (= (length (this-command-keys-vector)) 0))
      (tt-mirror--refresh-client-acks))
    (let ((snap (tt-mirror-snapshot tt-mirror--frame))
          (now (float-time)))
      (unless (equal-including-properties snap tt-mirror--last)
        (setq tt-mirror--last snap
              tt-mirror--seq (1+ tt-mirror--seq))
        (tt-mirror--record-snapshot snap))
      (dolist (c (copy-sequence tt-mirror--clients))
        (cond
         ((not (process-live-p c))
          (setq tt-mirror--clients (delq c tt-mirror--clients)))
         ((and (process-get c 'tt-mirror-outstanding)
               (> (- now (process-get c 'tt-mirror-outstanding-at))
                  tt-mirror-client-timeout))
          (delete-process c)
          (setq tt-mirror--clients (delq c tt-mirror--clients)))
         ((tt-mirror--slot-free-p c)
          (let ((client-snap (tt-mirror--client-snapshot c snap)))
            (cond
             ((not (equal-including-properties
                    client-snap (process-get c 'tt-mirror-last-snapshot)))
              (tt-mirror--send c client-snap))
             ((and (not (process-get c 'tt-mirror-outstanding))
                   (> (- now (or (process-get c 'tt-mirror-last-send) 0))
                      tt-mirror-heartbeat-interval))
              (tt-mirror--send-heartbeat c))))))))))

(defun tt-mirror--read-phoneclient-acks ()
  "Return phoneclient's tiny acknowledgement file as an id-to-number table."
  (let ((table (make-hash-table :test #'equal))
        (file tt-mirror--phoneclient-acks-file))
    (when (and file (file-readable-p file))
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (while (re-search-forward
                    "^\\([[:xdigit:]]\\{32\\}\\) \\([0-9]+\\)$" nil t)
              (puthash (downcase (match-string 1))
                       (string-to-number (match-string 2)) table)))
        (file-error nil)))
    table))

(defun tt-mirror--refresh-client-acks ()
  "Advance client acknowledgements from phoneclient's input state."
  (let ((acks (tt-mirror--read-phoneclient-acks)))
    (dolist (c tt-mirror--clients)
      (let* ((client-id (process-get c 'tt-mirror-client-id))
             (direct (and client-id (gethash client-id acks))))
        (process-put c 'tt-mirror-key-acked
                     (max (or (process-get c 'tt-mirror-key-acked) 0)
                          (or direct 0)))))))

(defun tt-mirror--after-command ()
  "After a command in the mirrored frame, send a snapshot without waiting.
The snapshot is taken from a timer so that redisplay, which moves
`window-start', has run first: `read_char' runs zero-delay timers before
it redisplays, so the delay is not zero."
  (when (and tt-mirror--clients
             (or (eq (selected-frame) tt-mirror--frame)
                 (eq last-event-frame tt-mirror--frame)))
    ;; This hook runs only after a complete command, never while Emacs is
    ;; waiting for the rest of a prefix key sequence.
    ;; If several messages were written before the command loop caught up,
    ;; do not acknowledge their highest number after only the first command.
    (unless (input-pending-p)
      (tt-mirror--refresh-client-acks))
    (when (and (timerp tt-mirror--timer) (not tt-mirror--tick-soon))
      (setq tt-mirror--tick-soon
            (run-at-time 0.005 nil
                         (lambda ()
                           (setq tt-mirror--tick-soon nil)
                           (tt-mirror--tick)))))))

(defun tt-mirror--accept (proc _msg)
  "Sentinel for the server: track new and closed connections."
  (if (process-live-p proc)
      (progn
        (set-process-query-on-exit-flag proc nil)
        ;; Keys and snapshots are small; Nagle would hold them back.
        (ignore-errors (set-network-process-option proc :nodelay t))
        (process-put proc 'tt-mirror-authenticated nil)
        (process-put
         proc 'tt-mirror-hello-timer
         (run-at-time
          tt-mirror-hello-timeout nil
          (lambda (client)
            (when (and (process-live-p client)
                       (not (process-get client 'tt-mirror-authenticated)))
              (delete-process client)))
          proc)))
    (let ((timer (process-get proc 'tt-mirror-hello-timer)))
      (when (timerp timer) (cancel-timer timer)))
    (when (equal (process-get proc 'tt-mirror-client-id)
                 tt-mirror--keyboard-owner)
      (setq tt-mirror--keyboard-owner nil)
      (message "tt-mirror: keyboard owner disconnected; grant a viewer explicitly"))
    (setq tt-mirror--clients (delq proc tt-mirror--clients))))

(defun tt-mirror--kill-terminal (original &rest args)
  "Stop mirroring from the mirrored frame; otherwise call ORIGINAL with ARGS."
  (if (eq (selected-frame) tt-mirror--frame)
      (tt-mirror-stop)
    (apply original args)))

(defun tt-mirror--suspend (original &rest args)
  "Refuse to suspend the mirror frame; otherwise call ORIGINAL with ARGS."
  (if (eq (selected-frame) tt-mirror--frame)
      (message "C-z: the mirror frame cannot be suspended")
    (apply original args)))

(defvar tt-mirror-browse-url-max-length 8192
  "Largest URL the host will hand to a mirror terminal.")

(defun tt-mirror--browse-url (original url &rest args)
  "Hand URL from the mirror frame to terminals; otherwise call ORIGINAL.
ARGS are the ordinary optional arguments to `browse-url'."
  (if (not (eq last-event-frame tt-mirror--frame))
      (apply original url args)
    (unless (and (stringp url)
                 (<= (length url) tt-mirror-browse-url-max-length))
      (user-error "tt-mirror: URL is not a bounded string"))
    (let ((wire (concat (prin1-to-string (list :browse url)) "\n")) sent)
      (dolist (client tt-mirror--clients)
        (when (and (process-live-p client)
                   (process-get client 'tt-mirror-authenticated))
          (condition-case nil
              (progn (process-send-string client wire) (setq sent t))
            (error nil))))
      (if sent
          (progn (message "tt-mirror: opening URL on the phone") url)
        (message "tt-mirror: no authenticated terminal to open URL")
        nil))))

(defun tt-mirror-serve (frame port)
  "Mirror FRAME to terminals connecting on localhost PORT."
  (tt-mirror--stop-serving)
  (tt-mirror--write-token port)
  ;; The tty menu bar line is not mirrored; drop it so the frame's lines
  ;; match what the terminal shows.
  (set-frame-parameter frame 'menu-bar-lines 0)
  (setq tt-mirror--frame frame
        tt-mirror--last nil
        tt-mirror--tick-errors 0
        tt-mirror--tick-error-reported nil
        tt-mirror--host-filter-error-reported nil
        tt-mirror--server
        (make-network-process :name "tt-mirror" :server t
                              :host 'local :service port
                              :family 'ipv4 :noquery t :coding 'utf-8
                              :sentinel #'tt-mirror--accept
                              :filter #'tt-mirror--host-filter)
        tt-mirror--timer (run-at-time 0 tt-mirror-interval #'tt-mirror--tick))
  (advice-add 'save-buffers-kill-terminal :around #'tt-mirror--kill-terminal)
  (advice-add 'suspend-frame :around #'tt-mirror--suspend)
  (advice-add 'browse-url :around #'tt-mirror--browse-url)
  (when (fboundp 'suspend-tty)
    (advice-add 'suspend-tty :around #'tt-mirror--suspend))
  (add-hook 'post-command-hook #'tt-mirror--after-command)
  tt-mirror--server)

(defun tt-mirror--stop-serving ()
  "Stop the snapshot service and detach all terminals."
  (tt-mirror-record-stop)
  (when tt-mirror--timer (cancel-timer tt-mirror--timer))
  (advice-remove 'save-buffers-kill-terminal #'tt-mirror--kill-terminal)
  (advice-remove 'suspend-frame #'tt-mirror--suspend)
  (advice-remove 'browse-url #'tt-mirror--browse-url)
  (when (fboundp 'suspend-tty)
    (advice-remove 'suspend-tty #'tt-mirror--suspend))
  (remove-hook 'post-command-hook #'tt-mirror--after-command)
  ;; Tell each terminal this is deliberate, so it detaches instead of
  ;; reconnecting to nothing (2026-12-14: run from the phone itself, the
  ;; stop left the phone retrying with its keys going nowhere).
  (dolist (c tt-mirror--clients)
    (ignore-errors (process-send-string c "(:bye)\n"))
    (ignore-errors (delete-process c)))
  (when tt-mirror--server (delete-process tt-mirror--server))
  (when tt-mirror--token-file
    (ignore-errors (delete-file tt-mirror--token-file)))
  (setq tt-mirror--timer nil tt-mirror--clients nil tt-mirror--server nil
        tt-mirror--token nil tt-mirror--token-file nil
        tt-mirror--keyboard-owner nil tt-mirror--keyboard-requests nil))

(defun tt-mirror-stop ()
  "Stop serving and stop an owned `phoneclient', if any."
  (interactive)
  (tt-mirror--stop-serving)
  (tt-mirror--stop-phoneclient))

;;;; Host side: a frame with its own terminal
;;;
;;; `tt-mirror-host-start' makes the mirrored frame itself, on a
;;; pseudo-terminal owned and drained by `phoneclient'.  The terminal sends
;;; encoded xterm bytes directly to that helper's authenticated input socket,
;;; so the frame's own command loop reads them without a Lisp filter selecting
;;; a frame.  Prompts, prefix keys and recursive edits behave as on a real tty.
;;; Modifiers a tty
;;; cannot encode (Super, Hyper, Alt, Shift on non-letters, Control on
;;; non-ASCII) go through Emacs's own `C-x @' prefixes, which
;;; `function-key-map' turns back into modifiers.

(defconst tt-mirror--phoneclient-program
  (expand-file-name "phoneclient"
                    (file-name-directory (or load-file-name
                                             buffer-file-name)))
  "The packaged helper that owns and drains the mirror pty.")

(defvar tt-mirror--phoneclient nil "The pty-owning helper process.")
(defvar tt-mirror--phoneclient-control nil "Its Unix control connection.")
(defvar tt-mirror--phoneclient-socket nil "Its Unix control socket path.")
(defvar tt-mirror--phoneclient-input-socket nil "Its authenticated input socket.")
(defvar tt-mirror--phoneclient-slave nil "Slave tty published at startup.")
(defvar tt-mirror--phoneclient-ready nil "Non-nil after it loads the host token.")
(defvar tt-mirror--phoneclient-starting nil)
(defvar tt-mirror--phoneclient-stopping nil)
(defvar tt-mirror--pty nil
  "Compatibility alias for `tt-mirror--phoneclient'.")
(defvar tt-mirror--mouse-terminal nil
  "Mirror tty terminal on which xterm mouse decoding was installed.")

(defun tt-mirror-phoneclient-socket (port)
  "Return the private `phoneclient' control socket for PORT."
  (expand-file-name (format "%d.ctl" port)
                    (file-name-as-directory tt-mirror-cache-directory)))

(defun tt-mirror-phoneclient-input-socket (port)
  "Return the authenticated `phoneclient' input socket for PORT."
  (expand-file-name (format "%d.input.sock" port)
                    (file-name-as-directory tt-mirror-cache-directory)))

(defun tt-mirror-phoneclient-acks-file (port)
  "Return the `phoneclient' written-key state file for PORT."
  (expand-file-name (format "%d.acks" port)
                    (file-name-as-directory tt-mirror-cache-directory)))

(defun tt-mirror--phoneclient-filter (proc string)
  "Read the slave tty name and readiness lines published by PROC."
  (let ((text (concat (or (process-get proc 'partial) "") string)))
    (while (string-match "\\`\\([^\n]+\\)\n" text)
      (let ((line (match-string 1 text)))
        (if tt-mirror--phoneclient-slave
            (when (equal line "READY") (setq tt-mirror--phoneclient-ready t))
          (setq tt-mirror--phoneclient-slave line)))
      (setq text (substring text (match-end 0))))
    (process-put proc 'partial text)))

(defun tt-mirror--phoneclient-sentinel (proc event)
  "Tear down the mirror when its pty owner PROC exits unexpectedly."
  (when (and (eq proc tt-mirror--phoneclient)
             (not (process-live-p proc))
             (not tt-mirror--phoneclient-stopping)
             (not tt-mirror--phoneclient-starting))
    (message "tt-mirror: phoneclient exited (%s); stopped mirroring"
             (string-trim event))
    (tt-mirror-stop)))

(defun tt-mirror--control-sentinel (proc event)
  "Stop mirroring when the control connection PROC to `phoneclient' closes.
Otherwise keys would be dropped without a word while snapshots go on;
phoneclient closes it when its bounded key queue overflows."
  (when (and (eq proc tt-mirror--phoneclient-control)
             (not (process-live-p proc))
             (not tt-mirror--phoneclient-stopping)
             (not tt-mirror--phoneclient-starting))
    (message "tt-mirror: phoneclient closed the key channel (%s); stopped mirroring"
             (string-trim event))
    (tt-mirror-stop)))

(defun tt-mirror--stop-phoneclient ()
  "Stop exactly the owned helper and remove its frame and socket."
  (let ((proc tt-mirror--phoneclient)
        (control tt-mirror--phoneclient-control)
        (socket tt-mirror--phoneclient-socket)
        (input-socket tt-mirror--phoneclient-input-socket)
        (acks-file tt-mirror--phoneclient-acks-file)
        (tt-mirror--phoneclient-stopping t))
    (when tt-mirror--mouse-terminal
      (ignore-errors
        (require 'xt-mouse)
        (turn-off-xterm-mouse-tracking-on-terminal tt-mirror--mouse-terminal))
      (setq tt-mirror--mouse-terminal nil))
    (when (frame-live-p tt-mirror--frame)
      (ignore-errors (delete-frame tt-mirror--frame t)))
    (when (process-live-p control)
      (ignore-errors (delete-process control)))
    ;; EOF is the helper's normal lifetime signal.  Kill only this recorded
    ;; child if it does not finish its cleanup promptly.
    (when (process-live-p proc)
      (ignore-errors (process-send-eof proc))
      (let ((until (+ (float-time) 1.0)))
        (while (and (process-live-p proc) (< (float-time) until))
          (accept-process-output proc 0.05)))
      (when (process-live-p proc)
        (ignore-errors (delete-process proc))))
    (when socket (ignore-errors (delete-file socket)))
    (when input-socket (ignore-errors (delete-file input-socket)))
    (when acks-file (ignore-errors (delete-file acks-file)))
    (setq tt-mirror--frame nil
          tt-mirror--phoneclient nil tt-mirror--pty nil
          tt-mirror--phoneclient-control nil
          tt-mirror--phoneclient-socket nil
          tt-mirror--phoneclient-input-socket nil
          tt-mirror--phoneclient-acks-file nil
          tt-mirror--phoneclient-slave nil
          tt-mirror--phoneclient-ready nil)))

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
              (modify-other (and ctrl (not ctrl-char)))
              (xterm-mods (and modify-other
                               (+ 1 (if (memq 'shift mods) 1 0)
                                  (if (memq 'meta mods) 2 0) 4)))
              (rest (cl-set-difference
                     mods (if modify-other '(shift meta control)
                            (if ctrl-char '(control meta) '(meta)))))
              (meta (memq 'meta mods)))
         (concat (tt-mirror--modifier-prefixes rest)
                 (cond (modify-other
                        (format "\e[27;%d;%d~" xterm-mods c))
                       (t (concat (if meta "\e" "")
                                  (string (or ctrl-char c))))))))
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

(defun tt-mirror--valid-event-p (event)
  "Return non-nil when EVENT has a supported shape and can be encoded."
  (and (or (integerp event) (and (symbolp event) event))
       (condition-case nil
           (> (length (tt-mirror-encode event)) 0)
         (error nil))))

(defun tt-mirror--hex-bytes (string)
  "Return the bytes in unibyte STRING as lowercase hexadecimal."
  (mapconcat (lambda (byte) (format "%02x" byte)) string ""))

(defun tt-mirror--host-line (proc line)
  "Validate and dispatch one complete LINE received from PROC."
  (let* ((parsed (ignore-errors (read-from-string line)))
         (msg (car-safe parsed))
         (complete (and parsed
                        (string-match-p "\\`[[:space:]]*\\'"
                                        (substring line (cdr parsed))))))
    (if (not (process-get proc 'tt-mirror-authenticated))
        (if (and complete (proper-list-p msg)
                 (or (= (length msg) 2)
                     (and (= (length msg) 4)
                          (eq (nth 2 msg) :client)
                          (stringp (nth 3 msg))
                          (string-match-p "\\`[[:xdigit:]]\\{32\\}\\'"
                                          (nth 3 msg))))
                 (eq (car msg) :hello)
                 (tt-mirror--same-token-p (cadr msg) tt-mirror--token))
            (progn
              (process-put proc 'tt-mirror-authenticated t)
              (let ((timer (process-get proc 'tt-mirror-hello-timer)))
                (when (timerp timer) (cancel-timer timer))
                (process-put proc 'tt-mirror-hello-timer nil))
              (process-put proc 'tt-mirror-client-id
                           (and (= (length msg) 4) (downcase (nth 3 msg))))
              (process-put proc 'tt-mirror-next-seq 0)
              (process-put proc 'tt-mirror-outstanding nil)
              (process-put proc 'tt-mirror-last-snapshot nil)
              (process-put proc 'tt-mirror-acked-snapshot nil)
              (process-put proc 'tt-mirror-acked-snapshot-seq nil)
              (process-put proc 'tt-mirror-last-send (float-time))
              (process-put proc 'tt-mirror-key-acked 0)
              (push proc tt-mirror--clients)
              (when (and (not tt-mirror--keyboard-owner)
                         (process-get proc 'tt-mirror-client-id))
                (setq tt-mirror--keyboard-owner
                      (process-get proc 'tt-mirror-client-id)))
              (tt-mirror--publish-keyboard-owner)
              (when (frame-live-p tt-mirror--frame)
                (tt-mirror--offer proc (tt-mirror-snapshot tt-mirror--frame))))
          (delete-process proc))
      (when (and complete (proper-list-p msg))
        (pcase (car-safe msg)
          (:got
           (when (and (= (length msg) 2) (integerp (cadr msg))
                      (process-get proc 'tt-mirror-outstanding)
                      (= (cadr msg) (process-get proc 'tt-mirror-outstanding)))
             (when (and (= (cadr msg) (or (process-get proc 'tt-mirror-sent-seq) -1))
                        (process-get proc 'tt-mirror-sent-snapshot))
               (process-put proc 'tt-mirror-acked-snapshot
                            (process-get proc 'tt-mirror-sent-snapshot))
               (process-put proc 'tt-mirror-acked-snapshot-seq (cadr msg)))
             (process-put proc 'tt-mirror-outstanding nil)
             (process-put proc 'tt-mirror-heartbeat-outstanding nil)
             (process-put proc 'tt-mirror-outstanding-at nil)
             (when tt-mirror--last (tt-mirror--offer proc tt-mirror--last))))
          (:resync
           (when (and (= (length msg) 2) (integerp (cadr msg)))
             (process-put proc 'tt-mirror-outstanding nil)
             (process-put proc 'tt-mirror-outstanding-at nil)
             (process-put proc 'tt-mirror-acked-snapshot nil)
             (process-put proc 'tt-mirror-acked-snapshot-seq nil)
             (process-put proc 'tt-mirror-last-snapshot nil)
             (when tt-mirror--last (tt-mirror--offer proc tt-mirror--last))))
          ;; Pre-D1d terminals sent keys on the snapshot connection.  Ignore
          ;; them: accepting them would put frame selection back in this
          ;; network filter and make unrelated running Lisp change frames.
          (:key nil)
          (:ping
           (when (and (= (length msg) 2) (numberp (cadr msg)))
             (process-send-string proc (format "(:pong %S)\n" (cadr msg)))))
          (:request-keyboard
           (let ((id (process-get proc 'tt-mirror-client-id)))
             (when (and (= (length msg) 1) id
                        (not (equal id tt-mirror--keyboard-owner)))
               (cl-pushnew id tt-mirror--keyboard-requests :test #'equal)
               (message "tt-mirror: viewer %s requests the keyboard; run M-x tt-mirror-grant-keyboard"
                        id))))
          (:size
           (let ((cols (plist-get msg :cols)) (lines (plist-get msg :lines)))
             (when (and (= (length msg) 6) (integerp cols) (integerp lines)
                        (<= 1 cols 1000) (<= 1 lines 1000))
               (tt-mirror--resize cols lines)))))))))

(defun tt-mirror--host-filter (proc string)
  "Commit complete lines from STRING, then safely dispatch each one."
  (let ((buf (concat (or (process-get proc 'partial) "") string)) lines)
    (while (string-match "\n" buf)
      (push (substring buf 0 (match-beginning 0)) lines)
      (setq buf (substring buf (match-end 0))))
    ;; Preserve the remainder before a handler can signal.
    (when (process-live-p proc) (process-put proc 'partial buf))
    (dolist (line (nreverse lines))
      (when (process-live-p proc)
        (condition-case err
            (tt-mirror--host-line proc line)
          (error
           (unless tt-mirror--host-filter-error-reported
             (setq tt-mirror--host-filter-error-reported t)
             (message "tt-mirror: host input failed: %s"
                      (error-message-string err)))))))))

(defun tt-mirror-host-start (port &optional cols lines)
  "Make a frame on a pseudo-terminal owned by `phoneclient' and mirror it.
The frame is COLS by LINES (default 80 by 30) and is not selected.

The helper continuously drains frame output so a busy redisplay cannot
fill the pty.  The frame is made with `make-frame' on the helper's slave
tty rather than with `emacsclient -t', which would select it on arrival."
  (interactive (list (read-number "Port: " tt-mirror-default-port)))
  (tt-mirror-host-stop)
  (let* ((cols (or cols 80)) (lines (or lines 30))
         (socket (tt-mirror-phoneclient-socket port))
         (input-socket (tt-mirror-phoneclient-input-socket port))
         (acks-file (tt-mirror-phoneclient-acks-file port))
         (token-file (expand-file-name (tt-mirror-token-file port)))
         (proc nil) (frame nil) (stage "phoneclient executable")
         (tt-mirror--phoneclient-starting t))
    (condition-case err
        (progn
          (unless (file-executable-p tt-mirror--phoneclient-program)
            (error "not executable: %s" tt-mirror--phoneclient-program))
          (setq stage "phoneclient launch")
          (setq tt-mirror--phoneclient-slave nil
                tt-mirror--phoneclient-ready nil
                tt-mirror--phoneclient-socket socket
                tt-mirror--phoneclient-input-socket input-socket
                tt-mirror--phoneclient-acks-file acks-file
                proc (make-process
                      :name "tt-mirror-phoneclient"
                      :command (list tt-mirror--phoneclient-program
                                     "--socket" socket
                                     "--input-socket" input-socket
                                     "--acks" acks-file
                                     "--token-file" token-file
                                     "--cols" (number-to-string cols)
                                     "--lines" (number-to-string lines)
                                     "--emacs-pid" (number-to-string (emacs-pid))
                                     "--hello-timeout"
                                     (number-to-string tt-mirror-hello-timeout))
                      :connection-type 'pipe :coding 'binary :noquery t
                      :filter #'tt-mirror--phoneclient-filter
                      :sentinel #'tt-mirror--phoneclient-sentinel)
                tt-mirror--phoneclient proc tt-mirror--pty proc)
          (setq stage "slave tty publication")
          (let ((until (+ (float-time) 5.0)))
            (while (and (process-live-p proc)
                        (not tt-mirror--phoneclient-slave)
                        (< (float-time) until))
              (accept-process-output proc 0.05)))
          (unless (and (process-live-p proc) tt-mirror--phoneclient-slave)
            (error "phoneclient did not publish a slave tty"))
          (let ((default-minibuffer-frame nil))
            (setq stage "tty frame creation")
            (setq frame (make-frame `((window-system . nil)
                                      (tty . ,tt-mirror--phoneclient-slave)
                                      (tty-type . "xterm-256color")
                                      (name . "tt-mirror")))))
          (setq stage "tty mouse decoding")
          (require 'xt-mouse)
          ;; Install the decoder only on the private mirror terminal.  The
          ;; global minor mode would also change Joe's desk terminals.
          (let ((xterm-mouse-mode t))
            (turn-on-xterm-mouse-tracking-on-terminal (frame-terminal frame)))
          (setq tt-mirror--mouse-terminal (frame-terminal frame))
          (setq stage "control socket connection")
          (setq tt-mirror--phoneclient-control
                (make-network-process
                 :name "tt-mirror-phoneclient-control"
                 :family 'local :service socket :coding 'binary :noquery t
                 :sentinel #'tt-mirror--control-sentinel))
          (set-process-query-on-exit-flag tt-mirror--phoneclient-control nil)
          (setq stage "snapshot port listen")
          (tt-mirror-serve frame port)
          ;; `tt-mirror-serve' has now created the token file atomically.
          (setq stage "token handoff")
          (process-send-string proc "READY\n")
          (let ((until (+ (float-time) 5.0)))
            (while (and (process-live-p proc)
                        (not tt-mirror--phoneclient-ready)
                        (< (float-time) until))
              (accept-process-output proc 0.05)))
          (unless (and (process-live-p proc) tt-mirror--phoneclient-ready)
            (error "phoneclient did not load the mirror token"))
          (setq stage "input socket publication")
          (let ((probe (make-network-process
                        :name "tt-mirror-phoneclient-input-probe"
                        :family 'local :service input-socket
                        :coding 'binary :noquery t)))
            (delete-process probe))
          (setq tt-mirror--phoneclient-starting nil)
          frame)
      (error
       (setq tt-mirror--phoneclient-starting nil)
       (tt-mirror-host-stop)
       (error "tt-mirror host start failed at %s: %s"
              stage (error-message-string err))))))

(defun tt-mirror--resize (cols lines)
  "Make the host frame COLS by LINES.
The pty owner applies TIOCSWINSZ and sends SIGWINCH back to Emacs."
  (when (process-live-p tt-mirror--phoneclient-control)
    (process-send-string tt-mirror--phoneclient-control
                         (format "SIZE %d %d\n" cols lines))))

(defun tt-mirror-host-stop ()
  "Stop serving and delete the host frame and its `phoneclient'."
  (interactive)
  (tt-mirror-stop))

;;;; Terminal side

(defvar tt-mirror--connection nil "The connection to the host.")
(defvar tt-mirror--want nil "Non-nil while `tt-mirror-start' should keep things up.")
(defvar tt-mirror--local-window nil
  "Most recently used phone-local window while mirroring.")
(defvar tt-mirror--local-c-bracket-binding nil
  "Binding C-] had before mirror view navigation was enabled.")
(defvar tt-mirror--saved-buffer nil
  "Phone-local buffer replaced by the mirror, restored on quitting.")
(defvar tt-mirror--connected nil "Non-nil after the first snapshot arrives.")
(defvar tt-mirror--keyboard-role nil "This terminal's current host input role.")
(defvar tt-mirror--queued-events nil "Events typed while reconnecting, oldest first.")
(defvar tt-mirror-input-queue-limit 256
  "Maximum events retained while a terminal connection is coming up.")

(defvar tt-mirror--partial "" "Unparsed input from the host.")
(defvar tt-mirror-last-snapshot nil "The last snapshot received.")
(defvar tt-mirror--last-snapshot-seq nil
  "Sequence number of `tt-mirror-last-snapshot', for delta validation.")

(defun tt-mirror--send-snapshot-control (proc text)
  "Send terminal snapshot-channel control TEXT to PROC."
  (if (functionp proc) (funcall proc text) (process-send-string proc text)))

(defun tt-mirror--accept-snapshot-message (msg proc)
  "Return the full snapshot represented by MSG, or request resync on PROC.
A delta is accepted only when its named base is the last full picture this
terminal reconstructed."
  (let ((seq (plist-get msg :seq)))
    (if (not (plist-get msg :delta))
        msg
      (let ((base (plist-get msg :base)))
        (if (and (integerp seq) (integerp base)
                 tt-mirror-last-snapshot
                 (equal base tt-mirror--last-snapshot-seq))
            (let ((full (tt-mirror--apply-snapshot-delta
                         tt-mirror-last-snapshot msg)))
              (setq full (plist-put full :seq seq))
              (setq full (plist-put full :base nil))
              (setq full (plist-put full :delta nil))
              full)
          (tt-mirror--send-snapshot-control proc (format "(:resync %S)\n" base))
          nil)))))

(defun tt-mirror--fit (string width)
  "STRING cut or padded with spaces to exactly WIDTH columns."
  (truncate-string-to-width string width nil ?\s))

(defun tt-mirror--cut (row width truncate)
  "ROW fitted to WIDTH; when TRUNCATE and ROW is too long, end it in `$'.
That is how a tty marks a line cut at the window's edge."
  (if (and truncate (> (string-width row) width))
      (concat (truncate-string-to-width row (1- width) nil ?\s) "$")
    (tt-mirror--fit row width)))

(defun tt-mirror--line-number-gutter (entry width)
  "Render line-number ENTRY in a gutter WIDTH columns wide."
  (when width
    (let ((text (if entry
                    (format (format "%%%dd " (max 1 (1- width))) (car entry))
                  (make-string width ?\s))))
      (add-face-text-property 0 (length text)
                              (if (cdr-safe entry)
                                  'line-number-current-line
                                'line-number)
                              t text)
      text)))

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
                   (rows (plist-get w :rows))
                   (line-numbers (plist-get w :line-numbers))
                   (line-number-width (plist-get w :line-number-width))
                   (tab (plist-get w :tab-line))
                   (header (plist-get w :header-line))
                   (mode (plist-get w :mode-line-present))
                   (text-top (+ top (if tab 1 0) (if header 1 0)))
                   (text-bottom (- bottom (if mode 1 0))))
        (cl-loop for (face . chrome)
                 in (delq nil (list (and tab (cons 'tab-line tab))
                                    (and header (cons 'header-line header))))
                 for line from top
                 do (let ((fitted (tt-mirror--fit chrome body-width)))
                      (add-face-text-property 0 (length fitted) face t fitted)
                      (aset segs line
                            (cons (cons left
                                        (concat fitted (if divider "|" "")))
                                  (aref segs line)))))
        (cl-loop for line from text-top below text-bottom
                 for i from 0
                 do (let ((row (concat
                                (or (tt-mirror--line-number-gutter
                                     (nth i line-numbers) line-number-width)
                                    "")
                                (or (nth i rows) ""))))
                      (aset segs line
                          (cons (cons left
                                      (concat (tt-mirror--cut row
                                                              body-width
                                                              (plist-get w :truncate))
                                              (if divider "|" "")))
                                (aref segs line)))))
        (when mode
          (let ((ml (tt-mirror--fit (or (plist-get w :mode-line) "") width)))
            (add-face-text-property 0 (length ml) 'mode-line t ml)
            (aset segs (1- bottom)
                  (cons (cons left ml) (aref segs (1- bottom))))))
        (when (and (plist-get w :selected) (plist-get w :point-row))
          (setq cursor-line (+ text-top (plist-get w :point-row))
                cursor-col (+ left (or line-number-width 0)
                              (plist-get w :point-col))))))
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

(defface tt-mirror-prediction '((t :underline t))
  "Face for locally echoed keys the host is slow to confirm.")

(defvar tt-mirror-prediction-flag-delay '(0.3 . 1.0)
  "When to underline a locally echoed key the host has not confirmed.
A guess is underlined once it is older than twice the usual time the
host takes to confirm a key, kept within (MIN . MAX) seconds.  As in
mosh, guesses normally show as plain text, and the underline means the
network is slower than usual.")

(defvar tt-mirror--confirm-time nil
  "Smoothed seconds from sending a key to the host confirming it.")

(defvar tt-mirror-predict t
  "Non-nil means predict advertised editing keys before the host answers.
Like mosh's local echo: the next snapshot from the host replaces the
guess.  Only keys whose current host binding has known semantics are used.")

(defvar tt-mirror--sent 0 "Keys sent to the host on this connection.")
(defvar tt-mirror--predictions nil
  "Guesses not yet read by the host: list of (INDEX OPERATION TIME).")
(defvar tt-mirror--hold 0
  "Do not echo until the host has read this many keys.
Set when a key that cannot be predicted is sent: what it does to the
buffer is unknown until the host says.")
(defvar tt-mirror--pings nil "Round-trip times in ms, newest first.")
(defvar tt-mirror-line-mode-idle-delay 0.6
  "Seconds of local prompt inactivity before line mode updates the host.")
(defvar tt-mirror--line-edit nil
  "Terminal-local prompt edit state, or nil.")
(defvar tt-mirror--line-edit-timer nil
  "Timer which flushes `tt-mirror--line-edit' to the host.")

(defvar-local tt-mirror--shown nil
  "Vector of the lines last drawn, for redrawing only what changed.")
(defvar-local tt-mirror--shown-tick nil
  "`buffer-modified-tick' when `tt-mirror--shown' was last right.")

(defun tt-mirror--wrap (text width)
  "Split TEXT into screen rows WIDTH columns wide, as a tty wraps them.
A row that continues ends in a backslash in the last column.  Return a
list of (ROW . START), START being ROW's offset in TEXT.
WIDTH must be positive.  When one character fills or exceeds WIDTH, it
occupies a row without a continuation mark so wrapping always advances."
  (unless (and (integerp width) (> width 0))
    (error "tt-mirror: wrap width must be a positive integer"))
  (let ((rows nil) (offset 0))
    (dolist (line (split-string text "\n"))
      (let ((rest line))
        (while (> (string-width rest) width)
          (let* ((head (truncate-string-to-width rest (max 0 (1- width))))
                 (head (if (string-empty-p head) (substring rest 0 1) head))
                 (mark (if (<= (1+ (string-width head)) width) "\\" "")))
            (push (cons (concat head mark) offset) rows)
            (setq offset (+ offset (length head))
                  rest (substring rest (length head)))))
        (push (cons rest offset) rows)
        (setq offset (+ offset (length rest) 1))))
    (nreverse rows)))

(defun tt-mirror--lines (snap)
  "Return (LINES POINT-LINE POINT-COL IN-MINI) for SNAP, minibuffer included.
POINT-COL is a display column on the frame lines and a character index
on a minibuffer line.  The bottom area is wrapped into as many rows as
the host's minibuffer window has, so the lines fill the frame exactly."
  (pcase-let ((`(,lines ,cline ,ccol) (tt-mirror--compose snap)))
    (let* ((mini (plist-get snap :minibuffer))
           (echo (plist-get snap :echo))
           (bottom (if (plist-get snap :minibuffer-active) mini
                     (if (string-empty-p echo) mini echo)))
           (width (or (car (plist-get snap :size)) 80))
           (rows (tt-mirror--wrap bottom width))
           (want (or (plist-get snap :mini-rows) (length rows)))
           (n (length lines))
           (in-mini (plist-get snap :minibuffer-selected)))
      ;; Which row the cursor is on, if it is in the minibuffer.
      (let ((prow (and in-mini
                       (let ((pt (plist-get snap :minibuffer-point)) (i 0) (hit 0))
                         (dolist (r rows) (when (>= pt (cdr r)) (setq hit i))
                                 (setq i (1+ i)))
                         hit))))
        ;; Show WANT rows: from the top for a message; for a prompt, the
        ;; ones that end with the cursor's row, as the host scrolls them.
        (let ((first (if (and prow (>= prow want)) (1+ (- prow want)) 0)))
          (setq rows (seq-take (nthcdr first rows) want))
          (when prow (setq prow (- prow first))))
        (while (< (length rows) want) (setq rows (append rows (list (cons "" 0)))))
        (when in-mini
          (let ((r (nth prow rows)))
            (setq cline (+ n prow)
                  ccol (min (- (plist-get snap :minibuffer-point) (cdr r))
                            (length (car r))))))
        (list (vconcat lines (mapcar #'car rows)) cline ccol in-mini)))))

(defun tt-mirror--draw-lines (new)
  "Make the buffer show the strings in vector NEW, one per line.
Only lines that differ from the last drawing are replaced, so redisplay
redraws only those."
  (let ((old tt-mirror--shown))
    (if (and old (= (length old) (length new))
             (eq tt-mirror--shown-tick (buffer-modified-tick)))
        (save-excursion
          (goto-char (point-min))
          (dotimes (i (length new))
            (unless (equal-including-properties (aref old i) (aref new i))
              (delete-region (point) (line-end-position))
              (insert (aref new i))
              (forward-line 0))
            (forward-line 1)))
      (erase-buffer)
      (insert (mapconcat #'identity new "\n")))
    (setq tt-mirror--shown new
          tt-mirror--shown-tick (buffer-modified-tick))))

(defun tt-mirror--flag-after ()
  "Seconds after which an unconfirmed guess is underlined."
  (let ((lo (car tt-mirror-prediction-flag-delay))
        (hi (cdr tt-mirror-prediction-flag-delay)))
    (min hi (max lo (* 2 (or tt-mirror--confirm-time lo))))))

(defvar tt-mirror--flag-timer nil)

(defun tt-mirror--flag-late ()
  "Redraw so that guesses now overdue are underlined."
  (setq tt-mirror--flag-timer nil)
  (when (and tt-mirror--predictions tt-mirror-last-snapshot)
    (tt-mirror-render tt-mirror-last-snapshot)))

(defun tt-mirror--apply-prediction (operation face)
  "Apply one local echo OPERATION at point, using FACE for inserted text."
  (pcase operation
    (`(:insert ,char)
     (insert (propertize (string char) 'tt-mirror-prediction t 'face face)))
    (:backward-delete
     (when (> (point) (line-beginning-position)) (delete-char -1)))
    (:backward-char
     (when (> (point) (line-beginning-position)) (backward-char)))
    (:forward-char
     (when (< (point) (line-end-position)) (forward-char)))
    (:beginning-of-line (goto-char (line-beginning-position)))
    (:end-of-line (goto-char (line-end-position)))
    (:backward-word
     (let ((limit (line-beginning-position)))
       (condition-case nil (backward-word) (error (goto-char limit)))
       (when (< (point) limit) (goto-char limit))))
    (:forward-word
     (let ((limit (line-end-position)))
       (condition-case nil (forward-word) (error (goto-char limit)))
       (when (> (point) limit) (goto-char limit))))))

(defun tt-mirror--show-predictions ()
  "Apply pending predictions at point, leaving point at the guessed cursor.
Inserted guesses carry `tt-mirror-prediction' and become underlined when the
host is late; motion and deletion are visible through the cursor or text."
  (when tt-mirror--predictions
    (let ((line (count-lines (point-min) (line-beginning-position)))
          (now (float-time))
          (after (tt-mirror--flag-after))
          (pending nil))
      (dolist (p (reverse tt-mirror--predictions))
        (let ((late (>= (- now (nth 2 p)) after)))
          (when (eq (car-safe (nth 1 p)) :insert)
            (unless late (setq pending t)))
          (tt-mirror--apply-prediction
           (nth 1 p) (and late 'tt-mirror-prediction))))
      (when (and pending (not tt-mirror--flag-timer))
        (setq tt-mirror--flag-timer
              (run-at-time after nil #'tt-mirror--flag-late)))
      ;; That line no longer matches what was drawn: redraw it next time.
      (when (< line (length tt-mirror--shown))
        (aset tt-mirror--shown line nil))
      (setq tt-mirror--shown-tick (buffer-modified-tick)))))

(defun tt-mirror--fallback-table ()
  "A display table showing undisplayable line-drawing characters in ASCII.
The host draws rules and boxes with U+2500..U+259F; a font without them
\(Droid Sans Mono, the Android default) shows each as a box with its
code in it.  As a plain tty would, show - | + # instead.  Only
characters this Emacs cannot display are mapped."
  (let ((table (make-display-table)))
    (dotimes (i (- #x25A0 #x2500))
      (let ((c (+ #x2500 i)))
        (unless (char-displayable-p c)
          (aset table c
                (vector
                 (cond ((>= c #x2580) ?#)
                       ((memq c '(#x2500 #x2501 #x2504 #x2505 #x2508 #x2509
                                  #x254C #x254D #x2550 #x2574 #x2576 #x2578
                                  #x257A #x257C #x257E))
                        ?-)
                       ((memq c '(#x2502 #x2503 #x2506 #x2507 #x250A #x250B
                                  #x254E #x254F #x2551 #x2575 #x2577 #x2579
                                  #x257B #x257D #x257F))
                        ?|)
                       (t ?+)))))))
    table))

(defun tt-mirror--place-point ()
  "Show this buffer's point in its windows, anchored at the top."
  (dolist (w (get-buffer-window-list (current-buffer) nil t))
    (set-window-point w (point))
    (set-window-start w (point-min) t)))

(defvar tt-mirror-own-minibuffer 'graphic
  "Where the host's bottom line (minibuffer or echo area) is shown.
Non-nil: in this Emacs's own minibuffer window, so the screen has one
minibuffer line, as a terminal does, rather than the mirrored one plus
this Emacs's own.  The symbol `graphic' means only when *tt-mirror* is
on a graphical frame.  nil: as the last line of *tt-mirror*.")

(defvar tt-mirror--cursor-in-mini nil
  "Non-nil when the host's cursor is drawn in the local minibuffer window.")
(defvar-local tt-mirror--cursor-ov nil
  "Overlay drawing the host's cursor in this buffer.
The host's cursor is drawn, not shown with point: with long lines
truncated, point near the right edge makes Emacs scroll the window
sideways (`hscroll-margin', 5 columns; global in C, so it cannot be
turned off for one buffer), and the whole mirror jumped left by a third
of its width (2026-12-14).  Point stays at the start of the line.")

(defun tt-mirror--cursor-pos ()
  "Where the host's cursor is drawn in this buffer, or nil."
  (and (overlayp tt-mirror--cursor-ov) (overlay-buffer tt-mirror--cursor-ov)
       (overlay-start tt-mirror--cursor-ov)))

(defun tt-mirror--own-mini-window ()
  "The local minibuffer window that shows the host's bottom line, or nil."
  (let* ((w (get-buffer-window "*tt-mirror*" t))
         (frame (if w (window-frame w) (selected-frame)))
         (mw (minibuffer-window frame)))
    (and (if (eq tt-mirror-own-minibuffer 'graphic)
             (and w (display-graphic-p frame))
           tt-mirror-own-minibuffer)
         ;; While a local prompt is open there, it keeps the window.
         (not (minibuffer-window-active-p mw))
         mw)))

(defun tt-mirror--cursor-at (pos)
  "Draw the host's cursor at POS in this buffer."
  (unless (and (overlayp tt-mirror--cursor-ov) (overlay-buffer tt-mirror--cursor-ov))
    (setq tt-mirror--cursor-ov (make-overlay 1 1 nil t t)))
  (let ((ov tt-mirror--cursor-ov)
        (cursor '(:inverse-video t)))
    (if (< pos (point-max))
        (progn (move-overlay ov pos (1+ pos) (current-buffer))
               (overlay-put ov 'face cursor)
               (overlay-put ov 'after-string nil))
      (move-overlay ov pos pos (current-buffer))
      (overlay-put ov 'face nil)
      (overlay-put ov 'after-string (propertize " " 'face cursor)))))

(defun tt-mirror--draw-mini (mw text col)
  "Show TEXT in local minibuffer window MW, with the cursor at COL if non-nil."
  (let ((buf (get-buffer-create " *tt-mirror-mini*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (setq-local truncate-lines t)
        (erase-buffer)
        (insert text)
        (if (not col)
            (when (overlayp tt-mirror--cursor-ov)
              (delete-overlay tt-mirror--cursor-ov))
          (goto-char (min (point-max) (+ (point-min) col)))
          (tt-mirror--show-predictions)
          (tt-mirror--cursor-at (point)))))
    (unless (eq (window-buffer mw) buf)
      (set-window-buffer mw buf))))

(defun tt-mirror-render (snap)
  "Draw SNAP into the buffer *tt-mirror*.
The host's bottom line goes to the local minibuffer window instead when
`tt-mirror-own-minibuffer' says so."
  (let ((acked (or (plist-get snap :acked) 0))
        (now (float-time))
        (mw (tt-mirror--own-mini-window)))
    (tt-mirror--line-edit-reconcile snap)
    ;; Predictions the host has now read are in the snapshot itself.
    ;; The newest one confirmed says how long the host takes.
    (let ((done (seq-find (lambda (p) (<= (nth 0 p) acked))
                          tt-mirror--predictions)))
      (when done
        (let ((took (- now (nth 2 done))))
          (setq tt-mirror--confirm-time
                (if tt-mirror--confirm-time
                    (+ (* 0.875 tt-mirror--confirm-time) (* 0.125 took))
                  took)))))
    ;; A guess older than two seconds was wrong; drop it.
    (setq tt-mirror--predictions
          (seq-filter (lambda (p) (and (> (nth 0 p) acked)
                                       (< (- now (nth 2 p)) 2.0)))
                      tt-mirror--predictions))
    (pcase-let ((`(,lines ,cline ,ccol ,in-mini) (tt-mirror--lines snap)))
      ;; In the minibuffer the cursor is a character offset across its
      ;; lines; make it a line and a character on that line.
      (let ((cl cline) (cc ccol))
        (when (and cline in-mini)
          (while (and (< (1+ cl) (length lines))
                      (> cc (length (aref lines cl))))
            (setq cc (- cc (length (aref lines cl)) 1)
                  cl (1+ cl))))
        (let* ((last (1- (length lines)))
               (body (if mw (seq-subseq lines 0 last) lines))
               (in-own-mini (and mw cline (= cl last))))
          (setq tt-mirror--cursor-in-mini in-own-mini)
          (with-current-buffer (get-buffer-create "*tt-mirror*")
            (let ((inhibit-read-only t))
              (tt-mirror--draw-lines body)
              (setq-local mode-line-format nil
                          truncate-lines t
                          cursor-in-non-selected-windows nil)
              (unless buffer-display-table
                (setq buffer-display-table (tt-mirror--fallback-table)))
              ;; The host's cursor is an overlay; this buffer's own
              ;; cursor is hidden (see `tt-mirror--cursor-ov').
              (setq-local cursor-type nil)
              (goto-char (point-min))
              (if (and cline (not in-own-mini))
                  (progn
                    (forward-line cl)
                    (if in-mini
                        (forward-char (min cc (- (line-end-position) (point))))
                      (move-to-column cc))
                    (tt-mirror--show-predictions)
                    (tt-mirror--cursor-at (point))
                    (forward-line 0))
                (when (overlayp tt-mirror--cursor-ov)
                  (delete-overlay tt-mirror--cursor-ov)))
              (tt-mirror--place-point)
              (setq buffer-read-only t)))
          (when mw
            (tt-mirror--draw-mini mw (aref lines last)
                                  (and in-own-mini cc)))
          (tt-mirror--line-edit-refresh))))))

(defun tt-mirror-replay (file &optional timed)
  "Replay snapshots from recording FILE through `tt-mirror-render'.
With TIMED non-nil, preserve recorded intervals; otherwise render them as fast
as possible, which is useful for deterministic layout regression tests."
  (interactive "fRecording: \nP")
  (let (records)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (< (point) (point-max))
        (skip-chars-forward " \t\r\n")
        (cond
         ((eobp))
         ((eq (char-after) ?\;) (forward-line 1))
         (t
          (let* ((read-result (read-from-string
                               (buffer-substring (point) (point-max))))
                 (record (car read-result)))
            (push record records)
            (forward-char (cdr read-result)))))))
    (dolist (record (nreverse records))
      (when (and timed (> (or (plist-get record :after) 0) 0))
        (sit-for (plist-get record :after)))
      (let ((snapshot (plist-get record :snapshot)))
        (tt-mirror-render snapshot)
        (setq tt-mirror-last-snapshot snapshot)))
    tt-mirror-last-snapshot))

(defvar tt-mirror-browse-url-function #'browse-url
  "Function a terminal uses for a URL handed over by the mirror host.
Set this to `eww-browse-url' to keep links inside the phone Emacs, or leave
it as `browse-url' to follow the phone's normal browser configuration.")

(defun tt-mirror--open-browse-url (url)
  "Open a validated host URL through `tt-mirror-browse-url-function'."
  (condition-case err
      (funcall tt-mirror-browse-url-function url)
    (error (message "tt-mirror: could not open host URL: %s"
                    (error-message-string err)))))

(defun tt-mirror--filter (proc string)
  "Read complete lines from STRING and safely draw the latest snapshot."
  (let ((buf (concat tt-mirror--partial string)) lines latest)
    (while (string-match "\n" buf)
      (push (substring buf 0 (match-beginning 0)) lines)
      (setq buf (substring buf (match-end 0))))
    ;; Preserve an incomplete last line before parsing or rendering can fail.
    (setq tt-mirror--partial buf)
    (dolist (line (nreverse lines))
      (condition-case err
          (let* ((parsed (read-from-string line))
                 (msg (car parsed)))
            (unless (string-match-p "\\`[[:space:]]*\\'"
                                    (substring line (cdr parsed)))
              (error "trailing data"))
            (pcase (car-safe msg)
              (:pong (push (round (* 1000 (- (float-time) (nth 1 msg))))
                           tt-mirror--pings))
              (:browse
               (when (and (equal (length msg) 2)
                          (stringp (cadr msg))
                          (<= (length (cadr msg))
                              tt-mirror-browse-url-max-length))
                 ;; Opening EWW or an Android browser may select windows and
                 ;; run hooks; leave the network process filter first.
                 (run-at-time 0 nil #'tt-mirror--open-browse-url (cadr msg))))
              (:role
               (when (memq (cadr msg) '(keyboard viewer))
                 (setq tt-mirror--keyboard-role (cadr msg))
                 (message "tt-mirror: connected as %s" (cadr msg))))
              (:heartbeat
               (process-send-string proc (format "(:got %S)\n" (cadr msg))))
              (:bye (setq latest nil)
                    (run-at-time 0 nil #'tt-mirror--detach
                                 "tt-mirror: the host stopped mirroring; detached"))
              (_ (when (plist-member msg :seq)
                   (let ((full (tt-mirror--accept-snapshot-message msg proc)))
                     (when full
                       (process-send-string
                        proc (format "(:got %S)\n" (plist-get msg :seq)))
                       (setq latest full)))))))
        (error
         (unless tt-mirror--terminal-filter-error-reported
           (setq tt-mirror--terminal-filter-error-reported t)
           (message "tt-mirror: terminal input failed: %s"
                    (error-message-string err))))))
    (when latest
      (condition-case err
          (progn
            (tt-mirror-render latest)
            (setq tt-mirror-last-snapshot latest)
            (setq tt-mirror--last-snapshot-seq (plist-get latest :seq))
            (unless tt-mirror--connected
              (setq tt-mirror--connected t)
              (message "tt-mirror: connected")
              (tt-mirror--flush-queued-events)))
        (error
         (unless tt-mirror--terminal-filter-error-reported
           (setq tt-mirror--terminal-filter-error-reported t)
           (message "tt-mirror: terminal render failed: %s"
                      (error-message-string err))))))))

(defun tt-mirror-ping (&optional n)
  "Measure the round trip to the host N times (default 5); show the times."
  (interactive)
  (setq tt-mirror--pings nil)
  (dotimes (i (or n 5))
    (run-at-time (* i 0.5) nil
                 (lambda ()
                   (when (process-live-p tt-mirror--connection)
                     (process-send-string
                      tt-mirror--connection
                      (format "(:ping %S)\n" (float-time)))))))
  (run-at-time (+ 1.0 (* (or n 5) 0.5)) nil
               (lambda () (message "tt-mirror round trips (ms): %S"
                                   (reverse tt-mirror--pings)))))

(defvar tt-mirror-ssh-host "zone"
  "ssh host the tunnel and token fetch use; nil means a direct connection.")

(defvar tt-mirror-input-port-offset 10000
  "Offset from the snapshot port for the tunnel's local input port.")

(defvar tt-mirror-remote-cache-directory "/home/joe/.cache/tt-mirror"
  "Absolute cache directory on `tt-mirror-ssh-host'.")

(defvar tt-mirror--input-connection nil "Terminal's direct input process.")
(defvar tt-mirror--client-id nil "Random id for the current snapshot connection.")

(defun tt-mirror--input-local-port (port)
  "Return the local TCP port forwarding input for snapshot PORT."
  (let ((input-port (+ port tt-mirror-input-port-offset)))
    (unless (<= 1 input-port 65535)
      (error "tt-mirror: input tunnel port out of range: %d" input-port))
    input-port))

(defun tt-mirror--remote-input-socket (port)
  "Return phoneclient's absolute remote input socket for PORT."
  (expand-file-name (format "%d.input.sock" port)
                    (file-name-as-directory tt-mirror-remote-cache-directory)))

(defun tt-mirror--open-input-default (port)
  "Open the direct input transport for snapshot PORT."
  (if (and tt-mirror--want tt-mirror-ssh-host)
      (open-network-stream "tt-mirror-input" nil "localhost"
                           (tt-mirror--input-local-port port))
    (make-network-process
     :name "tt-mirror-input" :family 'local
     :service (tt-mirror-phoneclient-input-socket port)
     :coding 'binary :noquery t)))

(defvar tt-mirror-input-open-function #'tt-mirror--open-input-default
  "Function called with PORT to open a terminal input process.")

(defun tt-mirror--input-lost (&optional proc)
  "Mark input PROC unavailable and reconnect both mirror channels."
  (when (or (null proc) (eq proc tt-mirror--input-connection))
    (setq tt-mirror--input-connection nil)
    (setq tt-mirror--connected nil)
    (when tt-mirror--want (message "tt-mirror: connecting…"))
    ;; The snapshot and input channels share a token and client id.  Tear
    ;; down the pair so the ordinary snapshot retry recreates both.
    (when (process-live-p tt-mirror--connection)
      (delete-process tt-mirror--connection))
    (when (and tt-mirror--want (fboundp 'tt-mirror--schedule-retry))
      (tt-mirror--schedule-retry))))

(defun tt-mirror--input-sentinel (proc _event)
  "Reconnect both channels when direct input PROC closes."
  (unless (process-live-p proc) (tt-mirror--input-lost proc)))

(defun tt-mirror--close-input ()
  "Close the direct input process without reporting a failure."
  (when (processp tt-mirror--input-connection)
    (set-process-sentinel tt-mirror--input-connection #'ignore)
    (when (process-live-p tt-mirror--input-connection)
      (delete-process tt-mirror--input-connection)))
  (setq tt-mirror--input-connection nil))

(defun tt-mirror--start-input (token client-id port)
  "Open and authenticate direct input for TOKEN CLIENT-ID and PORT."
  (tt-mirror--close-input)
  (condition-case nil
      (let ((proc (funcall tt-mirror-input-open-function port)))
        (set-process-coding-system proc 'binary 'binary)
        (set-process-query-on-exit-flag proc nil)
        (set-process-sentinel proc #'tt-mirror--input-sentinel)
        (setq tt-mirror--input-connection proc)
        (process-send-string proc (format "HELLO %s %s\n" token client-id))
        (when tt-mirror--connected
          (run-at-time 0 nil #'tt-mirror--flush-queued-events))
        proc)
    (error (tt-mirror--input-lost) nil)))

(defvar tt-mirror-token-fetch-function #'tt-mirror--fetch-token
  "Function called with SSH-HOST and PORT to obtain the current token.
SSH-HOST is nil for a local connection.  Tests may bind this to read a
different local file.")

(defun tt-mirror--fetch-token (ssh-host port)
  "Read PORT's token locally, or from SSH-HOST when non-nil."
  (let ((file (if ssh-host
                  (expand-file-name
                   (format "%d.token" port)
                   (file-name-as-directory tt-mirror-remote-cache-directory))
                (tt-mirror-token-file port))))
    (string-trim
     (if ssh-host
         (with-temp-buffer
           ;; This call blocks Emacs, so never let ssh prompt or wait long.
           (unless (zerop (call-process "ssh" nil t nil
                                        "-o" "BatchMode=yes"
                                        "-o" "ConnectTimeout=5"
                                        ssh-host "cat" file))
             (error "tt-mirror: could not fetch token from %s" ssh-host))
           (buffer-string))
       (with-temp-buffer
         (insert-file-contents (expand-file-name file))
         (buffer-string))))))

(defun tt-mirror-connect (host port)
  "Connect to a mirroring host at HOST PORT and show *tt-mirror*."
  (interactive (list (read-string "Host: " "localhost")
                     (read-number "Port: " tt-mirror-default-port)))
  (tt-mirror--cancel-line-edit)
  (setq tt-mirror--partial ""
        tt-mirror--sent 0 tt-mirror--hold 0 tt-mirror--predictions nil
        tt-mirror-last-snapshot nil tt-mirror--last-snapshot-seq nil
        tt-mirror--connected nil tt-mirror--keyboard-role nil
        tt-mirror--terminal-filter-error-reported nil)
  (tt-mirror--close-input)
  ;; Connect before fetching the token: the connection fails at once when
  ;; the tunnel is down, while the (blocking) fetch would wait on the network
  ;; at every retry.
  (let* ((ssh-host (and tt-mirror--want tt-mirror-ssh-host))
         (proc (open-network-stream "tt-mirror-client" nil host port))
         (token (condition-case err
                    (funcall tt-mirror-token-fetch-function ssh-host port)
                  (error (delete-process proc)
                         (signal (car err) (cdr err)))))
         (client-id (tt-mirror--new-client-id)))
    (ignore-errors (set-network-process-option proc :nodelay t))
    (set-process-coding-system proc 'utf-8 'utf-8)
    (set-process-filter proc #'tt-mirror--filter)
    (set-process-query-on-exit-flag proc nil)
    (setq tt-mirror--connection proc tt-mirror--client-id client-id)
    (process-send-string proc
                         (concat (prin1-to-string
                                  (list :hello token :client client-id)) "\n"))
    (tt-mirror--start-input token client-id port)
    (run-at-time 0.5 nil #'tt-mirror-send-size)
    (when (called-interactively-p 'any)
      (setq tt-mirror--saved-buffer (window-buffer (selected-window))
            tt-mirror--local-window (selected-window)
            tt-mirror--local-c-bracket-binding (key-binding (kbd "C-]")))
      (switch-to-buffer "*tt-mirror*")
      (tt-mirror-input-mode 1)
      (tt-mirror-navigation-mode 1))
    proc))

;;;; Terminal side: input

(defun tt-mirror--input-mode-active-p ()
  "Non-nil when the mirror buffer currently owns typed keys."
  (and (get-buffer "*tt-mirror*")
       (buffer-local-value 'tt-mirror--buffer-input-mode
                           (get-buffer "*tt-mirror*"))))

(defun tt-mirror--send-input-line (line)
  "Send LINE to direct input, returning non-nil on success."
  (if (not (process-live-p tt-mirror--input-connection))
      (progn (tt-mirror--input-lost tt-mirror--input-connection) nil)
    (condition-case nil
        (progn (process-send-string tt-mirror--input-connection line) t)
      (error (tt-mirror--input-lost tt-mirror--input-connection) nil))))

(defun tt-mirror--send-event-now (event &optional no-predict)
  "Send EVENT immediately, returning non-nil if accepted by input transport."
  (let ((print-escape-newlines t) (print-escape-control-characters t))
    (setq tt-mirror--sent (1+ tt-mirror--sent))
    (if (tt-mirror--send-input-line
         (format "KEY %d %s\n" tt-mirror--sent
                 (tt-mirror--hex-bytes (tt-mirror-encode event))))
        (progn
          (if no-predict (setq tt-mirror--hold tt-mirror--sent)
            (tt-mirror--predict event))
          t)
      nil)))

(defun tt-mirror--send-bytes-now (bytes)
  "Send raw unibyte terminal BYTES as one numbered input item."
  (setq tt-mirror--sent (1+ tt-mirror--sent))
  (if (tt-mirror--send-input-line
       (format "KEY %d %s\n" tt-mirror--sent (tt-mirror--hex-bytes bytes)))
      (progn (setq tt-mirror--hold tt-mirror--sent) t)
    nil))

(defun tt-mirror--flush-queued-events ()
  "Send queued events in order once both authenticated channels are ready."
  (while (and tt-mirror--queued-events tt-mirror--connected
              (process-live-p tt-mirror--connection)
              (process-live-p tt-mirror--input-connection))
    (let ((event (car tt-mirror--queued-events)))
      (if (tt-mirror--send-event-now event)
          (setq tt-mirror--queued-events (cdr tt-mirror--queued-events))
        (setq tt-mirror--connected nil)))))

(defun tt-mirror-send-event (event)
  "Send EVENT to the host, where it is typed into the mirrored frame.
With no connection, say so rather than drop the key silently."
  (when (tt-mirror--sendable-event-p event)
    (cond
     ((eq tt-mirror--keyboard-role 'viewer)
      (message "tt-mirror: read-only viewer; M-x tt-mirror-request-keyboard asks for control"))
     ((and tt-mirror--connected
           (process-live-p tt-mirror--connection)
           (process-live-p tt-mirror--input-connection))
      (tt-mirror--send-event-now event))
     ((and tt-mirror--want (tt-mirror--input-mode-active-p))
      (if (>= (length tt-mirror--queued-events) tt-mirror-input-queue-limit)
          (message "tt-mirror: connecting… input queue full; key dropped")
        (setq tt-mirror--queued-events
              (nconc tt-mirror--queued-events (list event)))))
     (t (message "tt-mirror: not connected")))))

(defun tt-mirror-request-keyboard ()
  "Ask the host operator to grant this viewer the keyboard lease."
  (interactive)
  (if (not (process-live-p tt-mirror--connection))
      (message "tt-mirror: not connected")
    (process-send-string tt-mirror--connection "(:request-keyboard)\n")
    (message "tt-mirror: keyboard requested; waiting for the host to grant it")))

(defun tt-mirror--sendable-event-p (event)
  "Return non-nil if EVENT can round-trip over the wire and be encoded."
  (and (tt-mirror--valid-event-p event)
       (condition-case nil
           (let* ((printed (prin1-to-string event))
                  (read-back (read-from-string printed)))
             (and (= (cdr read-back) (length printed))
                  (equal event (car read-back))))
         (error nil))))

(defun tt-mirror--predict (event)
  "Predict EVENT locally when the host advertised its current semantics.
EVENT is the key just sent, number `tt-mirror--sent'."
  (let* ((snap tt-mirror-last-snapshot)
         (acked (or (plist-get snap :acked) 0))
         (advertised-event (pcase event ('backspace 127) (_ event)))
         (operation
          (cond
           ((and (characterp event) (>= event 32) (/= event 127)
                 (plist-get snap :self-insert))
            (list :insert event))
           ((assq advertised-event (plist-get snap :predict-keys))
            (cdr (assq advertised-event (plist-get snap :predict-keys)))))))
    (if (and tt-mirror-predict operation (>= acked tt-mirror--hold))
        (with-current-buffer (get-buffer-create
                              (if tt-mirror--cursor-in-mini " *tt-mirror-mini*"
                                "*tt-mirror*"))
          (push (list tt-mirror--sent operation (float-time))
                tt-mirror--predictions)
          (let ((inhibit-read-only t)
                (pos (tt-mirror--cursor-pos)))
            (when pos
              (goto-char pos)
              (let ((tt-mirror--predictions (list (car tt-mirror--predictions))))
                (tt-mirror--show-predictions))
              (tt-mirror--cursor-at (point))
              (unless tt-mirror--cursor-in-mini
                (forward-line 0)
                (tt-mirror--place-point)))))
      ;; Anything else may change what a printable key does.
      (setq tt-mirror--hold tt-mirror--sent))))

(defun tt-mirror--snapshot-input-region (&optional snap)
  "Return the selected prompt descriptor from SNAP."
  (let* ((snap (or snap tt-mirror-last-snapshot))
         (mini (plist-get snap :input-region)))
    (or mini
        (plist-get (seq-find (lambda (w) (plist-get w :selected))
                             (plist-get snap :windows))
                   :input-region))))

(defun tt-mirror--cancel-line-edit ()
  "Discard terminal-local prompt state and its pending timer."
  (when (timerp tt-mirror--line-edit-timer)
    (cancel-timer tt-mirror--line-edit-timer))
  (setq tt-mirror--line-edit-timer nil tt-mirror--line-edit nil))

(defun tt-mirror--line-edit-reconcile (snap)
  "Reconcile local prompt state with a new full SNAP."
  (when tt-mirror--line-edit
    (let* ((region (tt-mirror--snapshot-input-region snap))
           (acked (or (plist-get snap :acked) 0))
           (commit (plist-get tt-mirror--line-edit :commit-n)))
      (cond
       ((and commit (>= acked commit)) (tt-mirror--cancel-line-edit))
       ((and (not commit)
             (not (equal (plist-get region :revision)
                         (plist-get tt-mirror--line-edit :revision))))
        ;; The host changed the line underneath an uncommitted local edit.
        (tt-mirror--cancel-line-edit))))))

(defun tt-mirror--line-edit-refresh ()
  "Paint `tt-mirror--line-edit' over the current host prompt picture."
  (when tt-mirror--line-edit
    (let* ((kind (plist-get tt-mirror--line-edit :kind))
           (buffer (get-buffer (if (and (eq kind 'minibuffer)
                                        tt-mirror--cursor-in-mini)
                                   " *tt-mirror-mini*" "*tt-mirror*"))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (let* ((cursor (tt-mirror--cursor-pos))
                 (host-point (plist-get tt-mirror--line-edit :host-point))
                 (base (plist-get tt-mirror--line-edit :base))
                 (text (plist-get tt-mirror--line-edit :text))
                 (local-point (plist-get tt-mirror--line-edit :point))
                 (start (and cursor (- cursor host-point)))
                 (end (and start (+ start (length base)))))
            (when (and start end (<= (point-min) start cursor end (point-max))
                       (= (line-number-at-pos start) (line-number-at-pos end)))
              (let ((inhibit-read-only t))
                (delete-region start end)
                (goto-char start)
                (insert (propertize text 'face 'tt-mirror-prediction))
                (goto-char (+ start (min local-point (length text))))
                (tt-mirror--cursor-at (point))
                (unless (eq kind 'minibuffer)
                  (forward-line 0)
                  (tt-mirror--place-point))))))))))

(defun tt-mirror--line-edit-schedule ()
  "Schedule the current local prompt edit for idle handover."
  (when (timerp tt-mirror--line-edit-timer)
    (cancel-timer tt-mirror--line-edit-timer))
  (setq tt-mirror--line-edit-timer
        (run-at-time tt-mirror-line-mode-idle-delay nil
                     #'tt-mirror--line-edit-flush nil)))

(defun tt-mirror--line-edit-move-word (position direction text)
  "Move POSITION one word in DIRECTION through TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char (1+ position))
    (condition-case nil
        (if (> direction 0) (forward-word 1) (backward-word 1))
      (error nil))
    (1- (point))))

(defun tt-mirror--line-edit-operation (event)
  "Return a local line-edit operation for EVENT, or nil."
  (cond
   ((and (characterp event) (>= event 32) (/= event 127)) (cons :insert event))
   ((memq event (list (aref (kbd "DEL") 0) ?\C-h)) :delete-backward)
   ((memq event (list ?\C-b 'left)) :backward)
   ((memq event (list ?\C-f 'right)) :forward)
   ((eq event ?\C-a) :beginning)
   ((eq event ?\C-e) :end)
   ((equal event (aref (kbd "M-b") 0)) :backward-word)
   ((equal event (aref (kbd "M-f") 0)) :forward-word)
   ((eq event ?\C-y) :yank)
   ((memq event (list ?\C-_ ?\C-/)) :undo)
   ((memq event (list ?\C-m 'return)) :return)))

(defun tt-mirror--start-line-edit ()
  "Start local editing from the current snapshot prompt, if safe."
  (let ((region (tt-mirror--snapshot-input-region)))
    (when (and region (stringp (plist-get region :text))
               (not (string-match-p "\n" (plist-get region :text))))
      (setq tt-mirror--line-edit
            (list :kind (plist-get region :kind)
                  :revision (plist-get region :revision)
                  :base (plist-get region :text)
                  :text (plist-get region :text)
                  :host-point (plist-get region :point)
                  :point (plist-get region :point)
                  :undo nil))
      t)))

(defun tt-mirror--line-edit-apply (operation)
  "Apply OPERATION to `tt-mirror--line-edit' and repaint it."
  (let* ((text (plist-get tt-mirror--line-edit :text))
         (point (plist-get tt-mirror--line-edit :point))
         (undo (cons (cons text point) (plist-get tt-mirror--line-edit :undo))))
    (pcase operation
      (`(:insert . ,char)
       (setq text (concat (substring text 0 point) (string char)
                          (substring text point))
             point (1+ point)))
      (:delete-backward
       (when (> point 0)
         (setq text (concat (substring text 0 (1- point))
                            (substring text point))
               point (1- point))))
      (:backward (setq point (max 0 (1- point))))
      (:forward (setq point (min (length text) (1+ point))))
      (:beginning (setq point 0))
      (:end (setq point (length text)))
      (:backward-word (setq point (tt-mirror--line-edit-move-word point -1 text)))
      (:forward-word (setq point (tt-mirror--line-edit-move-word point 1 text)))
      (:yank
       (let ((yank (condition-case nil (current-kill 0 t) (error ""))))
         (setq text (concat (substring text 0 point) yank (substring text point))
               point (+ point (length yank)))))
      (:undo
       (let ((prior (car (plist-get tt-mirror--line-edit :undo))))
         (when prior
           (setq text (car prior) point (cdr prior)
                 undo (cdr (plist-get tt-mirror--line-edit :undo)))))))
    (setq tt-mirror--line-edit (plist-put tt-mirror--line-edit :text text))
    (setq tt-mirror--line-edit (plist-put tt-mirror--line-edit :point point))
    (setq tt-mirror--line-edit (plist-put tt-mirror--line-edit :undo undo))
    (tt-mirror--line-edit-refresh)
    (tt-mirror--line-edit-schedule)))

(defun tt-mirror--line-edit-flush (&optional submit)
  "Replace the host prompt with the local text; when SUBMIT, append RET."
  (when (and tt-mirror--line-edit
             (not (plist-get tt-mirror--line-edit :commit-n)))
    (when (timerp tt-mirror--line-edit-timer)
      (cancel-timer tt-mirror--line-edit-timer))
    (setq tt-mirror--line-edit-timer nil)
    ;; Delete the old input from its end instead of C-k: replacing a prompt
    ;; must not overwrite the host's kill ring with an implementation detail.
    (let ((events (append (list ?\C-e)
                          (make-list (length (plist-get tt-mirror--line-edit :base))
                                     (aref (kbd "DEL") 0))
                          (string-to-list (plist-get tt-mirror--line-edit :text))
                          (and submit (list ?\C-m)))))
      (dolist (event events) (tt-mirror--send-event-now event t))
      (setq tt-mirror--line-edit
            (plist-put tt-mirror--line-edit :commit-n tt-mirror--sent)))))

(defun tt-mirror--line-edit-event (event)
  "Handle EVENT locally in an advertised prompt; return non-nil if owned."
  (let ((operation (tt-mirror--line-edit-operation event)))
    (when (and operation
               (or (and tt-mirror--line-edit
                        (not (plist-get tt-mirror--line-edit :commit-n)))
                   (tt-mirror--start-line-edit)))
      (if (eq operation :return)
          (tt-mirror--line-edit-flush t)
        (tt-mirror--line-edit-apply operation))
      t)))

(defun tt-mirror--mouse-sequence (column row event)
  "Return xterm SGR bytes for EVENT at zero-based COLUMN and ROW."
  (let* ((basic (event-basic-type event))
         (button (pcase basic
                   ((or 'mouse-1 'down-mouse-1 'touchscreen-end) 0)
                   ((or 'mouse-2 'down-mouse-2) 1)
                   ((or 'mouse-3 'down-mouse-3) 2)
                   ('wheel-up 64) ('wheel-down 65)
                   (_ nil)))
         (x (1+ column)) (y (1+ row)))
    (when button
      (encode-coding-string
       (if (>= button 64)
           (format "\e[<%d;%d;%dM" button x y)
         ;; A tap is a press and release at the same cell.  Sending the pair
         ;; makes Emacs construct an ordinary `mouse-N' click event.
         (format "\e[<%d;%d;%dM\e[<%d;%d;%dm"
                 button x y button x y))
       'binary))))

(defun tt-mirror--mouse-event (event)
  "Send mouse or touch EVENT at its mirror-window cell."
  (let* ((start (event-start event))
         (window (posn-window start))
         (col-row (posn-col-row start))
         (mirror (get-buffer-window "*tt-mirror*" t)))
    (when (and (windowp window) (eq window mirror)
               (consp col-row) (integerp (car col-row)) (integerp (cdr col-row)))
      (let ((bytes (tt-mirror--mouse-sequence (car col-row) (cdr col-row) event)))
        (when bytes (tt-mirror--send-bytes-now bytes))))))

(defun tt-mirror-type ()
  "Send the key just typed to the host."
  (interactive)
  (let ((ev last-command-event))
    (cond
     ((or (mouse-event-p ev)
          (memq (car-safe ev) '(touchscreen-end)))
      (tt-mirror--mouse-event ev))
     ((memq (car-safe ev) '(touchscreen-begin touchscreen-update mouse-movement))
      nil)
     ((tt-mirror--line-edit-event ev) t)
     (t (tt-mirror-send-event ev)))))

(defun tt-mirror-send-size (&optional _frame)
  "Tell the host the size of the window showing *tt-mirror*.
The host frame is made that size: its windows fill this window, and its
minibuffer line goes in the last line here or in the local minibuffer
window (see `tt-mirror-own-minibuffer')."
  (let ((w (get-buffer-window "*tt-mirror*" t)))
    (when (and w (process-live-p tt-mirror--connection)
               (not (eq tt-mirror--keyboard-role 'viewer)))
      (let* ((cols (window-body-width w))
             ;; The host's bottom line is shown in the local minibuffer
             ;; window, not in this one.
             (lines (+ (window-body-height w)
                       ;; The inactive-state header is terminal UI, not a
                       ;; host snapshot row.  Preserve the advertised mirror
                       ;; geometry while it occupies a local window line.
                       (if (and (not (buffer-local-value
                                     'tt-mirror--buffer-input-mode
                                     (get-buffer "*tt-mirror*")))
                                (> (window-header-line-height w) 0))
                           1 0)
                       (if (tt-mirror--own-mini-window) 1 0))))
        (unless (tt-mirror--send-input-line
                 (format "SIZE %d %d\n" cols lines))
          (let ((print-escape-newlines t))
            (process-send-string
             tt-mirror--connection
             (concat (prin1-to-string
                      (list :size nil :cols cols :lines lines)) "\n"))))))))

(add-hook 'window-size-change-functions #'tt-mirror-send-size)

(defvar tt-mirror-input-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [t] #'tt-mirror-type)
    ;; Leave clicks on the bars, and the way out, to this Emacs.
    (dolist (area '(tab-bar tool-bar menu-bar mode-line header-line
                    vertical-scroll-bar horizontal-scroll-bar))
      (define-key map (vector area) nil))
    (define-key map (kbd "C-]") #'tt-mirror-switch-view)
    map)
  "Every key goes to the host, except C-] and clicks on the bars.")

(defvar-local tt-mirror--inactive-face-remap nil)
(defvar-local tt-mirror--buffer-input-mode nil)

(defun tt-mirror--update-input-appearance ()
  "Show clearly whether keys in the current mirror buffer stay local."
  (if tt-mirror--buffer-input-mode
      (progn
        (setq-local header-line-format nil)
        (when tt-mirror--inactive-face-remap
          (face-remap-remove-relative tt-mirror--inactive-face-remap)
          (setq tt-mirror--inactive-face-remap nil)))
    (setq-local header-line-format
                (propertize " keys stay on the phone — C-] opens the local buffer "
                            'face 'header-line))
    (unless tt-mirror--inactive-face-remap
      (setq tt-mirror--inactive-face-remap
            (face-remap-add-relative 'default 'shadow))))
  (force-mode-line-update t)
  (tt-mirror-send-size))

(define-minor-mode tt-mirror--buffer-input-mode
  "Type into the mirrored host frame.  C-] stops."
  :lighter " ⌨→host"
  :keymap tt-mirror-input-mode-map
  (when tt-mirror--buffer-input-mode
    (unless (or tt-mirror--want (process-live-p tt-mirror--connection))
      (setq tt-mirror--buffer-input-mode nil)
      (user-error "Not connected; use M-x tt-mirror-connect")))
  (tt-mirror--update-input-appearance))

(defun tt-mirror-input-mode (&optional arg)
  "Toggle host input in `*tt-mirror*', regardless of the current buffer."
  (interactive)
  (with-current-buffer (get-buffer-create "*tt-mirror*")
    (tt-mirror--buffer-input-mode
     (if (null arg) 'toggle arg))))

(defvar tt-mirror-navigation-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-]") #'tt-mirror-switch-view)
    map)
  "Keys that move between the mirror and phone-local windows.")

(define-minor-mode tt-mirror-navigation-mode
  "Globally expose the mirror/local view switch while mirroring."
  :global t
  :lighter nil
  :keymap tt-mirror-navigation-mode-map)

(defun tt-mirror--local-window ()
  "Return the most recently used live non-mirror window on this frame."
  (let (candidates)
    (dolist (w (window-list (selected-frame) 'no-minibuffer))
      (unless (equal (buffer-name (window-buffer w)) "*tt-mirror*")
        (push w candidates)))
    (car (sort candidates
               (lambda (a b) (> (window-use-time a) (window-use-time b)))))))

(defun tt-mirror-switch-view ()
  "Move between `*tt-mirror*' and a phone-local window.
The host input map is buffer-local, so selecting the local side is also the
authority boundary: ordinary keys there never enter the mirror transport."
  (interactive)
  (cond
   ((minibufferp (window-buffer (selected-window)))
    (if (commandp tt-mirror--local-c-bracket-binding)
        (call-interactively tt-mirror--local-c-bracket-binding)
      (abort-recursive-edit)))
   ((equal (buffer-name (window-buffer (selected-window))) "*tt-mirror*")
    (let ((local (or (and (window-live-p tt-mirror--local-window)
                          (not (equal (buffer-name
                                       (window-buffer tt-mirror--local-window))
                                      "*tt-mirror*"))
                          tt-mirror--local-window)
                     (tt-mirror--local-window))))
      (if local
          (select-window local)
        (switch-to-buffer
         (if (buffer-live-p tt-mirror--saved-buffer)
             tt-mirror--saved-buffer
           (other-buffer (current-buffer) t))))
      (setq tt-mirror--local-window (selected-window))
      (message "tt-mirror: keys stay on the phone; C-] returns to the host")))
   (t
    (setq tt-mirror--saved-buffer (window-buffer (selected-window))
          tt-mirror--local-window (selected-window))
    (let ((mirror-window (get-buffer-window "*tt-mirror*" (selected-frame))))
      (if mirror-window
          (select-window mirror-window)
        (switch-to-buffer (get-buffer-create "*tt-mirror*"))))
    (tt-mirror-input-mode 1)
    (message "tt-mirror: keys go to the host; C-] returns to the phone"))))

;;;; Terminal side: staying connected
;;;
;;; A phone drops connections whenever the network changes or Android
;;; pauses the app.  `tt-mirror-start' keeps an ssh tunnel and the mirror
;;; connection up, restarting either one when it dies, until
;;; `tt-mirror-quit'.

(defvar tt-mirror--port tt-mirror-default-port)
(defvar tt-mirror--retry-timer nil)
(defvar tt-mirror--tunnel-failure-reported nil)

(defvar tt-mirror-hide-menu-bar t
  "Non-nil means hide this frame's menu bar while `tt-mirror-start' runs.
The host frame has its own; the line is better given to the mirror.")

(defvar tt-mirror--saved-menu-bar nil
  "(FRAME . MENU-BAR-LINES) to restore on `tt-mirror-quit'.")

(defun tt-mirror--tunnel-sentinel (proc _event)
  "Report a quick failed ssh PROC once, then schedule a retry."
  (unless (process-live-p proc)
    (let* ((buffer (process-buffer proc))
           (start (or (process-get proc 'tt-mirror-output-start) 1))
           (output (and (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (buffer-substring-no-properties
                           (min start (point-max)) (point-max))))))
      (when (and tt-mirror--want
                 (eq (process-status proc) 'exit)
                 (not (zerop (process-exit-status proc)))
                 (< (- (float-time)
                       (or (process-get proc 'tt-mirror-started-at) 0))
                    10)
                 (not (string-empty-p (string-trim (or output ""))))
                 (not tt-mirror--tunnel-failure-reported))
        (setq tt-mirror--tunnel-failure-reported t)
        (message "tt-mirror: ssh tunnel failed; see *tt-tunnel*")))
    (tt-mirror--schedule-retry)))

(defun tt-mirror--ssh-arguments ()
  "Return ssh arguments for snapshot and direct-input forwarding."
  (list "-N"
        "-o" "BatchMode=yes" "-o" "ConnectTimeout=5"
        "-o" "ExitOnForwardFailure=yes"
        "-o" "ServerAliveInterval=15" "-o" "ServerAliveCountMax=2"
        "-L" (format "%d:localhost:%d" tt-mirror--port tt-mirror--port)
        "-L" (format "%d:%s" (tt-mirror--input-local-port tt-mirror--port)
                     (tt-mirror--remote-input-socket tt-mirror--port))
        tt-mirror-ssh-host))

(defun tt-mirror--start-tunnel ()
  "Start the ssh tunnel to `tt-mirror-ssh-host'."
  (let ((proc (apply #'start-process
                     "tt-tunnel" "*tt-tunnel*" "ssh"
                     (tt-mirror--ssh-arguments))))
    (set-process-query-on-exit-flag proc nil)
    (process-put proc 'tt-mirror-started-at (float-time))
    (process-put proc 'tt-mirror-output-start
                 (with-current-buffer (process-buffer proc) (point-max)))
    (set-process-sentinel proc #'tt-mirror--tunnel-sentinel)
    proc))

(defun tt-mirror--schedule-retry ()
  "Try to restore the tunnel and connection in a moment."
  (when (and tt-mirror--want (not (timerp tt-mirror--retry-timer)))
    (setq tt-mirror--retry-timer (run-at-time 2 nil #'tt-mirror--ensure))))

(defun tt-mirror--connection-sentinel (proc _event)
  "Mark snapshot PROC disconnected and arrange a paired reconnect."
  (when (and (eq proc tt-mirror--connection) (not (process-live-p proc)))
    (setq tt-mirror--connection nil tt-mirror--connected nil)
    (when tt-mirror--want (message "tt-mirror: connecting…"))
    (tt-mirror--schedule-retry)))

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
            (setq tt-mirror--tunnel-failure-reported nil)
            (set-process-sentinel proc #'tt-mirror--connection-sentinel))
        ;; The tunnel may not be listening yet.
        (error (tt-mirror--schedule-retry))))))

(defun tt-mirror-start (&optional port)
  "Mirror and type into the host on PORT, staying connected.
Opens an ssh tunnel to `tt-mirror-ssh-host', shows *tt-mirror* with
input on, and reconnects whenever the tunnel or connection drops."
  (interactive (list (read-number "Port: " tt-mirror-default-port)))
  (unless tt-mirror-navigation-mode
    (setq tt-mirror--local-c-bracket-binding (key-binding (kbd "C-]"))))
  (setq tt-mirror--want t
        tt-mirror--port (or port tt-mirror-default-port)
        tt-mirror--tunnel-failure-reported nil
        tt-mirror--connected nil
        tt-mirror--queued-events nil)
  (message "tt-mirror: connecting…")
  (when (and tt-mirror-hide-menu-bar (null tt-mirror--saved-menu-bar))
    (setq tt-mirror--saved-menu-bar
          (cons (selected-frame) (frame-parameter nil 'menu-bar-lines)))
    (set-frame-parameter nil 'menu-bar-lines 0))
  (tt-mirror--ensure)
  (unless (equal (buffer-name (window-buffer (selected-window))) "*tt-mirror*")
    (setq tt-mirror--saved-buffer (window-buffer (selected-window))
          tt-mirror--local-window (selected-window)))
  ;; This is a terminal application, not an auxiliary buffer.  In
  ;; particular, `pop-to-buffer' may split the phone's only window.
  (switch-to-buffer (get-buffer-create "*tt-mirror*"))
  (tt-mirror-input-mode 1)
  (tt-mirror-navigation-mode 1))

(defun tt-mirror--detach (&optional why)
  "Stop mirroring and give this Emacs its keys back; show WHY."
  (tt-mirror-quit)
  (when why (message "%s" why)))

(defun tt-mirror-quit ()
  "Stop mirroring and take the share off the screen.
Close the connection and the tunnel, show again what `tt-mirror-start'
replaced, and kill the mirror's buffers: a picture of the host left on
screen read as still being attached (2026-12-14)."
  (interactive)
  (tt-mirror--cancel-line-edit)
  (let ((mirror (get-buffer "*tt-mirror*")))
    (when mirror
      (dolist (w (get-buffer-window-list mirror nil t))
        (set-window-buffer
         w (if (buffer-live-p tt-mirror--saved-buffer) tt-mirror--saved-buffer
             (other-buffer mirror t (window-frame w)))))
      (kill-buffer mirror)))
  (setq tt-mirror--saved-buffer nil)
  (tt-mirror-navigation-mode -1)
  (setq tt-mirror--local-window nil
        tt-mirror--local-c-bracket-binding nil)
  (setq tt-mirror--want nil tt-mirror--connected nil
        tt-mirror--keyboard-role nil
        tt-mirror--queued-events nil tt-mirror-last-snapshot nil
        tt-mirror--last-snapshot-seq nil)
  (when (timerp tt-mirror--retry-timer) (cancel-timer tt-mirror--retry-timer))
  (setq tt-mirror--retry-timer nil)
  (tt-mirror--close-input)
  (when (process-live-p tt-mirror--connection) (delete-process tt-mirror--connection))
  (when (get-process "tt-tunnel") (delete-process "tt-tunnel"))
  (when (get-buffer "*tt-tunnel*") (kill-buffer "*tt-tunnel*"))
  (dolist (f (frame-list))
    (let ((mw (minibuffer-window f)))
      (when (and mw (equal (buffer-name (window-buffer mw)) " *tt-mirror-mini*"))
        (set-window-buffer mw (get-buffer-create " *Minibuf-0*")))))
  (when (get-buffer " *tt-mirror-mini*") (kill-buffer " *tt-mirror-mini*"))
  (when (and tt-mirror--saved-menu-bar (frame-live-p (car tt-mirror--saved-menu-bar)))
    (set-frame-parameter (car tt-mirror--saved-menu-bar) 'menu-bar-lines
                         (cdr tt-mirror--saved-menu-bar)))
  (setq tt-mirror--saved-menu-bar nil))

(provide 'tt-mirror)
;;; tt-mirror.el ends here
