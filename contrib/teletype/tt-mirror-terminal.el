;;; tt-mirror-terminal.el --- Phone terminal for a mirrored Emacs -*- lexical-binding: t -*-

;;; Code:
(require 'cl-lib)
(require 'face-remap)
(require 'seq)
(require 'tt-mirror-model)
(require 'tt-mirror-frame-keys)
(require 'tt-mirror-native-frame)

(declare-function futon4a-together-apply-op "futon4a-together" (doc op))
(declare-function futon4a-together-from-runs "futon4a-together" (runs))
(declare-function futon4a-together-ids "futon4a-together" (doc))
(declare-function futon4a-together-left-id-for-insert "futon4a-together" (doc i))
(declare-function futon4a-together-next-counter "futon4a-together" (doc))
(declare-function futon4a-together-text "futon4a-together" (doc))

(defgroup tt-mirror nil
  "Show one Emacs frame inside another Emacs."
  :group 'convenience)

(defvar tt-mirror-default-port 7097
  "Default TCP port used by both the mirror host and terminal.")


(defvar tt-mirror-cache-directory
  (or (getenv "TT_MIRROR_CACHE_DIRECTORY") "~/.cache/tt-mirror")
  "Directory for host-side tt-mirror tokens, sockets, and ack state.")


(defvar tt-mirror--terminal-filter-error-reported nil)



(defun tt-mirror-token-file (port)
  "Return the token file name for PORT."
  (expand-file-name (format "%d.token" port)
                    (file-name-as-directory tt-mirror-cache-directory)))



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



(defun tt-mirror--apply-plist-delta (old changes &optional rows)
  "Apply plist CHANGES to a copy of OLD.
When ROWS is non-nil, a :rows patch edits the old rows after any shift."
  (let ((result (copy-tree old)) tail)
    (setq tail changes)
    (while tail
      (let ((key (pop tail)) (value (pop tail)))
        (when (and rows (eq key :rows) (memq (car-safe value) '(:patch :shift)))
          (let* ((old-rows (plist-get result :rows))
                 (shift (if (eq (car value) :shift) (cadr value) 0))
                 (edits (if (eq (car value) :shift) (cddr value) (cdr value)))
                 (count (length old-rows))
                 (patched (if (zerop shift) (copy-sequence old-rows)
                            (let ((source (vconcat old-rows)))
                              (cl-loop for i from shift below (+ count shift)
                                       collect (and (<= 0 i) (< i count)
                                                    (aref source i)))))))
            (dolist (entry edits)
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



(defvar tt-mirror-browse-url-max-length 8192
  "Largest URL the host will hand to a mirror terminal.")



(defun tt-mirror-phoneclient-input-socket (port)
  "Return the authenticated `phoneclient' input socket for PORT."
  (expand-file-name (format "%d.input.sock" port)
                    (file-name-as-directory tt-mirror-cache-directory)))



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
(defvar tt-mirror--local-status nil
  "Persistent phone-side status shown in the projected mode line.")
(defcustom tt-mirror-silence-timeout 15
  "Seconds without a snapshot, delta or heartbeat before reconnecting.
The host sends a heartbeat after one idle second, but only while its Emacs
is free to run timers.  A host that is busy for several seconds is silent
and still connected, and its keys arrive in order once it is free, so the
reconnect waits well past `tt-mirror-silence-notice'.  A dropped Agency
stream does not wait for this: the bridge sends (:relay-end)."
  :type 'number
  :group 'tt-mirror)
(defcustom tt-mirror-silence-notice 4
  "Seconds of host silence before the echo area says the picture may be old."
  :type 'number
  :group 'tt-mirror)
(defvar tt-mirror--silence-noticed nil
  "Non-nil while the current silence has already been announced.")
(defvar tt-mirror--last-host-activity nil
  "Time of the last snapshot, delta or heartbeat from the host.")
(defvar tt-mirror--silence-timer nil
  "Timer checking `tt-mirror-silence-timeout'.")
(defvar tt-mirror--native-frame nil
  "Local frame explicitly attached by `tt-mirror-start', or nil.")
(defvar tt-mirror--keyboard-role nil "This terminal's current host input role.")
(defvar tt-mirror--clip-last nil "Last text exchanged with Zone, in either direction.")
(defvar tt-mirror--clip-number nil "Number of the most recent CLIP on this connection.")
(defvar tt-mirror--clip-focused nil "Whether the mirror frame last had focus.")

(defvar tt-mirror--queued-events nil "Events typed while reconnecting, oldest first.")
(defvar tt-mirror--inflight-items nil
  "Numbered input items retained until a host snapshot acknowledges them.
Each item is a plist with :n, encoded :bytes, and optional :event.  Retaining
the encoded bytes makes reconnect replay independent of later keymap state.")
(defvar tt-mirror-input-queue-limit 256
  "Maximum events retained while a terminal connection is coming up.")

(defvar tt-mirror--partial "" "Unparsed input from the host.")
(defvar tt-mirror-last-snapshot nil "The last snapshot received.")

(defun tt-mirror--set-local-status (text)
  "Show phone-local status TEXT without covering an active host minibuffer."
  (setq tt-mirror--local-status text)
  (force-mode-line-update t)
  (unless (and tt-mirror-last-snapshot
               (plist-get tt-mirror-last-snapshot :minibuffer-active))
    (when text (message "tt-mirror: %s" text))))
(defvar tt-mirror--remote-model nil
  "Pure projection model of the current identified snapshot.")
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
(defcustom tt-mirror-line-mode-enabled t
  "Non-nil permits native-frame editing under an explicit host line grant.
It is enabled by default for eligible REPL and minibuffer input regions.
Edits are Together operations naming character ids, never replacement keys;
set this to nil to retain key-at-a-time input."
  :type 'boolean
  :group 'tt-mirror)
(defvar tt-mirror--line-edit nil
  "Terminal-local prompt edit state, or nil.")
(defvar tt-mirror--line-edit-timer nil
  "Timer which flushes `tt-mirror--line-edit' to the host.")
(defvar tt-mirror--rga-line nil
  "Native granted line state, including the selected window and buffer.
On reconnect :recovering is t while awaiting the old grant's end, then
the verified request key while awaiting its replacement.")
(defvar tt-mirror--rga-line-request nil
  "The (WINDOW-ID BUFFER-ID REVISION) grant request awaiting a snapshot.")
(defvar tt-mirror--rga-begin-n nil
  "Number of the BEGIN sent for `tt-mirror--rga-line-request', until answered.")
(defvar tt-mirror--rga-command-n nil
  "Last ordinary input number awaiting a fresh picture of its destination.")
(defvar tt-mirror--rga-held-since nil
  "When the oldest of `tt-mirror--rga-held' was held.")
(defcustom tt-mirror-rga-hold-limit 1.5
  "Seconds to hold keys for a line grant before sending them as keys."
  :type 'number :group 'tt-mirror)
(defvar tt-mirror--rga-held nil
  "Line-edit events typed while a BEGIN is unanswered, oldest first.
Sent as keys they would reach Zone after the grant and end it as a host edit;
they are applied under the grant when it arrives instead (2026-12-20).")
(defvar tt-mirror-line-local-change-hook nil
  "Hook run with granted line state after a phone-local edit is painted.")
(defvar tt-mirror--rga-defer-send nil)
(defvar tt-mirror--rga-deferred-ops nil)
(defvar tt-mirror-native--drafts (make-hash-table :test #'equal)
  "Native leaf drafts keyed by (REMOTE-WINDOW-ID . REVISION).")
(defcustom tt-mirror-native-drafts-enabled nil
  "Non-nil lets a native phone projection retain a local input draft.
This is off by default because submission sends C-e, one DEL per base
character, the draft text and RET; that byte sequence cannot check what the
host holds when it arrives.  With nil, phone keys are delivered directly and
host snapshots cannot be covered by a stale local draft."
  :type 'boolean
  :group 'tt-mirror)
(defvar-local tt-mirror-native--payload nil
  "Last authoritative payload embodied by this native projection buffer.")
(defvar-local tt-mirror-native--draft-key nil
  "Key of the draft currently embodied by this native projection buffer.")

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

(defun tt-mirror--draw-mini (mw text col rows)
  "Show TEXT in local minibuffer window MW, with cursor COL and height ROWS."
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
      (set-window-buffer mw buf))
    ;; `set-window-buffer' does not make an inactive minibuffer window follow
    ;; multiline buffer contents.  Grow (and later shrink) it explicitly, as
    ;; the host echo area does, so no host-message row needs to live in the
    ;; mirrored main buffer.
    (condition-case nil
        (fit-window-to-buffer mw rows rows)
      (error nil))))

(defun tt-mirror-render (snap)
  "Draw SNAP into the buffer *tt-mirror*.
The host's bottom line goes to the local minibuffer window instead when
`tt-mirror-own-minibuffer' says so."
  (let ((acked (or (plist-get snap :acked) 0))
        (now (float-time))
        (mw (tt-mirror--own-mini-window)))
    (tt-mirror--ack-inflight-items acked)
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
        (let* ((mini-rows (if mw
                              (min (length lines)
                                   (max 1 (or (plist-get snap :mini-rows) 1)))
                            0))
               (body-end (- (length lines) mini-rows))
               (mini-lines (and mw (seq-subseq lines body-end)))
               (body (if mw (seq-subseq lines 0 body-end) lines))
               (in-own-mini (and mw cline (>= cl body-end)))
               (mini-col (and in-own-mini
                              (+ cc
                                 (cl-loop for i from body-end below cl
                                          sum (1+ (length (aref lines i))))))))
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
            (tt-mirror--draw-mini mw (mapconcat #'identity mini-lines "\n")
                                  mini-col mini-rows))
          (tt-mirror--line-edit-refresh snap))))))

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
                 (when (eq tt-mirror--keyboard-role 'viewer)
                   (process-put proc 'tt-mirror-clip-enabled nil)
                   (setq tt-mirror--clip-number nil tt-mirror--clip-last nil))
                 (message "tt-mirror: connected as %s" (cadr msg))))
              (:heartbeat
               (setq tt-mirror--last-host-activity (float-time))
               (process-send-string proc (format "(:got %S)\n" (cadr msg))))
              (:relay-end
               (setq latest nil)
               (run-at-time 0 nil #'tt-mirror--restart-stale-connection
                            "tt-mirror: host stream ended; reconnecting…"))
              (:bye (setq latest nil)
                    (run-at-time 0 nil #'tt-mirror--detach
                                 "tt-mirror: the host stopped mirroring; detached"))
              (_ (when (plist-member msg :seq)
                   (setq tt-mirror--last-host-activity (float-time))
                   (let ((full (tt-mirror--accept-snapshot-message msg proc)))
                     (when full
                       (tt-mirror--clip-receive proc full msg)
                       (cl-remf full :clip)
                       (cl-remf full :clip-after)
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
            (when (plist-get latest :host-id)
              ;; This connection projects one frame at a time.  Keeping every
              ;; visited frame here would retain snapshots of deleted siblings.
              (setq tt-mirror--remote-model
                    (tt-mirror-model-apply-frame nil latest)))
            (tt-mirror--reconnect-picture latest)
            (tt-mirror--render-snapshot latest)
            (let ((number (plist-get latest :frame-number)))
              (when (and (integerp number)
                         (or (not (equal number (plist-get tt-mirror-last-snapshot :frame-number)))
                             (not (equal (plist-get latest :frame-id)
                                         (plist-get tt-mirror-last-snapshot :frame-id)))))
                (tt-mirror--frame-notice number)))
            (setq tt-mirror-last-snapshot latest)
            (setq tt-mirror--last-snapshot-seq (plist-get latest :seq))
            (tt-mirror--rga-reconcile latest)
            (unless tt-mirror--connected
              (setq tt-mirror--connected t)
              (tt-mirror--set-local-status nil)
              (tt-mirror--flush-pending-input)))
        (error
         (unless tt-mirror--terminal-filter-error-reported
           (setq tt-mirror--terminal-filter-error-reported t)
           (message "tt-mirror: terminal render failed: %s"
                      (error-message-string err))))))))

(defun tt-mirror--rga-handover-pending-p (acked)
  "Whether ACKED still precedes this grant's END or the following command."
  (when-let* ((end (plist-get tt-mirror--rga-line :ending)))
    (< acked (max end (or tt-mirror--rga-command-n end)))))

(defun tt-mirror--rga-held-projection (snapshot)
  "Keep the local projection only for the same remote window and buffer."
  (when-let* ((scope (plist-get tt-mirror--rga-line :scope))
              (id (car scope))
              (window (tt-mirror--rga-projection-window id))
              (buffer-id (if (equal id (plist-get snapshot :minibuffer-window-id))
                             (plist-get snapshot :minibuffer-buffer-id)
                           (plist-get (tt-mirror-native--payload snapshot id) :buffer-id)))
              ((equal buffer-id (cadr scope))))
    (cons (window-buffer window) (window-point window))))

(cl-defstruct tt-mirror--position
  "One local motion run, from ORIGIN through SUBMITTED to the painted TARGET."
  pin origin submitted target origin-mark submitted-mark mark number timer deferred)

(defvar tt-mirror--position-run nil)
(defvar tt-mirror--input-connection nil "Terminal's direct input process.")

(defun tt-mirror--clip-receive (proc snapshot message)
  "Negotiate clipboard delivery and apply only this MESSAGE's one-shot kill."
  (when (and (eq tt-mirror--keyboard-role 'keyboard)
             (plist-get snapshot :clip-supported))
    (unless (process-get proc 'tt-mirror-clip-enabled)
      (tt-mirror--send-snapshot-control proc "(:clip-enable)\n")
      (process-put proc 'tt-mirror-clip-enabled t))
    (when-let* ((text (plist-get message :clip))
                ((stringp text))
                ;; A kill already in flight must not overwrite a later
                ;; local selection that Zone has yet to receive.
                ((>= (or (plist-get message :clip-after) 0)
                     (or tt-mirror--clip-number 0))))
      (cond
       ((> (string-bytes (encode-coding-string text 'utf-8-unix)) 65536)
        (message "tt-mirror: clipboard exceeds 64 KB; refused"))
       (t
        (condition-case err
            (progn
              (gui-set-selection 'CLIPBOARD text)
              (setq tt-mirror--clip-last text))
          (error (message "tt-mirror: clipboard update failed: %s"
                          (error-message-string err)))))))))

(defun tt-mirror--clip-submit ()
  "Send a changed Android selection before the next yank, if supported."
  (when (and tt-mirror--connected (eq tt-mirror--keyboard-role 'keyboard)
             (plist-get tt-mirror-last-snapshot :clip-supported)
             (process-live-p tt-mirror--input-connection))
    (when-let* ((text (ignore-errors (gui-get-selection 'CLIPBOARD 'STRING)))
                ((stringp text)) ((not (string-empty-p text)))
                ((not (equal text tt-mirror--clip-last))))
      (if (> (string-bytes (encode-coding-string text 'utf-8-unix)) 65536)
          (progn
            (message "tt-mirror: clipboard exceeds 64 KB; refused")
            'refused)
        (let ((number (tt-mirror--send-line-now "CLIP" (substring-no-properties text))))
          (when number
            (setq tt-mirror--clip-last text tt-mirror--clip-number number)))))))

(defun tt-mirror--clip-focus-change ()
  "Check the clipboard once on focus gain, outside the focus callback."
  (let* ((frame (or tt-mirror--native-frame
                    (when-let* ((window (get-buffer-window "*tt-mirror*" t)))
                      (window-frame window))))
         (focused (and frame (frame-live-p frame) (eq (frame-focus-state frame) t))))
    (when (and focused (not tt-mirror--clip-focused))
      (run-at-time 0 nil #'tt-mirror--clip-submit))
    (setq tt-mirror--clip-focused focused)))
(defvar tt-mirror--requested-window-id nil
  "Remote leaf most recently requested by the native frame embodiment.")

(defun tt-mirror--position-clear ()
  (when-let* ((timer (and tt-mirror--position-run
                          (tt-mirror--position-timer tt-mirror--position-run))))
    (cancel-timer timer))
  (setq tt-mirror--position-run nil))

(defun tt-mirror--position-fail ()
  (tt-mirror--position-clear)
  (setq tt-mirror--requested-window-id nil)
  (message "tt-mirror: cursor move unconfirmed; check Zone's point and retype any pending keys"))

(defun tt-mirror--position-source (snapshot leaf)
  "Identify the selected ordinary source, independent of its projected rows."
  (when (and tt-mirror-native-frame-enabled (frame-live-p tt-mirror--native-frame)
             (eq tt-mirror--keyboard-role 'keyboard)
             (plist-get snapshot :position-supported)
             (not (or (plist-get snapshot :command-input)
                      (plist-get snapshot :minibuffer-active)
                      (plist-get snapshot :minibuffer-selected)
                      (plist-get snapshot :line-grant)))
             (plist-get leaf :positions)
             (stringp (plist-get snapshot :host-id))
             (stringp (plist-get snapshot :frame-id))
             (stringp (plist-get leaf :id))
             (stringp (plist-get leaf :buffer-id))
             (integerp (plist-get leaf :tick))
             (plist-get leaf :bounds)
             (integerp (plist-get leaf :point)))
    (list :host-id (plist-get snapshot :host-id)
          :frame-id (plist-get snapshot :frame-id)
          :window (plist-get leaf :id) :buffer-id (plist-get leaf :buffer-id)
          :tick (plist-get leaf :tick) :bounds (plist-get leaf :bounds))))

(defun tt-mirror--position-same-source-p (a b)
  "Whether pins A and B name the same window and buffer.
The tick and bounds change whenever the buffer does; Zone checks the text."
  (and a b
       (cl-every (lambda (key) (equal (plist-get a key) (plist-get b key)))
                 '(:host-id :frame-id :window :buffer-id))))

(defun tt-mirror--position-mark-state (leaf)
  "Return the source mark and activation, independent of the phone's mark."
  (cons (plist-get leaf :mark) (plist-get leaf :mark-active)))

(defun tt-mirror--position-highlight-row (entry base from to)
  "Highlight the source interval FROM to TO in ENTRY, starting at BASE.
Only spans with source characters can be selected.  BASE skips the gutter."
  (let ((source (aref entry 0)) (shown 0))
    (cl-labels
        ((paint (count length)
           (let ((left (max source from))
                 (right (min (+ source count) to)))
             (when (and (< left right) (> length 0))
               (let ((ov (make-overlay
                          (+ base shown (if (= count length) (- left source) 0))
                          (+ base shown (if (= count length) (- right source) length)))))
                 (overlay-put ov 'tt-mirror-position-region t)
                 (overlay-put ov 'evaporate t)
                 (overlay-put ov 'face 'region))))
           (cl-incf source count)
           (cl-incf shown length)))
      (cl-loop for i from 2 below (length entry)
               for span = (aref entry i)
               for plain = (- (aref span 0) shown)
               do (paint plain plain)
               do (paint (aref span 2) (aref span 1)))
      (let ((remaining (- (+ (aref entry 0) (aref entry 1)) source)))
        (paint remaining remaining)))))

(defun tt-mirror--position-highlight (leaf point mark)
  "Repaint the local region in the current projection, omitting synthetic text."
  (remove-overlays nil nil 'tt-mirror-position-region t)
  (when (and (cdr mark) (integerp (car mark)) (/= point (car mark)))
    (let ((from (min point (car mark))) (to (max point (car mark)))
          (gutter (or (plist-get leaf :line-number-width) 0)))
      (save-excursion
        (goto-char (point-min))
        (dolist (entry (plist-get leaf :positions))
          (tt-mirror--position-highlight-row entry (+ (point) gutter) from to)
          (forward-line 1))))))

(defun tt-mirror--position-paint (leaf point mark)
  "Place the cursor at source POINT, accounting for the gutter."
  ;; A missing or malformed map must leave this key on the ordinary path.
  (when-let* ((cell (ignore-errors (tt-mirror-model-source-to-cell leaf point)))
              (window (tt-mirror--rga-projection-window (plist-get leaf :id))))
    (with-current-buffer (window-buffer window)
      (tt-mirror--position-highlight leaf point mark)
      (goto-char (point-min))
      (forward-line (car cell))
      (move-to-column (+ (cadr cell) (or (plist-get leaf :line-number-width) 0)))
      (set-window-point window (point)))
    t))

(defun tt-mirror--position-payload (run)
  "Pair the original and requested cursor states in one POSITION."
  (let ((before (tt-mirror--position-origin-mark run))
        (mark (tt-mirror--position-mark run)))
    (append (tt-mirror--position-pin run)
            (list :from (tt-mirror--position-origin run)
                  :point (tt-mirror--position-target run))
            (when before
              (list :from-mark (car before) :from-mark-active (cdr before)
                    :mark (car mark) :mark-active (cdr mark))))))

(defun tt-mirror--position-flush (run &optional confirmed)
  "Submit at most one point change. Keep dependent commands unnumbered."
  (when (and (eq run tt-mirror--position-run)
             (not (tt-mirror--position-number run)))
    (when-let* ((timer (tt-mirror--position-timer run)))
      (cancel-timer timer)
      (setf (tt-mirror--position-timer run) nil))
    (let ((target (tt-mirror--position-target run))
          (origin (tt-mirror--position-origin run)))
      ;; Even a round trip back to the origin must validate that origin
      ;; before releasing a command. Only a confirmed run can release it.
      (if (and confirmed (= target origin)
               (equal (tt-mirror--position-mark run) (tt-mirror--position-origin-mark run)))
          (let ((commands (tt-mirror--position-deferred run)))
            ;; An idle confirmation leaves the local selection available
            ;; for further motion or C-g, until a remote command takes over.
            (when (or commands (not (cdr (tt-mirror--position-mark run))))
              (tt-mirror--position-clear))
            (dolist (command commands)
              (apply (car command) (cdr command))))
        (setf (tt-mirror--position-submitted run) target
              (tt-mirror--position-submitted-mark run) (tt-mirror--position-mark run)
              (tt-mirror--position-number run)
              (tt-mirror--send-line-now "POSITION" (tt-mirror--position-payload run)))
        (when (and (eq tt-mirror--position-run run)
                   (not (tt-mirror--position-number run)))
          (tt-mirror--position-fail))))))

(defun tt-mirror--position-defer (function &rest args)
  "Hold a remote input behind a local move until Zone confirms it."
  (when-let* ((run tt-mirror--position-run))
    (setf (tt-mirror--position-deferred run)
          (nconc (tt-mirror--position-deferred run) (list (cons function args))))
    (tt-mirror--position-flush run (and (tt-mirror--position-submitted run)
                                        (not (tt-mirror--position-timer run))))
    t))

(defun tt-mirror--position-target-for-key (event snapshot leaf point)
  "Return a captured source target, or nil for an ordinary Zone key."
  (pcase event
    ((or ?\C-f 'right) (1+ point))
    ((or ?\C-b 'left) (1- point))
    ((or ?\M-b ?\M-f)
     ;; Zone checks the actual binding on each snapshot, even on a row hit.
     (let ((binding (cdr (assq event (plist-get snapshot :predict-keys))))
           (words (plist-get leaf :words)))
       (cond
        ((and (eq event ?\M-b) (eq binding :backward-word))
         (cl-loop for start across (plist-get words :backward)
                  while (< start point) maximize start))
        ((and (eq event ?\M-f) (eq binding :forward-word))
         (cl-loop for end across (plist-get words :forward)
                  when (> end point) return end)))))))

(defun tt-mirror--position-event (event)
  "Step by one source character or word, delegating uncovered positions to Zone."
  (let* ((set-mark (memq event '(?\C-@ ?\C-\s)))
         (cancel (eq event ?\C-g))
         (step (memq event '(?\C-f ?\C-b right left ?\M-b ?\M-f)))
         (run tt-mirror--position-run)
         (snapshot tt-mirror-last-snapshot))
    (when-let* (((or step set-mark cancel))
                (tt-mirror--connected)
                ((process-live-p tt-mirror--input-connection))
                ((not (or tt-mirror--rga-line tt-mirror--rga-begin-n
                          tt-mirror--rga-command-n tt-mirror--line-edit
                          (tt-mirror--ordinary-keys-pending-p)
                          (and run (tt-mirror--position-deferred run)))))
                (leaf (tt-mirror--rga-selected-window snapshot))
                (pin (tt-mirror--position-source snapshot leaf))
                ((equal (plist-get pin :window)
                        (window-parameter (selected-window) 'tt-mirror-remote-window-id)))
                (from (plist-get leaf :point))
                (point (if run (tt-mirror--position-target run) from))
                (mark (if run (tt-mirror--position-mark run)
                        (and (plist-get snapshot :position-region-supported)
                             (tt-mirror--position-mark-state leaf))))
                ((or step (and mark (if cancel (and run (cdr mark))
                                      (and (not (cdr mark))
                                           (memq event (plist-get leaf :mark-keys)))))))
                ;; A newer picture may show the source shifted by output
                ;; above Zone's point; read it in its own positions.
                (shift (or (and run (tt-mirror--position-shift run leaf)) 0))
                (target (if step
                            (when-let* ((seen (tt-mirror--position-target-for-key
                                               event snapshot leaf (+ point shift))))
                              (- seen shift))
                          point))
                (next-mark (cond (set-mark (cons point t))
                                 (cancel (cons (car mark) nil))
                                 (t mark)))
                ((tt-mirror--position-paint
                  leaf (+ target shift)
                  (if (integerp (car next-mark))
                      (cons (+ (car next-mark) shift) (cdr next-mark))
                    next-mark))))
      (unless run
        (setq run (make-tt-mirror--position :pin pin :origin from :origin-mark mark)
              tt-mirror--position-run run))
      (setf (tt-mirror--position-target run) target
            (tt-mirror--position-mark run) next-mark)
      (unless (tt-mirror--position-number run)
        (when-let* ((timer (tt-mirror--position-timer run)))
          (cancel-timer timer))
        (setf (tt-mirror--position-timer run)
              (run-at-time 0.12 nil #'tt-mirror--position-flush run)))
      t)))

(defun tt-mirror--position-reconcile (snapshot acked)
  "Keep local point over older pictures. An ack alone never authorizes a key."
  (when-let* ((run tt-mirror--position-run))
    (let* ((leaf (tt-mirror--rga-selected-window snapshot))
           (pin (tt-mirror--position-pin run))
           (number (tt-mirror--position-number run))
           (mark (and (plist-get snapshot :position-region-supported)
                      (tt-mirror--position-mark-state leaf)))
           (result (plist-get snapshot :position-result))
           (status (and number (equal number (plist-get result :number))
                        (plist-get result :status))))
      ;; Zone's point moving in a newer picture is usually output arriving
      ;; above it (phone2, 2027-01-01).  Zone translates the run's positions
      ;; through its own change log and refuses when the moved span changed,
      ;; so only a refusal or a different source ends the run here.
      (cond
       ((or (eq status 'refused)
            (not (tt-mirror--position-same-source-p
                  (tt-mirror--position-source snapshot leaf) pin)))
        (tt-mirror--position-fail))
       ((and number (>= acked number) (eq status 'applied))
        (setf (tt-mirror--position-number run) nil)
        (if (and (equal (plist-get leaf :point) (tt-mirror--position-submitted run))
                 (equal mark (tt-mirror--position-submitted-mark run)))
            ;; Nothing moved: later steps are checked against this picture.
            (setf (tt-mirror--position-pin run)
                  (tt-mirror--position-source snapshot leaf)
                  (tt-mirror--position-origin run) (plist-get leaf :point)
                  (tt-mirror--position-origin-mark run) mark)
          ;; Output moved Zone's point: stay in the first picture's
          ;; positions, which Zone translates.
          (setf (tt-mirror--position-origin run) (tt-mirror--position-submitted run)
                (tt-mirror--position-origin-mark run)
                (tt-mirror--position-submitted-mark run)))
        ;; More local steps may have arrived while Zone applied the first.
        (tt-mirror--position-paint-run run leaf)
        (tt-mirror--position-flush run t))
       (t (tt-mirror--position-paint-run run leaf))))))

(defun tt-mirror--position-shift (run leaf)
  "How far Zone's point in LEAF has moved from RUN's origin, or nil.
Before Zone applies a move its point is the origin, so a difference is text
inserted or deleted above it."
  (let ((point (plist-get leaf :point)) (origin (tt-mirror--position-origin run)))
    (and (integerp point) (integerp origin)
         (not (tt-mirror--position-number run))
         (- point origin))))

(defun tt-mirror--position-paint-run (run leaf)
  "Draw RUN's cursor on LEAF's picture, shifted as Zone's point was.
A run whose target is off this picture keeps going; Zone decides."
  (let* ((shift (or (tt-mirror--position-shift run leaf) 0))
         (mark (tt-mirror--position-mark run)))
    (tt-mirror--position-paint
     leaf (+ (tt-mirror--position-target run) shift)
     (if (integerp (car mark)) (cons (+ (car mark) shift) (cdr mark)) mark))))

(defun tt-mirror--render-snapshot (snapshot)
  "Render full SNAPSHOT through the selected frame embodiment."
  ;; Retire acknowledged input here, not only in `tt-mirror-render': with the
  ;; native frame on, `tt-mirror-render' never runs, the in-flight list grew
  ;; without bound, and a check for unacknowledged keys was always true
  ;; (emulator, 2026-12-20).
  (let ((acked (or (plist-get snapshot :acked) 0)))
    (tt-mirror--ack-inflight-items acked)
    (if (and tt-mirror-native-frame-enabled
             (frame-live-p tt-mirror--native-frame))
        (let ((tt-mirror-native--held-projection
               (and (tt-mirror--rga-handover-pending-p acked)
                    (tt-mirror--rga-held-projection snapshot))))
          (tt-mirror-native-apply-frame tt-mirror--native-frame snapshot)
          (tt-mirror--position-reconcile snapshot acked)
          ;; The host owns the selection once a run finishes or is refused.
          (when-let* (((not tt-mirror--position-run))
                      ((plist-get snapshot :position-region-supported))
                      (leaf (tt-mirror--rga-selected-window snapshot))
                      ((plist-get leaf :mark-active))
                      (window (tt-mirror--rga-projection-window (plist-get leaf :id))))
            (with-current-buffer (window-buffer window)
              (tt-mirror--position-highlight leaf (plist-get leaf :point)
                                             (tt-mirror--position-mark-state leaf)))))
      (tt-mirror-render snapshot))))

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

(defvar tt-mirror-agency-url nil
  "Agency WebSocket URL for the optional Q15 relay, or nil for SSH.")

(defvar tt-mirror-agency-room-function
  (lambda (port) (format "tt-mirror-%d" port))
  "Function mapping a mirror PORT to its Agency relay room name.")

(defconst tt-mirror--agency-bridge-program
  (expand-file-name "tt-mirror-agency"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The packaged stdlib-only Agency stream bridge.")

(defvar tt-mirror-input-port-offset 10000
  "Offset from the snapshot port for the tunnel's local input port.")

(defvar tt-mirror-agency-local-port-offset 0
  "Offset for Agency bridge listeners, useful for same-host private tests.")

(defun tt-mirror--snapshot-local-port (port)
  "Return the local snapshot listener corresponding to logical PORT."
  (let ((local (+ port (if tt-mirror-agency-url
                           tt-mirror-agency-local-port-offset 0))))
    (unless (<= 1 local 65535)
      (error "tt-mirror: local snapshot port out of range: %d" local))
    local))

(defvar tt-mirror-remote-cache-directory "/home/joe/.cache/tt-mirror"
  "Absolute cache directory on `tt-mirror-ssh-host'.")

(defvar tt-mirror--client-id nil "Random id for the current snapshot connection.")

(defun tt-mirror--input-local-port (port)
  "Return the local TCP port forwarding input for snapshot PORT."
  (let ((input-port (+ (tt-mirror--snapshot-local-port port)
                       tt-mirror-input-port-offset)))
    (unless (<= 1 input-port 65535)
      (error "tt-mirror: input tunnel port out of range: %d" input-port))
    input-port))

(defun tt-mirror--remote-input-socket (port)
  "Return phoneclient's absolute remote input socket for PORT."
  (expand-file-name (format "%d.input.sock" port)
                    (file-name-as-directory tt-mirror-remote-cache-directory)))

(defun tt-mirror--open-input-default (port)
  "Open the direct input transport for snapshot PORT."
  (if (and tt-mirror--want (or tt-mirror-agency-url tt-mirror-ssh-host))
      (open-network-stream "tt-mirror-input" nil "localhost"
                           (tt-mirror--input-local-port port))
    (make-network-process
     :name "tt-mirror-input" :family 'local
     :service (tt-mirror-phoneclient-input-socket port)
     :coding 'binary :noquery t)))

(defvar tt-mirror-input-open-function #'tt-mirror--open-input-default
  "Function called with PORT to open a terminal input process.")

(defvar tt-mirror--input-host-id nil
  "Last host run whose input numbers this terminal can replay.")
(defvar tt-mirror--resume-line-grant nil
  "Non-nil if the last picture confirmed reconnectable line grants.")

(defun tt-mirror--reconnect-picture (snapshot)
  "Check SNAPSHOT's host and grant before retiring or replaying input."
  (let ((host (plist-get snapshot :host-id)))
    (when (and host tt-mirror--input-host-id
               (not (equal host tt-mirror--input-host-id)))
      (tt-mirror--rga-mark-conflict 'host-restarted)
      (tt-mirror--cancel-line-edit)
      (clrhash tt-mirror-native--drafts)
      (setq tt-mirror--inflight-items nil tt-mirror--queued-events nil
            tt-mirror--rga-begin-n nil tt-mirror--rga-command-n nil
            tt-mirror--rga-line-request nil tt-mirror--rga-held nil))
    (when host (setq tt-mirror--input-host-id host)))
  (when (and (not tt-mirror--connected) tt-mirror--resume-line-grant)
    (let* ((id (plist-get (plist-get snapshot :line-grant) :id))
           (ended (plist-get snapshot :line-grant-ended))
           (ending (plist-get tt-mirror--rga-line :ending))
           (abandoned (and ending
                           (not (equal id (plist-get tt-mirror--rga-line :id)))
                           (not (and (equal (plist-get ended :id)
                                            (plist-get tt-mirror--rga-line :id))
                                     (eq (plist-get ended :reason) 'client-ended))))))
      (setq tt-mirror--inflight-items
            (seq-remove
             (lambda (item)
               (or (and abandoned (>= (plist-get item :n) ending))
                   (and (member (plist-get item :line-kind) '("OP" "END"))
                        (not (equal id (plist-get (plist-get item :line-payload) :grant))))))
             tt-mirror--inflight-items))
      (when abandoned
        (setq tt-mirror--rga-command-n nil tt-mirror--queued-events nil))))
  (setq tt-mirror--resume-line-grant (plist-get snapshot :resume-line-grant)))

(defun tt-mirror--rga-suspend (&optional abandon-grant)
  "Keep a scoped draft until the host accounts for its grant.
Keep numbered operations for a negotiated grant until the next picture.
ABANDON-GRANT forces the legacy recovery path."
  (when tt-mirror--position-run
    (tt-mirror--position-fail)
    (setq tt-mirror--inflight-items
          (seq-remove (lambda (item) (equal (plist-get item :line-kind) "POSITION"))
                      tt-mirror--inflight-items)))
  (when (and (or abandon-grant (not tt-mirror--resume-line-grant))
             tt-mirror--rga-line
             (not (plist-get tt-mirror--rga-line :conflict)))
    (if (and tt-mirror--want (plist-get tt-mirror--rga-line :scope)
             (not (plist-get tt-mirror--rga-line :ending)))
        (setq tt-mirror--rga-line (plist-put tt-mirror--rga-line :recovering t))
      (tt-mirror--rga-mark-conflict 'connection-lost))
    (setq tt-mirror--rga-line-request nil
          tt-mirror--rga-begin-n nil
          tt-mirror--inflight-items
          (seq-remove (lambda (item) (plist-get item :line-kind))
                      tt-mirror--inflight-items)
          tt-mirror--queued-events
          (seq-remove (lambda (item)
                        (and (listp item) (plist-get item :line-kind)))
                      tt-mirror--queued-events))))

(defun tt-mirror--input-lost (&optional proc)
  "Mark input PROC unavailable and reconnect both mirror channels."
  (when (or (null proc) (eq proc tt-mirror--input-connection))
    (setq tt-mirror--rga-line-request nil)
    (tt-mirror--rga-release-held)
    (tt-mirror--rga-suspend)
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
  (tt-mirror--rga-suspend)
  (when (processp tt-mirror--input-connection)
    (set-process-sentinel tt-mirror--input-connection #'ignore)
    (when (process-live-p tt-mirror--input-connection)
      (delete-process tt-mirror--input-connection)))
  (setq tt-mirror--input-connection nil))

(defun tt-mirror--start-input (token client-id port)
  "Open and authenticate direct input for TOKEN CLIENT-ID and PORT."
  (tt-mirror--close-input)
  (condition-case err
      (let ((proc (funcall tt-mirror-input-open-function port)))
        (set-process-coding-system proc 'binary 'binary)
        (set-process-query-on-exit-flag proc nil)
        (set-process-sentinel proc #'tt-mirror--input-sentinel)
        (setq tt-mirror--input-connection proc)
        (process-send-string proc (format "HELLO %s %s\n" token client-id))
        (when tt-mirror--connected
          (run-at-time 0 nil #'tt-mirror--flush-pending-input))
        proc)
    (error
     (message "tt-mirror: input channel failed: %s" (error-message-string err))
     (tt-mirror--input-lost)
     nil)))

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
        tt-mirror--hold 0 tt-mirror--predictions nil
        tt-mirror-last-snapshot nil tt-mirror--last-snapshot-seq nil
        tt-mirror--connected nil tt-mirror--keyboard-role nil
        tt-mirror--terminal-filter-error-reported nil)
  (tt-mirror--close-input)
  ;; Connect before fetching the token: the connection fails at once when
  ;; the tunnel is down, while the (blocking) fetch would wait on the network
  ;; at every retry.
  (let* ((ssh-host (and tt-mirror--want tt-mirror-ssh-host))
         (proc (open-network-stream "tt-mirror-client" nil host
                                    (tt-mirror--snapshot-local-port port)))
         (token (condition-case err
                    (funcall tt-mirror-token-fetch-function ssh-host port)
                  (error (delete-process proc)
                         (signal (car err) (cdr err)))))
         ;; A reconnect is a new pair of sockets, not a new logical terminal.
         ;; Reusing the id lets phoneclient deduplicate retained numbered input.
         (client-id (or tt-mirror--client-id (tt-mirror--new-client-id))))
    (ignore-errors (set-network-process-option proc :nodelay t))
    (set-process-coding-system proc 'utf-8 'utf-8)
    (set-process-filter proc #'tt-mirror--filter)
    (set-process-query-on-exit-flag proc nil)
    (setq tt-mirror--connection proc tt-mirror--client-id client-id
          tt-mirror--clip-number nil tt-mirror--clip-last nil)
    (add-function :after after-focus-change-function #'tt-mirror--clip-focus-change)
    (process-send-string proc
                         (concat (prin1-to-string
                                  (list :hello token :client client-id)) "\n"))
    ;; Older hosts ignore unknown snapshot control messages.
    (process-send-string proc "(:row-shift)\n(:resume-line-grant)\n")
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

(defun tt-mirror--input-item-line (item)
  "Return phoneclient's wire line for retained input ITEM."
  (cond
   ((plist-get item :line-kind)
    (format "LINE %d %s %s\n" (plist-get item :n)
            (plist-get item :line-kind)
            (tt-mirror--hex-bytes
             (encode-coding-string
              (if (equal (plist-get item :line-kind) "CLIP")
                  (plist-get item :line-payload)
                (prin1-to-string (plist-get item :line-payload)))
              'utf-8-unix))))
   ((plist-get item :select-window)
    (format "SELECT %d %s\n" (plist-get item :n)
            (tt-mirror--hex-bytes
             (encode-coding-string (plist-get item :select-window) 'utf-8))))
   (t (format "KEY %d %s\n" (plist-get item :n)
              (tt-mirror--hex-bytes (plist-get item :bytes))))))

(defun tt-mirror--replay-inflight-items ()
  "Replay retained numbered input in order on the current input channel.
Phoneclient makes this idempotent for the stable logical client id."
  (when (process-live-p tt-mirror--input-connection)
    (catch 'stopped
      (dolist (item tt-mirror--inflight-items)
        (unless (tt-mirror--send-input-line
                 (tt-mirror--input-item-line item))
          (throw 'stopped nil))))))

(defun tt-mirror--ack-inflight-items (acked)
  "Forget retained items whose number is at most ACKED."
  (when (integerp acked)
    (setq tt-mirror--inflight-items
          (seq-drop-while
           (lambda (item) (<= (plist-get item :n) acked))
           tt-mirror--inflight-items))))

(defun tt-mirror--register-input-item (bytes &optional event select-window)
  "Retain encoded BYTES as the next numbered item and return it.
EVENT is metadata for prediction and diagnostics.  SELECT-WINDOW identifies
an ordered selection item; replay uses the retained item kind and payload."
  ;; A key, raw bytes or a selection can change where the next key goes.
  ;; Cancel any pending BEGIN as a destination for subsequent typing.
  (when tt-mirror--rga-held (tt-mirror--rga-release-held))
  (tt-mirror--rga-finish)
  (let ((item (list :n (cl-incf tt-mirror--sent)
                    :bytes bytes :event event :select-window select-window
                    :time (float-time))))
    (setq tt-mirror--rga-begin-n nil
          tt-mirror--rga-command-n (plist-get item :n)
          tt-mirror--inflight-items
          (nconc tt-mirror--inflight-items (list item)))
    item))

(defun tt-mirror--send-event-now (event &optional no-predict)
  "Send EVENT immediately, returning non-nil if accepted by input transport."
  (or (tt-mirror--position-defer #'tt-mirror--send-event-now event no-predict)
      (when (and (process-live-p tt-mirror--input-connection)
                 ;; A refused clip must not turn into a yank of stale text.
                 (not (and (eq event ?\C-y) (eq (tt-mirror--clip-submit) 'refused))))
        (let* ((print-escape-newlines t)
               (print-escape-control-characters t)
               (item (tt-mirror--register-input-item
                      (tt-mirror-encode event) event)))
          ;; Once numbered, this item belongs to the replay substrate even if the
          ;; socket closes while process-send-string is accepting it.
          (tt-mirror--send-input-line (tt-mirror--input-item-line item))
          (if no-predict (setq tt-mirror--hold tt-mirror--sent)
            (tt-mirror--predict event))
          t))))

(defun tt-mirror--send-bytes-now (bytes)
  "Send raw unibyte terminal BYTES as one numbered input item."
  (or (tt-mirror--position-defer #'tt-mirror--send-bytes-now bytes)
      (when (process-live-p tt-mirror--input-connection)
        (let ((item (tt-mirror--register-input-item bytes)))
          (tt-mirror--send-input-line (tt-mirror--input-item-line item))
          (setq tt-mirror--hold tt-mirror--sent)
          t))))

(defun tt-mirror--send-selection-now (window-id)
  "Send WINDOW-ID as an ordered numbered input item."
  (or (tt-mirror--position-defer #'tt-mirror--send-selection-now window-id)
      (when (process-live-p tt-mirror--input-connection)
        (let ((item (tt-mirror--register-input-item nil nil window-id)))
          (tt-mirror--send-input-line (tt-mirror--input-item-line item))
          t))))

(defun tt-mirror--send-line-now (kind payload)
  "Send ordered line-mode KIND and PAYLOAD, returning its number or nil.
Retain OPs from the rest of a compound edit if its live send disconnects."
  (let ((resume-op (and tt-mirror--resume-line-grant (equal kind "OP"))))
    (when (or resume-op (process-live-p tt-mirror--input-connection))
      (let ((item (list :n (cl-incf tt-mirror--sent)
                        :line-kind kind :line-payload payload
                        :time (float-time))))
        (setq tt-mirror--inflight-items
              (nconc tt-mirror--inflight-items (list item)))
        (when (or (and (process-live-p tt-mirror--input-connection)
                       (tt-mirror--send-input-line (tt-mirror--input-item-line item)))
                  resume-op)
          (setq tt-mirror--hold tt-mirror--sent)
          tt-mirror--sent)))))

(defun tt-mirror--submit-bytes (bytes &optional line-edit)
  "Submit encoded BYTES without blocking local editing.
When LINE-EDIT is non-nil, a reconnect assigns its eventual number back to
the active local edit.  Return the number, `queued', or nil."
  (cond
   ((and tt-mirror--connected
         (process-live-p tt-mirror--input-connection))
    (when (tt-mirror--send-bytes-now bytes) tt-mirror--sent))
   (tt-mirror--want
    (if (>= (length tt-mirror--queued-events) tt-mirror-input-queue-limit)
        (progn (message "tt-mirror: connecting… input queue full") nil)
      (setq tt-mirror--queued-events
            (nconc tt-mirror--queued-events
                   (list (list :bytes bytes :line-edit line-edit))))
      'queued))
   (t nil)))

(defun tt-mirror--flush-pending-input ()
  "Replay retained numbered items, then number and send newly queued events."
  (tt-mirror--replay-inflight-items)
  (when (process-live-p tt-mirror--input-connection)
    (tt-mirror--flush-queued-events)
    ;; The first snapshot is reconciled before the connection becomes live.
    (when (consp (plist-get tt-mirror--rga-line :recovering))
      (tt-mirror--rga-maybe-request tt-mirror-last-snapshot))))

(defun tt-mirror--flush-queued-events ()
  "Send queued events in order once both authenticated channels are ready."
  (while (and tt-mirror--queued-events tt-mirror--connected
              (process-live-p tt-mirror--connection)
              (process-live-p tt-mirror--input-connection))
    (let* ((entry (car tt-mirror--queued-events))
           (bytes (and (listp entry) (plist-get entry :bytes)))
           (selection (and (listp entry)
                           (plist-get entry :select-window)))
           (line-kind (and (listp entry) (plist-get entry :line-kind)))
           (grant (and (listp entry) (plist-get entry :grant-event)))
           (sent (cond (grant
                        (if (equal grant (plist-get tt-mirror--rga-line :id))
                            (let ((event (plist-get entry :event)))
                              (or (tt-mirror--rga-line-event event)
                                  (tt-mirror--send-event-now event)))
                          ;; A key typed into a lost draft must not reach a
                          ;; different host region, especially if it is RET.
                          (message "tt-mirror: queued key discarded; line grant ended")
                          t))
                       (selection
                        (tt-mirror--send-selection-now selection))
                       (line-kind
                        (tt-mirror--send-line-now
                         line-kind (plist-get entry :line-payload)))
                       (bytes (tt-mirror--send-bytes-now bytes))
                       (t (tt-mirror--send-event-now entry)))))
      (if sent
          (progn
            (setq tt-mirror--queued-events (cdr tt-mirror--queued-events))
            (when (and bytes (plist-get entry :line-edit)
                       tt-mirror--line-edit
                       (eq (plist-get tt-mirror--line-edit :commit-n) 'queued))
              (setq tt-mirror--line-edit
                    (plist-put tt-mirror--line-edit :commit-n
                               tt-mirror--sent)))
            (when (and bytes (listp (plist-get entry :line-edit)))
              (tt-mirror-native--number-queued-draft
               (plist-get entry :line-edit) tt-mirror--sent)))
        (setq tt-mirror--connected nil)))))

(defun tt-mirror--frame-notice-text (number)
  "The frame-change notice for NUMBER, at the frame's ordinary size and colour.
The projection remaps the phone's echo area to the large teal face
\(`tt-mirror-native--scale-echo-area'); this notice is not something to read
at a glance, so it carries the default face's absolute height and
foreground, which win over the relative remap (Joe, 2027-01-01: \"tt-mirror:
frame 2 in teal and the letters are too big\")."
  (let ((height (face-attribute 'default :height nil t))
        (fg (face-attribute 'default :foreground nil t)))
    (propertize (format "tt-mirror: frame %d" number)
                'face (append (and (integerp height) (list :height height))
                              (and (stringp fg) (not (equal fg "unspecified"))
                                   (list :foreground fg))))))

(defun tt-mirror--frame-notice (number)
  "Echo that the host now shows its frame NUMBER."
  (message "%s" (tt-mirror--frame-notice-text number)))

(defun tt-mirror-select-host-frame (number)
  "Ask the mirror tty to show its frame NUMBER in creation order."
  (interactive (list (or (tt-mirror-frame-key-number last-command-event)
                         (let ((base (event-basic-type last-command-event)))
                           (if (and (integerp base) (<= ?1 base ?9))
                               (- base ?0)
                             (read-number "Host frame (1–9): "))))))
  (unless (and tt-mirror--connected (eq tt-mirror--keyboard-role 'keyboard)
               (process-live-p tt-mirror--connection)
               (process-live-p tt-mirror--input-connection))
    (user-error "tt-mirror: frame switching needs the connected keyboard"))
  ;; Do not send private tty input to an older host (or an unowned pin).
  (unless (integerp (plist-get tt-mirror-last-snapshot :frame-number))
    (user-error "tt-mirror: this host does not offer numbered tty frames"))
  (tt-mirror--send-bytes-now (tt-mirror-frame-key-bytes number)))

(defun tt-mirror-send-event (event)
  "Send EVENT to the host, where it is typed into the mirrored frame.
With no connection, say so rather than drop the key silently."
  (if-let* ((number (tt-mirror-frame-key-number event)))
      (tt-mirror-select-host-frame number)
    (when (tt-mirror--sendable-event-p event)
      (when (and (not (eq tt-mirror--keyboard-role 'viewer))
                 (tt-mirror--kill-command-p event))
        (tt-mirror--finish-draft-before-kill))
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
       (t (message "tt-mirror: not connected"))))))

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

(defun tt-mirror--rga-selected-window (&optional snapshot)
  "Return SNAPSHOT's selected ordinary window payload."
  (seq-find (lambda (payload) (plist-get payload :selected))
            (plist-get (or snapshot tt-mirror-last-snapshot) :windows)))

(defun tt-mirror--rga-request-key (snapshot)
  "Return SNAPSHOT's selected grant identity, including its buffer."
  (let* ((mini-region (plist-get snapshot :input-region))
         (payload (and (not mini-region)
                       (tt-mirror--rga-selected-window snapshot)))
         (region (or mini-region
                     (and payload (plist-get payload :input-region))))
         (window-id (if mini-region
                        (plist-get snapshot :minibuffer-window-id)
                      (plist-get payload :id)))
         (buffer-id (if mini-region
                        (plist-get snapshot :minibuffer-buffer-id)
                      (plist-get payload :buffer-id))))
    (and (not (plist-get snapshot :command-input))
         region window-id buffer-id
         (list window-id buffer-id
               (plist-get region :revision)))))

(defun tt-mirror--ordinary-keys-pending-p ()
  "Non-nil while an ordinary (non-line) key is queued or unacknowledged."
  (or (seq-some (lambda (item) (not (and (listp item) (plist-get item :line-kind))))
                tt-mirror--queued-events)
      (seq-some (lambda (item) (not (plist-get item :line-kind)))
                tt-mirror--inflight-items)))

(defun tt-mirror--rga-maybe-request (snapshot)
  "Request a grant for SNAPSHOT's selected eligible input region."
  (let ((key (tt-mirror--rga-request-key snapshot)))
    (cond
     ((and tt-mirror-line-mode-enabled tt-mirror-native-frame-enabled
           (frame-live-p tt-mirror--native-frame)
           (eq tt-mirror--keyboard-role 'keyboard) key
           (not tt-mirror--position-run)
           (not (plist-get (tt-mirror--rga-selected-window snapshot) :mark-active))
           (not tt-mirror--rga-command-n)
           (not (tt-mirror--ordinary-keys-pending-p))
           (not tt-mirror--rga-begin-n)
           (or (not tt-mirror--rga-line)
               (equal key (plist-get tt-mirror--rga-line :recovering)))
           (not (equal key tt-mirror--rga-line-request))
           tt-mirror--connected
           (process-live-p tt-mirror--input-connection))
      (let ((number (tt-mirror--send-line-now
                     "BEGIN" (list :window (car key) :revision (nth 2 key)))))
        (when number
          (setq tt-mirror--rga-line-request key
                tt-mirror--rga-begin-n number))))
     (t
      ;; Nothing is being asked for: held keys are ordinary keys.
      (when (and tt-mirror--rga-held (not tt-mirror--rga-begin-n)
                 (not tt-mirror--rga-line))
        (tt-mirror--rga-release-held))))))

(defun tt-mirror--rga-window-selected-p (window-id)
  "Non-nil if keys typed now go to Zone window WINDOW-ID.
The host minibuffer has no projection window of its own; the snapshot says
whether it is selected."
  (if (equal window-id
             (plist-get tt-mirror-last-snapshot :minibuffer-window-id))
      (plist-get tt-mirror-last-snapshot :minibuffer-selected)
    (and (not (minibufferp (current-buffer)))
         (equal (window-parameter (selected-window)
                                  'tt-mirror-remote-window-id)
                window-id))))

(defun tt-mirror--rga-hold-event (event)
  "Hold line-edit EVENT while a BEGIN is unanswered; return non-nil if held."
  (when (and tt-mirror--rga-begin-n
             (not tt-mirror--rga-command-n)
             (not tt-mirror--rga-line)
             (let ((operation (tt-mirror--line-edit-operation event)))
               (and operation (not (eq operation :return))
                    (not (and (null tt-mirror--rga-held)
                              (tt-mirror--undo-goes-to-zone-p
                               operation nil)))))
             (tt-mirror--rga-window-selected-p
              (car tt-mirror--rga-line-request)))
    (unless tt-mirror--rga-held
      (let ((now (float-time)))
        (setq tt-mirror--rga-held-since now)
        (run-at-time tt-mirror-rga-hold-limit nil
                     #'tt-mirror--rga-hold-expired now)))
    (setq tt-mirror--rga-held (nconc tt-mirror--rga-held (list event)))
    t))

(defun tt-mirror--rga-hold-expired (since)
  "Send keys held since SINCE as ordinary keys if no grant has come.
Once a BEGIN is out, its answer (a grant or a refusal) releases the keys;
sent as keys before it, they reached Zone after the grant and ended it
(phone1, 2026-12-20, when Zone's snapshots paused for 1.5 s).  Keep
waiting then, up to three times the limit."
  (when (and tt-mirror--rga-held (not tt-mirror--rga-line)
             (equal tt-mirror--rga-held-since since))
    (if (and tt-mirror--rga-begin-n
             (< (- (float-time) since) (* 3 tt-mirror-rga-hold-limit)))
        (run-at-time tt-mirror-rga-hold-limit nil
                     #'tt-mirror--rga-hold-expired since)
      (tt-mirror--rga-release-held))))

(defun tt-mirror--rga-release-held ()
  "Apply held events under the current grant, or send them as keys."
  (let ((held tt-mirror--rga-held))
    (setq tt-mirror--rga-held nil tt-mirror--rga-begin-n nil
          tt-mirror--rga-held-since nil)
    (dolist (event held)
      (unless (tt-mirror--rga-line-event event)
        (tt-mirror-send-event event)))))

(defun tt-mirror--rga-projection-window (window-id &optional snapshot)
  "Return the native projection window for remote WINDOW-ID."
  (when (frame-live-p tt-mirror--native-frame)
    (let ((snapshot (or snapshot tt-mirror-last-snapshot)))
      (if (equal window-id (plist-get snapshot :minibuffer-window-id))
          (minibuffer-window tt-mirror--native-frame)
        (seq-find
         (lambda (window)
           (equal (window-parameter window 'tt-mirror-remote-window-id)
                  window-id))
         (window-list tt-mirror--native-frame 'no-minibuf))))))

(defun tt-mirror--rga-region (snapshot window-id)
  "Return SNAPSHOT's input region for remote WINDOW-ID."
  (if (equal window-id (plist-get snapshot :minibuffer-window-id))
      (plist-get snapshot :input-region)
    (plist-get (seq-find
                (lambda (payload)
                  (equal (plist-get payload :id) window-id))
                (plist-get snapshot :windows))
               :input-region)))

(defvar tt-mirror-lost-lines-buffer "*tt-mirror lost lines*"
  "Buffer that keeps the local text of each line grant the host ended.")

(defun tt-mirror--rga-mark-conflict (reason)
  "Release a line grant the host ended for REASON, keeping its local text.
The text goes to the kill ring and to `tt-mirror-lost-lines-buffer'; it is
never submitted.  The line itself is dropped, so the next snapshot paints the
host's input again and later keys travel normally (before 2026-12-20 the dead
line kept capturing every editing key, and on phone1 no key reached Zone)."
  (when-let* ((state tt-mirror--rga-line))
    (let ((text (plist-get state :text)))
      (when (and (stringp text) (not (string-empty-p text)))
        (kill-new text)
        (with-current-buffer (get-buffer-create tt-mirror-lost-lines-buffer)
          (goto-char (point-max))
          (insert (format-time-string "%F %T ") (format "%s: " reason)
                  text "\n")))
      (setq tt-mirror--rga-line nil
            tt-mirror--rga-deferred-ops nil)
      (message "tt-mirror: line grant lost (%s)%s%s" reason
               (if (and (stringp text) (not (string-empty-p text)))
                   (format "; text kept in the kill ring and %s"
                           tt-mirror-lost-lines-buffer)
                 "")
               (if (plist-get state :after-recovery)
                   "; deferred keys not sent" "")))))

(defun tt-mirror--rga-row-break-before-p (pos gutter)
  "Non-nil when POS starts a projected row, after its GUTTER, below another row."
  (and (> (line-beginning-position) (point-min))
       (= (- pos (save-excursion (goto-char pos) (line-beginning-position)))
          gutter)))

;; Agent REPLs on Zone (agent-chat with `agent-chat-hide-markup') hide the
;; `*' and `\=`' of markdown emphasis in the input line and show the text in
;; italic, bold or code faces.  The host's screen rows then hold fewer
;; characters than the line, so the locator could not find a line containing
;; *shell* and painted nothing, and the locally painted line showed the stars
;; and no italics (Joe, phone2, 2026-12-21).  The locator skips delimiters the
;; host hides, and once it has had to, the painted line is decorated the same
;; way as agent-chat does.
(defconst tt-mirror--rga-markup-delimiters '(?* ?`)
  "Characters the host may hide in a granted line.")

(defvar tt-mirror--rga-markup-seen nil
  "Non-nil when the last locate skipped a delimiter the host hides.")

(defun tt-mirror--rga-decorate (start end)
  "Show markdown emphasis between START and END as agent-chat does on Zone.
Hide the delimiters with an empty `display' and apply the faces.  The
patterns are agent-chat's: **bold**, *italic* (not touching another star),
and `code`."
  (let ((inhibit-read-only t)
        (from (max (point-min) (1- start)))
        (to (min (point-max) (1+ end))))
    (remove-text-properties start end '(display nil face nil))
    (save-excursion
      (goto-char from)
      (while (re-search-forward "\\(\\*\\*\\)\\([^*]+?\\)\\(\\*\\*\\)" to t)
        (put-text-property (match-beginning 1) (match-end 1) 'display "")
        (put-text-property (match-beginning 3) (match-end 3) 'display "")
        (put-text-property (match-beginning 2) (match-end 2) 'face 'bold))
      (goto-char from)
      (while (re-search-forward "\\([^*]\\*\\)\\([^*\n]+?\\)\\(\\*[^*]\\)" to t)
        (unless (eq (char-before (match-beginning 1)) ?*)
          (put-text-property (1- (match-end 1)) (match-end 1) 'display "")
          (put-text-property (match-beginning 3) (1+ (match-beginning 3))
                             'display "")
          (put-text-property (match-beginning 2) (match-end 2) 'face 'italic))
        (goto-char (1- (match-end 0))))
      (goto-char from)
      (while (re-search-forward "\\(`\\)\\([^`\n]+?\\)\\(`\\)" to t)
        (unless (or (eq (char-before (match-beginning 1)) ?`)
                    (eq (char-after (match-end 3)) ?`))
          (put-text-property (match-beginning 1) (match-end 1) 'display "")
          (put-text-property (match-beginning 3) (match-end 3) 'display "")
          (put-text-property (match-beginning 2) (match-end 2)
                             'face '(:background "#3a3a3a" :foreground "#a9dc76")))))))

(defun tt-mirror--rga-locate-text (window text point &optional faces)
  "Return (START . END) of TEXT in WINDOW's projection, or nil.
When FACES is supplied, set its matched source slots to their projected face.
Initialize its slots to \='unshown so skipped characters keep that value.
WINDOW's point stands POINT characters into TEXT, as the host drew it.  The
projection joins the host's screen rows with newlines, each row after its
line-number gutter; a wrapped row ends with the terminal's `\\' continuation
mark, and a row break at a word wrap drops the space there.  All of these are
skipped.  Every other character must match TEXT, so a buffer that
does not hold TEXT (not yet redrawn, or drawn differently) gives nil, and the
caller paints nothing rather than paint at a guessed offset.  Before
2026-12-21 the start was taken as window point minus POINT, which is short by
one character per row break: phone2 showed \"MyMy one sentence\"."
  (with-current-buffer (window-buffer window)
    (let* ((gutter (or (plist-get tt-mirror-native--payload :line-number-width) 0))
           (p (window-point window))
           (i (min point (length text)))
           (n (length text)))
      (catch 'fail
        ;; Backward from the cursor to the start of TEXT.
        (while (> i 0)
          (let ((c (aref text (1- i))))
            (cond
             ;; A row break first: otherwise a space in TEXT matches the
             ;; next row's gutter.
             ((and (not (eq c ?\n))
                   (save-excursion
                     (goto-char p)
                     (tt-mirror--rga-row-break-before-p p gutter)))
              (setq p (save-excursion (goto-char p)
                                      (1- (line-beginning-position))))
              ;; A wrapped row ends with the terminal's continuation mark.
              (when (and (not (eq c ?\\)) (eq (char-before p) ?\\))
                (setq p (1- p)))
              (when (and (memq c '(?\s ?\t)) (not (eq (char-before p) c)))
                (setq i (1- i))))
             ((and (> p (point-min)) (eq (char-before p) c))
              (setq p (1- p) i (1- i)))
             ((and (memq c '(?\s ?\t))
                   (save-excursion (goto-char p) (eolp)))
              ;; A trailing space the row does not show.
              (setq i (1- i)))
             ((memq c tt-mirror--rga-markup-delimiters)
              ;; A markdown delimiter the host hides (agent-chat REPLs).
              (setq tt-mirror--rga-markup-seen t i (1- i)))
             (t (throw 'fail nil)))))
        (let ((start p) (j 0))
          ;; Forward over the whole of TEXT to its end.
          (while (< j n)
            (let ((c (aref text j)))
              (cond
               ((and (< p (point-max)) (eq (char-after p) c))
                (when faces (aset faces j (get-text-property p 'face)))
                (setq p (1+ p) j (1+ j)))
               ((and (< p (point-max))
                     (or (eq (char-after p) ?\n)
                         (and (not (eq c ?\\)) (eq (char-after p) ?\\)
                              (eq (char-after (1+ p)) ?\n))))
                ;; A row break, with or without the continuation mark: skip
                ;; it and the next row's gutter.  A space the wrap dropped is
                ;; consumed here as well.
                (when (eq (char-after p) ?\\) (setq p (1+ p)))
                (setq p (min (point-max) (+ p 1 gutter)))
                (when (and (memq c '(?\s ?\t)) (not (eq (char-after p) c)))
                  (setq j (1+ j))))
               ((and (memq c '(?\s ?\t)) (= p (point-max)))
                (setq j (1+ j)))
               ((memq c tt-mirror--rga-markup-delimiters)
                (setq tt-mirror--rga-markup-seen t j (1+ j)))
               (t (throw 'fail nil)))))
          (cons start p))))))

(defun tt-mirror--rga-apply-host-faces (start text paint)
  "Restore the unchanged faces from PAINT onto TEXT at START.
PAINT pairs the host's source text with its per-character faces."
  (when paint
    (let ((faces (cdr paint)))
      (pcase-let ((`(,prefix ,old-end ,new-end)
                   (tt-mirror--rga-common-change (car paint) text)))
        (dotimes (index (length text))
          (let ((source (cond ((< index prefix) index)
                              ((>= index new-end) (+ old-end (- index new-end))))))
            (when source
              (let ((face (aref faces source))
                    (pos (+ start index)))
                (unless (or (eq face 'unshown)
                            (equal face (get-text-property pos 'face)))
                  (put-text-property pos (1+ pos) 'face face))))))))))

(defun tt-mirror--rga-style-line (start text state)
  "Apply markdown, authoritative faces and any conflict face to TEXT at START."
  (let ((end (+ start (length text)))
        (paint (plist-get state :host-paint)))
    (cond ((plist-get state :markup) (tt-mirror--rga-decorate start end))
          (paint (remove-text-properties start end '(face nil))))
    (tt-mirror--rga-apply-host-faces start text paint)
    (when (plist-get state :conflict)
      (add-text-properties start end '(face error)))))

(defun tt-mirror--rga-painted-span (buffer state)
  "Return (START . END) of STATE's painted text in BUFFER, if it is still there."
  (let ((start (plist-get state :buffer-start))
        (painted (plist-get state :painted)))
    (when (and (integerp start) (stringp painted))
      (with-current-buffer buffer
        (let ((end (+ start (length painted))))
          (and (<= (point-min) start) (<= end (point-max))
               (equal (buffer-substring-no-properties start end) painted)
               (cons start end)))))))

(defun tt-mirror--rga-restore (&optional fresh-snapshot)
  "Paint retained granted line state over its native projection region.
After a host redraw (FRESH-SNAPSHOT) the line is found from the host's text and
cursor; otherwise from the text this terminal painted.  Each falls back to the
other, and when neither text is in the buffer nothing is painted."
  (when-let* ((state tt-mirror--rga-line)
              (window (tt-mirror--rga-projection-window
                       (plist-get state :window) tt-mirror-last-snapshot))
              (buffer (window-buffer window))
              (region (tt-mirror--rga-region
                       tt-mirror-last-snapshot (plist-get state :window))))
    (let* ((host-text (or (plist-get region :text) ""))
           (host (lambda ()
                   (let* ((tt-mirror--rga-markup-seen nil)
                          (faces (make-vector (length host-text) 'unshown))
                          (found (tt-mirror--rga-locate-text
                                  window host-text
                                  (or (plist-get region :point) 0) faces)))
                     (when found
                       (setq state (plist-put state :host-paint (cons host-text faces)))
                       (when tt-mirror--rga-markup-seen
                         (setq state (plist-put state :markup t))))
                     found)))
           (span (if fresh-snapshot
                     (or (funcall host)
                         (tt-mirror--rga-painted-span buffer state))
                   (or (tt-mirror--rga-painted-span buffer state)
                       (funcall host))))
           (text (plist-get state :text))
           (point (min (plist-get state :point) (length text))))
      (when span
        (with-current-buffer buffer
          (let ((inhibit-read-only t)
                (start (car span)))
            (delete-region start (cdr span))
            (goto-char start)
            (insert text)
            (tt-mirror--rga-style-line start text state)
            (goto-char (+ start point))
            (set-window-point window (point))
            (setq state (plist-put state :buffer-start start)
                  tt-mirror--rga-line (plist-put state :painted text))))))))

(defun tt-mirror--rga-recover (snapshot ended)
  "Request a fresh grant only for the region released by the old grant."
  (tt-mirror--rga-suspend t)
  (when tt-mirror--rga-line
    (let* ((key (tt-mirror--rga-request-key snapshot))
           (text (plist-get (tt-mirror--snapshot-input-region snapshot) :text))
           (revision (plist-get ended :revision)))
      (if (and key (stringp text) (stringp revision)
               (equal (butlast key) (plist-get tt-mirror--rga-line :scope))
               (equal revision (nth 2 key))
               (equal revision (secure-hash 'sha1 text))
               (not (eq tt-mirror--keyboard-role 'viewer))
               (not (tt-mirror--ordinary-keys-pending-p)))
          (setq tt-mirror--rga-line
                (plist-put tt-mirror--rga-line :recovering key))
        (tt-mirror--rga-mark-conflict 'owner-disconnected)
        (setq tt-mirror--rga-line-request key)))))

(defun tt-mirror--rga-adopt (snapshot wire)
  "Adopt WIRE, rebasing a verified reconnect draft on its fresh ids."
  (let* ((draft tt-mirror--rga-line)
         (recovery (plist-get draft :recovering))
         (window (plist-get wire :window))
         (key (tt-mirror--rga-request-key snapshot))
         (region (tt-mirror--rga-region snapshot window))
         (doc (futon4a-together-from-runs (plist-get wire :runs)))
         (text (futon4a-together-text doc)))
    (cond
     ((and recovery
           (not (and tt-mirror--rga-begin-n
                     (equal recovery tt-mirror--rga-line-request)
                     (equal recovery key) (equal window (car key))
                     (equal text (plist-get region :text))
                     (equal (secure-hash 'sha1 text) (nth 2 key)))))
      (tt-mirror--rga-mark-conflict 'owner-disconnected)
      (setq tt-mirror--rga-line-request key
            tt-mirror--rga-begin-n nil))
     (region
      (setq tt-mirror--rga-line
            (list :id (plist-get wire :id) :window window :doc doc :text text
                  :scope (and (equal window (car key)) (butlast key))
                  :point (plist-get region :point) :undo nil :last-n 0)
            tt-mirror--rga-line-request nil)
      (when recovery
        (let ((target (plist-get draft :text)))
          (unless (equal text target)
            (tt-mirror--rga-apply-change
             (list target (plist-get draft :point) (plist-get draft :undo))))))
      (tt-mirror--rga-release-held)
      ;; The recovered OPs must precede the command and every later key.
      (dolist (event (plist-get draft :after-recovery))
        (tt-mirror-send-event event))))))

(defun tt-mirror--rga-reconcile (snapshot)
  "Reconcile local granted line state with authoritative SNAPSHOT."
  (let* ((command-input (plist-get snapshot :command-input))
         (wire (and (not command-input) (plist-get snapshot :line-grant)))
         (ended (plist-get snapshot :line-grant-ended))
         (acked (or (plist-get snapshot :acked) 0))
         (adopted nil))
    (cond
     ;; END can be acknowledged separately from the command. Keep the
     ;; ending grant as the paint barrier, even after its client-ended notice.
     ((and (tt-mirror--rga-handover-pending-p acked)
           (or (not ended) (eq (plist-get ended :reason) 'client-ended)))
      nil)
     ((and tt-mirror--rga-line ended
           (equal (plist-get ended :id) (plist-get tt-mirror--rga-line :id)))
      (pcase (plist-get ended :reason)
        ('client-ended
         ;; Do not immediately reacquire the line that an ordinary key is
         ;; about to leave.  A different buffer/revision has a different key
         ;; and is granted normally after the command completes.
         (setq tt-mirror--rga-line nil
               tt-mirror--rga-line-request
               (tt-mirror--rga-request-key snapshot)))
        ('owner-disconnected
         (unless (consp (plist-get tt-mirror--rga-line :recovering))
           (tt-mirror--rga-recover snapshot ended)))
        (reason (tt-mirror--rga-mark-conflict reason))))
     ((and wire tt-mirror--rga-command-n)
      ;; A late grant cannot take keys sent after a command.
      nil)
     ((and wire
           (or (not tt-mirror--rga-line)
               (not (equal (plist-get wire :id)
                           (plist-get tt-mirror--rga-line :id)))))
      (when (require 'futon4a-together nil t)
        (tt-mirror--rga-adopt snapshot wire)
        (setq adopted t)))
     ((and wire (plist-get tt-mirror--rga-line :recovering))
      ;; An older snapshot can still show the grant before the disconnect.
      nil)
     ((and tt-mirror--rga-line (not wire)
           (not (plist-get tt-mirror--rga-line :conflict)))
      (tt-mirror--rga-mark-conflict 'grant-disappeared))
     ((and tt-mirror--rga-line wire
           (>= acked (or (plist-get tt-mirror--rga-line :last-n) 0)))
      ;; Once all local operations are acknowledged, adopt the host's compact
      ;; run representation.  While any are in flight, repaint the local doc.
      (let ((doc (futon4a-together-from-runs (plist-get wire :runs))))
        (setq tt-mirror--rga-line
              (plist-put tt-mirror--rga-line :doc doc))
        (setq tt-mirror--rga-line
              (plist-put tt-mirror--rga-line :text
                         (futon4a-together-text doc))))))
    (when command-input
      ;; A late grant cannot take a head key.  Forget the old request
      ;; even when the command later leaves the same revision selected.
      (setq tt-mirror--rga-line-request nil)
      (when tt-mirror--rga-held (tt-mirror--rga-release-held)))
    (when (and (consp (plist-get tt-mirror--rga-line :recovering))
               (or (not (equal (plist-get tt-mirror--rga-line :recovering)
                               (tt-mirror--rga-request-key snapshot)))
                   (eq tt-mirror--keyboard-role 'viewer)
                   (and tt-mirror--rga-begin-n (>= acked tt-mirror--rga-begin-n))))
      (tt-mirror--rga-mark-conflict 'owner-disconnected)
      (setq tt-mirror--rga-line-request (tt-mirror--rga-request-key snapshot)
            tt-mirror--rga-begin-n nil))
    (when (and tt-mirror--rga-begin-n (not tt-mirror--rga-line)
               (>= acked tt-mirror--rga-begin-n))
      ;; The host has read the BEGIN and granted nothing: the held keys are
      ;; ordinary keys after all.
      (tt-mirror--rga-release-held))
    (when (and tt-mirror--rga-command-n (>= acked tt-mirror--rga-command-n))
      ;; The command can leave the same window and revision selected.
      (setq tt-mirror--rga-command-n nil tt-mirror--rga-line-request nil))
    (unless (or tt-mirror--rga-command-n
                (tt-mirror--rga-handover-pending-p acked)
                (eq t (plist-get tt-mirror--rga-line :recovering)))
      ;; Adoption may already have painted the missing text.  In particular
      ;; an empty host string always matches, even inside a painted line.
      (tt-mirror--rga-restore (not adopted)))
    (tt-mirror--rga-maybe-request snapshot)))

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
       ((and (integerp commit) (>= acked commit))
        (tt-mirror--cancel-line-edit))
       ;; The host can publish the committed text before phoneclient's ack file
       ;; advances.  Once that authoritative text matches, retaining and
       ;; reapplying the local copy at the host's new cursor duplicates it.
       ((and commit region
             (equal (plist-get region :text)
                    (plist-get tt-mirror--line-edit :text)))
        (tt-mirror--cancel-line-edit))
       ((and (not commit) region
             (not (equal (plist-get region :revision)
                         (plist-get tt-mirror--line-edit :revision))))
        ;; The host changed the line underneath an uncommitted local edit.
        (tt-mirror--cancel-line-edit))))))

(defun tt-mirror--line-edit-refresh (&optional snapshot)
  "Paint `tt-mirror--line-edit' over the current host prompt picture.
When SNAPSHOT is non-nil, the buffer has just been redrawn from that
authoritative snapshot; reset the replacement origin and painted text from it."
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
                 (region (and snapshot
                              (tt-mirror--snapshot-input-region snapshot)))
                 (painted (if (and region (stringp (plist-get region :text)))
                              (plist-get region :text)
                            (or (plist-get tt-mirror--line-edit :painted)
                                base)))
                 (local-point (plist-get tt-mirror--line-edit :point))
                 (start (or (and snapshot cursor region
                                 (- cursor (plist-get region :point)))
                            (plist-get tt-mirror--line-edit :buffer-start)
                            (and cursor (- cursor host-point))))
                 (end (and start (+ start (length painted)))))
            (when (and start end (<= (point-min) start cursor end (point-max))
                       (= (line-number-at-pos start) (line-number-at-pos end)))
              (let ((inhibit-read-only t))
                (delete-region start end)
                (goto-char start)
                ;; This is an authoritative local edit buffer, not a guessed
                ;; host echo.  The late-prediction underline would falsely
                ;; present every healthy line-mode keystroke as stalled.
                (insert text)
                (goto-char (+ start (min local-point (length text))))
                (tt-mirror--cursor-at (point))
                (setq tt-mirror--line-edit
                      (plist-put tt-mirror--line-edit :buffer-start start))
                (setq tt-mirror--line-edit
                      (plist-put tt-mirror--line-edit :painted text))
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

(defun tt-mirror--kill-command-p (event)
  "Whether EVENT must operate on the host's kill ring."
  (member event (list ?\C-k ?\C-y ?\C-w 'M-backspace
                      (aref (kbd "M-DEL") 0) (aref (kbd "M-d") 0)
                      (aref (kbd "M-w") 0) (aref (kbd "M-y") 0))))

(defun tt-mirror--line-edit-operation (event)
  "Return a local line-edit operation for EVENT, or nil."
  (cond
   ((plist-get tt-mirror-last-snapshot :command-input) nil)
   ((and (characterp event) (>= event 32) (/= event 127)) (cons :insert event))
   ;; Android keyboards send the `backspace' function key, not DEL; without
   ;; it, backspace ended the grant and went to Zone as a key, and the phone
   ;; showed the line twice (phone2, 2026-12-21).
   ((memq event (list (aref (kbd "DEL") 0) ?\C-h 'backspace)) :delete-backward)
   ((memq event (list ?\C-d 'delete)) :delete-forward)
   ;; Kill, copy, yank and yank-pop belong to Zone.  An ordinary event
   ;; ends the grant before it is numbered, after all preceding OPs.
   ((memq event (list ?\C-b 'left)) :backward)
   ((memq event (list ?\C-f 'right)) :forward)
   ((eq event ?\C-a) :beginning)
   ((eq event ?\C-e) :end)
   ((equal event (aref (kbd "M-b") 0)) :backward-word)
   ((equal event (aref (kbd "M-f") 0)) :forward-word)
   ((memq event (list ?\C-_ ?\C-/)) :undo)
   ((memq event (list ?\C-m 'return)) :return)))

(defun tt-mirror--undo-goes-to-zone-p (operation undo)
  "Return non-nil when OPERATION is an undo with no local UNDO entries.
The local draft only remembers its own edits.  After a kill, a yank or any
other command that ran on Zone, the grant or draft starts again with an empty
list, and C-/ has to reach Zone's own undo (phone2, 2027-01-01: C-/ after
M-DEL did nothing)."
  (and (eq operation :undo) (null undo)))

(defun tt-mirror-native--draft-for-window (window-id)
  "Return (KEY . DRAFT) for WINDOW-ID, if one is retained."
  (let (found)
    (maphash (lambda (key draft)
               (when (and (not found) (equal (car key) window-id))
                 (setq found (cons key draft))))
             tt-mirror-native--drafts)
    found))

(defun tt-mirror-native--mark-conflict (key draft reason)
  "Retain DRAFT at KEY as a conflict with REASON."
  (unless (plist-get draft :conflict)
    (message "tt-mirror: native draft conflict in %s: %s" (car key) reason))
  (puthash key (plist-put draft :conflict reason) tt-mirror-native--drafts))

(defun tt-mirror-native--cancel-queued-draft (key)
  "Remove the unsent draft submission for KEY from the input queue."
  (setq tt-mirror--queued-events
        (seq-remove
         (lambda (entry)
           (and (listp entry) (equal (plist-get entry :line-edit) key)))
         tt-mirror--queued-events)))

(defun tt-mirror-native-drafts-reconcile (snapshot)
  "Reconcile keyed native drafts against authoritative SNAPSHOT."
  (let ((acked (or (plist-get snapshot :acked) 0)) removals conflicts)
    (maphash
     (lambda (key draft)
       (let* ((payload
               (seq-find (lambda (candidate)
                           (equal (plist-get candidate :id) (car key)))
                         (plist-get snapshot :windows)))
              (region (and payload (plist-get payload :input-region)))
              (commit (plist-get draft :commit-n)))
         (cond
          ((not payload)
           (push (list key draft "remote window was removed") conflicts))
          ((not region)
           (push (list key draft "input region is no longer editable on Zone")
                 conflicts))
          ((and (eq commit 'queued)
                (or (not (equal (plist-get region :text)
                                (plist-get draft :base)))
                    (not (equal (plist-get region :revision) (cdr key)))))
           (push (list key draft
                       "input changed on Zone before queued draft reconnect")
                 conflicts))
          ((and (integerp commit) (>= acked commit)) (push key removals))
          ((and commit region
                (equal (plist-get region :text) (plist-get draft :text)))
           (push key removals))
          ((and (not commit) region
                (not (equal (plist-get region :revision) (cdr key))))
           (push (list key draft "input revision changed on Zone") conflicts)))))
     tt-mirror-native--drafts)
    (dolist (key removals)
      (when (eq (plist-get (gethash key tt-mirror-native--drafts) :commit-n)
                'queued)
        (tt-mirror-native--cancel-queued-draft key))
      (remhash key tt-mirror-native--drafts))
    (dolist (conflict conflicts)
      (when (eq (plist-get (cadr conflict) :commit-n) 'queued)
        (tt-mirror-native--cancel-queued-draft (car conflict)))
      (apply #'tt-mirror-native--mark-conflict conflict))))

(defun tt-mirror-native--restore-draft (buffer payload window)
  "Reapply BUFFER's retained draft over authoritative PAYLOAD in WINDOW."
  (when-let* ((entry (tt-mirror-native--draft-for-window
                      (plist-get payload :id)))
              (key (car entry))
              (draft (cdr entry)))
    (with-current-buffer buffer
      (let* ((region (plist-get payload :input-region))
             (painted (or (plist-get region :text) (plist-get draft :base) ""))
             (text (plist-get draft :text))
             (tt-mirror--rga-markup-seen nil)
             (faces (and region (make-vector (length painted) 'unshown)))
             (span (and region
                        (tt-mirror--rga-locate-text
                         window painted (or (plist-get region :point) 0) faces)))
             ;; When the host text cannot be aligned, fall back to point
             ;; arithmetic as before: the draft is restored, only unstyled.
             (start (cond (span (car span))
                          (region (- (window-point window)
                                     (or (plist-get region :point) 0)))
                          (t (plist-get draft :buffer-start))))
             (end (if span (cdr span) (and start (+ start (length painted))))))
        (when (and start end (<= (point-min) start end (point-max)))
          (let ((inhibit-read-only t))
            (delete-region start end)
            (goto-char start)
            (insert text)
            (when span
              (tt-mirror--rga-style-line
               start text (list :host-paint (cons painted faces)
                                :markup tt-mirror--rga-markup-seen)))
            (goto-char (+ start (min (plist-get draft :point) (length text))))
            (set-window-point window (point))
            (setq tt-mirror-native--draft-key key)
            (puthash key (plist-put draft :buffer-start start)
                     tt-mirror-native--drafts)))))))

(defun tt-mirror-native--start-draft ()
  "Start a keyed draft in the current native projection leaf."
  (let* ((payload tt-mirror-native--payload)
         (region (and payload (plist-get payload :input-region)))
         (key (and region
                   (cons (plist-get payload :id)
                         (plist-get region :revision)))))
    (when (and key (stringp (plist-get region :text))
               (not (string-match-p "\n" (plist-get region :text))))
      (let ((draft (list :text (plist-get region :text)
                         :base (plist-get region :text)
                         :point (plist-get region :point)
                         :buffer-start (- (point) (plist-get region :point))
                         :undo nil)))
        (puthash key draft tt-mirror-native--drafts)
        (setq tt-mirror-native--draft-key key)
        draft))))

(defun tt-mirror--prompt-bytes (draft submit preserve-point)
  "Encode a legacy DRAFT handover, preserving point before a host command."
  (let* ((events (append
                  (list ?\C-e)
                  (make-list (length (plist-get draft :base))
                             (aref (kbd "DEL") 0))
                  (string-to-list (plist-get draft :text))
                  (cond (submit (list ?\C-m))
                        (preserve-point
                         (make-list (- (length (plist-get draft :text))
                                       (plist-get draft :point)) ?\C-b))))))
    (apply #'concat (mapcar #'tt-mirror-encode events))))

(defun tt-mirror-native--submit-draft (key draft &optional handover)
  "Send DRAFT at KEY.  With HANDOVER, restore point instead of submitting."
  (let* ((bytes (tt-mirror--prompt-bytes draft (not handover) handover))
         (commit (tt-mirror--submit-bytes bytes key)))
    (when commit
      (puthash key (plist-put draft :commit-n commit) tt-mirror-native--drafts)
      t)))

(defun tt-mirror-native--apply-draft-operation (operation)
  "Apply local draft OPERATION in the current native leaf buffer."
  (let* ((key (or tt-mirror-native--draft-key
                  (progn (tt-mirror-native--start-draft)
                         tt-mirror-native--draft-key)))
         (draft (and key (gethash key tt-mirror-native--drafts))))
    (when (and draft (not (plist-get draft :conflict))
               (not (plist-get draft :commit-n)))
      (if (eq operation :return)
          (tt-mirror-native--submit-draft key draft)
        (let* ((start (plist-get draft :buffer-start))
               (old-text (plist-get draft :text))
               (old-point (plist-get draft :point))
               (end (+ start (length old-text)))
               (before-size (buffer-size))
               (undo (cons (cons old-text old-point) (plist-get draft :undo)))
               (inhibit-read-only t))
          (goto-char (+ start old-point))
          (pcase operation
            (`(:insert . ,char) (insert (char-to-string char)))
            (:delete-backward
             (when (> (point) start) (delete-region (1- (point)) (point))))
            (:delete-forward
             (when (< (point) end) (delete-region (point) (1+ (point)))))
            (:backward (when (> (point) start) (backward-char 1)))
            (:forward (when (< (point) end) (forward-char 1)))
            (:beginning (goto-char start))
            (:end (goto-char end))
            (:backward-word
             (goto-char (+ start (tt-mirror--line-edit-move-word
                                  old-point -1 old-text))))
            (:forward-word
             (goto-char (+ start (tt-mirror--line-edit-move-word
                                  old-point 1 old-text))))
            (:undo
             (when-let* ((prior (car (plist-get draft :undo))))
               (delete-region start end)
               (goto-char start) (insert (car prior))
               (goto-char (+ start (cdr prior)))
               (setq undo (cdr (plist-get draft :undo))))))
          (let* ((new-end (+ end (- (buffer-size) before-size)))
                 (new-text (buffer-substring-no-properties start new-end)))
            (setq draft (plist-put draft :text new-text)
                  draft (plist-put draft :point (- (point) start))
                  draft (plist-put draft :undo undo))
            (puthash key draft tt-mirror-native--drafts)
            t))))))

(defun tt-mirror-native-draft-event (event)
  "Handle EVENT in a native projection draft; return non-nil if owned."
  (when (and tt-mirror-native-drafts-enabled
             (not tt-mirror--rga-command-n)
             (tt-mirror--line-edit-operation event))
    (let ((operation (tt-mirror--line-edit-operation event)))
    (let* ((key tt-mirror-native--draft-key)
           (draft (and key (gethash key tt-mirror-native--drafts)))
           (conflict (and draft (plist-get draft :conflict))))
      (cond
       ((and (not conflict)
             (tt-mirror--undo-goes-to-zone-p
              operation (and draft (plist-get draft :undo))))
        nil)
       (conflict
          (progn
            ;; A retained draft still owns its editing keys after the host
            ;; input region disappears.  Do not let them fall through into
            ;; agent output which has since become read-only.
            (message "tt-mirror: draft is stale; %s" conflict)
            t))
       (t (tt-mirror-native--apply-draft-operation operation)))))))

(defun tt-mirror-native--number-queued-draft (key number)
  "Assign reconnect NUMBER to the queued native draft at KEY."
  (when-let* ((draft (gethash key tt-mirror-native--drafts)))
    (when (eq (plist-get draft :commit-n) 'queued)
      (puthash key (plist-put draft :commit-n number)
               tt-mirror-native--drafts))))

(defun tt-mirror--start-line-edit ()
  "Start local editing from the current snapshot prompt, if safe."
  (let* ((region (tt-mirror--snapshot-input-region))
         (buffer-name (if (and (eq (plist-get region :kind) 'minibuffer)
                               tt-mirror--cursor-in-mini)
                          " *tt-mirror-mini*"
                        "*tt-mirror*"))
         (cursor (with-current-buffer (get-buffer-create buffer-name)
                   (tt-mirror--cursor-pos))))
    (when (and region (stringp (plist-get region :text))
               (not (string-match-p "\n" (plist-get region :text))))
      (setq tt-mirror--line-edit
            (list :kind (plist-get region :kind)
                  :revision (plist-get region :revision)
                  :base (plist-get region :text)
                  :text (plist-get region :text)
                  :painted (plist-get region :text)
                  :host-point (plist-get region :point)
                  :buffer-start (and cursor
                                     (- cursor (plist-get region :point)))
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
      (:delete-forward
       (when (< point (length text))
         (setq text (concat (substring text 0 point)
                            (substring text (1+ point))))))
      (:backward (setq point (max 0 (1- point))))
      (:forward (setq point (min (length text) (1+ point))))
      (:beginning (setq point 0))
      (:end (setq point (length text)))
      (:backward-word (setq point (tt-mirror--line-edit-move-word point -1 text)))
      (:forward-word (setq point (tt-mirror--line-edit-move-word point 1 text)))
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

(defun tt-mirror--line-edit-flush (&optional submit preserve-point)
  "Replace the prompt, appending RET for SUBMIT or restoring PRESERVE-POINT."
  (when (and tt-mirror--line-edit
             (not (plist-get tt-mirror--line-edit :commit-n)))
    (when (timerp tt-mirror--line-edit-timer)
      (cancel-timer tt-mirror--line-edit-timer))
    (setq tt-mirror--line-edit-timer nil)
    ;; Delete the old input from its end instead of C-k: replacing a prompt
    ;; must not overwrite the host's kill ring with an implementation detail.
    (let* ((bytes (tt-mirror--prompt-bytes tt-mirror--line-edit submit preserve-point))
           ;; phoneclient writes one KEY payload completely before publishing
           ;; its number.  A whole replacement is therefore one atomic,
           ;; replayable item rather than a synchronous loop of key sends.
           (commit (tt-mirror--submit-bytes bytes t)))
      (when commit
        (setq tt-mirror--line-edit
              (plist-put tt-mirror--line-edit :commit-n commit))))))

(defun tt-mirror--finish-draft-before-kill ()
  "Hand off any unsent legacy draft before the host acts at its point.
An RGA grant already has ordered OPs and needs only the normal END."
  (when (and tt-mirror--line-edit (not (plist-get tt-mirror--line-edit :commit-n)))
    (tt-mirror--line-edit-flush nil t))
  (when-let* ((key (and tt-mirror-native-drafts-enabled tt-mirror-native--draft-key))
              (draft (gethash key tt-mirror-native--drafts)))
    (when (and (not (plist-get draft :commit-n)) (not (plist-get draft :conflict)))
      (tt-mirror-native--submit-draft key draft t))))

(defun tt-mirror--line-edit-event (event)
  "Handle EVENT locally in an advertised prompt; return non-nil if owned."
  (let ((operation (tt-mirror--line-edit-operation event)))
    (when (and tt-mirror-line-mode-enabled
               (not tt-mirror--rga-command-n)
               ;; With the native frame, line mode is the grant; until one
               ;; arrives keys go to Zone directly.  The prompt-edit path
               ;; took the RET that ended a grant and retyped the line, and
               ;; on phone1 it took the keys typed before the minibuffer
               ;; snapshot arrived and rebuilt them on a stale base
               ;; (C-e, DELs, "*ce-repl:..."; 2026-12-20).
               (not (and tt-mirror-native-frame-enabled
                         (frame-live-p tt-mirror--native-frame)))
               operation
               ;; Do not replace a committed edit with a new one built from
               ;; the still-stale snapshot.  Let the ordinary numbered key
               ;; path handle input until this commit is acknowledged.
               (not (and tt-mirror--line-edit
                         (plist-get tt-mirror--line-edit :commit-n)))
               (or (and tt-mirror--line-edit
                        (not (plist-get tt-mirror--line-edit :commit-n)))
                   (tt-mirror--start-line-edit)))
      (if (eq operation :return)
          (tt-mirror--line-edit-flush t)
        (tt-mirror--line-edit-apply operation))
      t)))

(defun tt-mirror--rga-transform (text point undo operation)
  "Return (TEXT POINT UNDO) after applying local OPERATION."
  (let ((old (cons text point)))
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
      (:delete-forward
       (when (< point (length text))
         (setq text (concat (substring text 0 point)
                            (substring text (1+ point))))))
      (:backward (setq point (max 0 (1- point))))
      (:forward (setq point (min (length text) (1+ point))))
      (:beginning (setq point 0))
      (:end (setq point (length text)))
      (:backward-word
       (setq point (tt-mirror--line-edit-move-word point -1 text)))
      (:forward-word
       (setq point (tt-mirror--line-edit-move-word point 1 text)))
      (:undo
       (when-let* ((prior (car undo)))
         (setq text (car prior) point (cdr prior) undo (cdr undo)))))
    (unless (or (eq operation :undo) (equal old (cons text point)))
      (setq undo (cons old undo)))
    (list text point undo)))

(defun tt-mirror--rga-common-change (old new)
  "Return (PREFIX OLD-END NEW-END) bounding OLD's and NEW's one changed run."
  (let ((prefix 0) (old-end (length old)) (new-end (length new)))
    (while (and (< prefix old-end) (< prefix new-end)
                (= (aref old prefix) (aref new prefix)))
      (setq prefix (1+ prefix)))
    (while (and (> old-end prefix) (> new-end prefix)
                (= (aref old (1- old-end)) (aref new (1- new-end))))
      (setq old-end (1- old-end) new-end (1- new-end)))
    (list prefix old-end new-end)))

(defun tt-mirror--rga-paint-change (old new point bounds)
  "Paint the one changed run from OLD to NEW and place POINT locally."
  (let* ((state tt-mirror--rga-line)
         (window (tt-mirror--rga-projection-window (plist-get state :window)))
         (start (plist-get state :buffer-start)))
    (if (not (and window (integerp start)
                  ;; A host redraw repaints the projection and can move the
                  ;; line; painting at the old offset then ran past the end
                  ;; of the buffer (args-out-of-range on phone1 and the
                  ;; emulator, 2026-12-20).  Repaint whole instead.
                  (with-current-buffer (window-buffer window)
                    (and (>= start (point-min))
                         (<= (+ start (length old)) (point-max))
                         (equal (buffer-substring-no-properties
                                 start (+ start (length old)))
                                old)))))
        (tt-mirror--rga-restore)
      (with-current-buffer (window-buffer window)
        (let ((prefix (nth 0 bounds)) (old-end (nth 1 bounds))
              (new-end (nth 2 bounds)) (inhibit-read-only t))
          (unless (and (= prefix old-end) (= prefix new-end))
            (delete-region (+ start prefix) (+ start old-end))
            (goto-char (+ start prefix))
            (insert (substring new prefix new-end))
            (tt-mirror--rga-style-line start new state))
          (set-window-point window (+ start point))
          (setq tt-mirror--rga-line
                (plist-put tt-mirror--rga-line :painted new)))))))

(defun tt-mirror--rga-send-op (op point)
  "Apply OP locally and send it with POINT when the grant is live."
  (let* ((state tt-mirror--rga-line)
         (doc (if op (futon4a-together-apply-op (plist-get state :doc) op)
                (plist-get state :doc))))
    (setq tt-mirror--rga-line (plist-put state :doc doc))
    (if tt-mirror--rga-defer-send
        (push (list op point) tt-mirror--rga-deferred-ops)
      (when-let* ((number (and (not (plist-get state :conflict))
                               (or tt-mirror--connected tt-mirror--resume-line-grant)
                               (tt-mirror--send-line-now
                                "OP" (list :grant (plist-get state :id)
                                           :point point :op op)))))
        (setq tt-mirror--rga-line
              (plist-put tt-mirror--rga-line :last-n number))))
    doc))

(defun tt-mirror--rga-apply-operation (operation)
  "Apply local line OPERATION and emit Together id operations in order."
  (let ((state tt-mirror--rga-line))
    (tt-mirror--rga-apply-change
     (tt-mirror--rga-transform
      (plist-get state :text) (plist-get state :point)
      (plist-get state :undo) operation))))

(defun tt-mirror--rga-apply-change (result)
  "Apply (TEXT POINT UNDO) using the current grant's character identities."
  (let* ((tt-mirror--rga-defer-send t)
         (tt-mirror--rga-deferred-ops nil)
         (state tt-mirror--rga-line)
         (old (plist-get state :text))
         (new (nth 0 result)) (point (nth 1 result))
         (bounds (tt-mirror--rga-common-change old new))
         (prefix (nth 0 bounds)) (old-end (nth 1 bounds))
         (new-end (nth 2 bounds))
         (doc (plist-get state :doc)))
    (cond
     ((and (= prefix old-end) (= prefix new-end))
      (tt-mirror--rga-send-op nil point))
     (t
      (when (> old-end prefix)
        (let ((op `((op . "delete")
                    (ids . ,(cl-subseq (futon4a-together-ids doc)
                                       prefix old-end)))))
          (setq doc (tt-mirror--rga-send-op op (min point prefix)))))
      (when (> new-end prefix)
        (let* ((text (substring new prefix new-end))
               (id (list tt-mirror--client-id
                         (futon4a-together-next-counter doc)))
               (after (futon4a-together-left-id-for-insert doc prefix))
               (op `((op . "insert") (id . ,id) (after . ,after)
                     (text . ,text)
                     (attrs . ((author . ,tt-mirror--client-id))))))
          (setq doc (tt-mirror--rga-send-op op point))))))
    (setq tt-mirror--rga-line
          (plist-put tt-mirror--rga-line :doc doc))
    (setq tt-mirror--rga-line
          (plist-put tt-mirror--rga-line :text new))
    (setq tt-mirror--rga-line
          (plist-put tt-mirror--rga-line :point point))
    (setq tt-mirror--rga-line
          (plist-put tt-mirror--rga-line :undo (nth 2 result)))
    ;; Painting must never stop the operations below from being sent: an
    ;; unsent operation leaves the local document ahead of Zone's, and Zone
    ;; then refuses every later one (unknown-after, emulator 2026-12-20).
    (condition-case err
        (progn
          (tt-mirror--rga-paint-change old new point bounds)
          (run-hook-with-args 'tt-mirror-line-local-change-hook
                              tt-mirror--rga-line))
      (error
       (message "tt-mirror: line paint failed: %s" (error-message-string err))
       (ignore-errors (tt-mirror--rga-restore))))
    ;; Local display is the line-mode latency boundary.  The already granted
    ;; operations enter the ordered transport immediately afterward.
    (unless (or (plist-get tt-mirror--rga-line :conflict)
                (plist-get tt-mirror--rga-line :recovering))
      (dolist (entry (nreverse tt-mirror--rga-deferred-ops))
        (when-let* ((number
                     (and (or tt-mirror--connected tt-mirror--resume-line-grant)
                          (tt-mirror--send-line-now
                           "OP" (list :grant (plist-get tt-mirror--rga-line :id)
                                      :point (cadr entry) :op (car entry))))))
          (setq tt-mirror--rga-line
                (plist-put tt-mirror--rga-line :last-n number)))))
    t))

(defun tt-mirror--rga-finish ()
  "End the current live grant before an ordinary key is numbered."
  (when (and tt-mirror--rga-line
             (not (plist-get tt-mirror--rga-line :recovering))
             (not (plist-get tt-mirror--rga-line :conflict))
             (not (plist-get tt-mirror--rga-line :ending)))
    (let ((number (tt-mirror--send-line-now
                   "END" (list :grant (plist-get tt-mirror--rga-line :id)))))
      (when number
        (setq tt-mirror--rga-line
              (plist-put tt-mirror--rga-line :ending number))))))

(defun tt-mirror--rga-line-event (event)
  "Handle EVENT under a native RGA line grant; return non-nil if consumed."
  (when (and tt-mirror-line-mode-enabled tt-mirror--rga-line
             (not tt-mirror--rga-command-n)
             ;; Once an ordinary key has ended the grant, the keys after it
             ;; belong to that key's command on Zone (C-x b: the b), not to
             ;; the line (emulator and phone1, 2026-12-20).
             (not (plist-get tt-mirror--rga-line :ending))
             (tt-mirror--rga-window-selected-p
              (plist-get tt-mirror--rga-line :window)))
    (let ((operation (tt-mirror--line-edit-operation event)))
      (cond
       ((and tt-mirror--resume-line-grant (not tt-mirror--connected))
        (if (>= (length tt-mirror--queued-events) tt-mirror-input-queue-limit)
            (message "tt-mirror: connecting… input queue full; key dropped")
          (setq tt-mirror--queued-events
                (nconc tt-mirror--queued-events
                       (list (list :grant-event (plist-get tt-mirror--rga-line :id)
                                   :event event)))))
        t)
       ((and (plist-get tt-mirror--rga-line :recovering)
             (or (plist-get tt-mirror--rga-line :after-recovery)
                 (tt-mirror--kill-command-p event)))
        ;; A kill or yank cannot run on the old grant. Keep subsequent
        ;; typing behind it, rather than folding it into the recovered text.
        (setq tt-mirror--rga-line
              (plist-put tt-mirror--rga-line :after-recovery
                         (append (plist-get tt-mirror--rga-line :after-recovery)
                                 (list event))))
        t)
       ((tt-mirror--undo-goes-to-zone-p
         operation (plist-get tt-mirror--rga-line :undo))
        ;; Nothing of this grant to undo: Zone's undo runs as a key.
        nil)
       ((and operation (not (eq operation :return)))
        ;; Return t, not the painter's value: a nil here sent the key to Zone
        ;; as well.
        (tt-mirror--rga-apply-operation operation)
        t)
       ((plist-get tt-mirror--rga-line :recovering)
        ;; Never let RET overtake the new grant and the missing edits.
        t)
       ((plist-get tt-mirror--rga-line :conflict)
        ;; A conflict keeps editing keys local but never submits them.
        (when operation
          (tt-mirror--rga-apply-operation operation)
          t))
       (t (tt-mirror--rga-finish) nil)))))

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
         (mirror (get-buffer-window "*tt-mirror*" t))
         (native (and (windowp window)
                      (window-parameter window
                                        'tt-mirror-remote-window-id))))
    ;; A mouse click arrives as down-mouse-N and then mouse-N, and each sent
    ;; a whole press-and-release, so Zone saw a double click: point moved and
    ;; the word was selected (phone2 on an external screen, 2027-01-01).  A
    ;; finger tap arrives as one touchscreen-end.  Only the click is sent.
    (when (and (not (memq 'down (event-modifiers event)))
               (windowp window) (or (eq window mirror) native)
               (consp col-row) (integerp (car col-row)) (integerp (cdr col-row)))
      (let* ((edges (window-edges window))
             (column (+ (nth 0 edges) (car col-row)))
             (row (+ (nth 1 edges) (cdr col-row)))
             (bytes (tt-mirror--mouse-sequence column row event)))
        (when bytes (tt-mirror--send-bytes-now bytes))))))

(defun tt-mirror-type ()
  "Send the key just typed to the host."
  (interactive)
  (let ((ev last-command-event))
    ;; Android touch events resolve through this mode map instead of the
    ;; ordinary mouse commands which would select their event window.  Select
    ;; a projected leaf before numbering its remote selection, so the next key
    ;; cannot remain routed to the formerly selected host window.
    (when (and tt-mirror-native-frame-enabled
               (or (mouse-event-p ev)
                   (memq (car-safe ev) '(touchscreen-end))))
      ;; A snapshot can replace the projection topology between Android
      ;; creating an event and this command running; a stale event window is
      ;; then harmless and the next key performs the ordinary selection check.
      (ignore-errors (select-window (posn-window (event-start ev)))))
    (tt-mirror-native--ensure-remote-selection
     nil (or (mouse-event-p ev) (memq (car-safe ev) '(touchscreen-end))))
    (cond
     ((or (mouse-event-p ev)
          (memq (car-safe ev) '(touchscreen-end)))
      (tt-mirror--mouse-event ev))
     ((memq (car-safe ev) '(touchscreen-begin touchscreen-update mouse-movement))
      nil)
     ((tt-mirror--rga-hold-event ev) t)
     ((progn (when tt-mirror--rga-held (tt-mirror--rga-release-held))
             (tt-mirror--rga-line-event ev))
      t)
     ((tt-mirror-native-draft-event ev) t)
     ((tt-mirror--position-event ev) t)
     ((tt-mirror--line-edit-event ev) t)
     (t (tt-mirror-send-event ev)))))

(defvar tt-mirror--last-sent-size nil
  "(CONNECTION COLS LINES) of the last SIZE sent on the input channel.")

(defun tt-mirror--send-size-once (cols lines)
  "Send SIZE COLS LINES unless this input connection already has it.
Return non-nil if the input channel has the size.  Every SIZE makes
phoneclient signal Zone's Emacs to resize and redraw the mirror frame;
phone1 sent the same size about three times a second (2026-12-20)."
  (let ((entry (list tt-mirror--input-connection cols lines)))
    (or (equal entry tt-mirror--last-sent-size)
        (when (tt-mirror--send-input-line (format "SIZE %d %d\n" cols lines))
          (setq tt-mirror--last-sent-size entry)
          t))))

(defun tt-mirror-send-size (&optional _frame)
  "Tell the host the size of the window showing *tt-mirror*.
The host frame is made that size: its windows fill this window, and its
minibuffer line goes in the last line here or in the local minibuffer
window (see `tt-mirror-own-minibuffer')."
  (let ((w (get-buffer-window "*tt-mirror*" t)))
    (when (and tt-mirror-native-frame-enabled
               (frame-live-p tt-mirror--native-frame))
      (setq w (frame-root-window tt-mirror--native-frame)))
    (when (and w (process-live-p tt-mirror--connection)
               (not (eq tt-mirror--keyboard-role 'viewer)))
      (let* ((native (and tt-mirror-native-frame-enabled
                          (eq (window-frame w) tt-mirror--native-frame)))
             (mw (if native (minibuffer-window tt-mirror--native-frame)
                   (tt-mirror--own-mini-window)))
             (cols (if native (frame-width tt-mirror--native-frame)
                     (window-body-width w)))
             ;; The host's bottom line is shown in the local minibuffer
             ;; window, not in this one.
             (lines (if native
                        (frame-height tt-mirror--native-frame)
                      (+ (window-body-height w)
                       ;; The inactive-state header is terminal UI, not a
                       ;; host snapshot row.  Preserve the advertised mirror
                       ;; geometry while it occupies a local window line.
                       (if (and (not native)
                                (not (buffer-local-value
                                     'tt-mirror--buffer-input-mode
                                     (get-buffer "*tt-mirror*")))
                                (> (window-header-line-height w) 0))
                           1 0)
                         (if mw (window-total-height mw) 0)))))
        (unless (tt-mirror--send-size-once cols lines)
          (let ((print-escape-newlines t))
            (process-send-string
             tt-mirror--connection
             (concat (prin1-to-string
                      (list :size nil :cols cols :lines lines)) "\n"))))))))

(add-hook 'window-size-change-functions #'tt-mirror-send-size)

(defun tt-mirror-local-delete-window ()
  "Delete the selected phone-local window without sending a host key."
  (interactive)
  (delete-window))

(defun tt-mirror-local-delete-other-windows ()
  "Make the visible mirror occupy one window.
Delete real phone-local companion windows locally.  When the mirror already
owns the phone frame's sole window, any visible split belongs to the mirrored
host frame, so send `C-x 1' there instead."
  (interactive)
  (if (cdr (window-list (selected-frame) 'no-minibuffer))
      (delete-other-windows)
    (mapc #'tt-mirror-send-event (append (kbd "C-x 1") nil))))

(defun tt-mirror-local-split-window-below ()
  "Split the selected phone-local window below without sending a host key."
  (interactive)
  (split-window-below))

(defun tt-mirror-local-split-window-right ()
  "Split the selected phone-local window right without sending a host key."
  (interactive)
  (split-window-right))

(defun tt-mirror-native-local-frame ()
  "Create and select an ordinary Android-local frame."
  (interactive)
  (select-frame-set-input-focus (make-frame)))

(defvar tt-mirror-native-local-prefix-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "f") #'tt-mirror-native-local-frame)
    (define-key map (kbd "o") #'other-frame)
    map)
  "Explicit Android-local commands available from an attached frame.")

(defun tt-mirror-native-paste-clipboard ()
  "Type the Android clipboard into the selected Zone window.
This explicit typing command remains available on older bridges.  Each
character takes the path a typed key takes, so a line grant edits it locally."
  (interactive)
  (let ((text (or (ignore-errors (gui-get-selection 'CLIPBOARD 'STRING))
                  (ignore-errors (current-kill 0 t)))))
    (unless (and (stringp text) (> (length text) 0))
      (user-error "tt-mirror: the clipboard is empty"))
    (dolist (char (string-to-list (substring-no-properties text)))
      (let ((last-command-event char))
        (tt-mirror-type)))))

;; Install on reload too: `defvar' keeps an existing map.
(define-key tt-mirror-native-local-prefix-map (kbd "y")
            #'tt-mirror-native-paste-clipboard)

(defun tt-mirror-native-type-sequence ()
  "Send the complete local prefix sequence to the attached Zone frame."
  (interactive)
  (tt-mirror-native--ensure-remote-selection)
  (let* ((keys (this-command-keys-vector))
         ;; ESC b and ESC f are local word motion under a grant. ESC DEL
         ;; is a kill, so it must run on Zone with the rest of the ring.
         (meta (cond
                ((and (= (length keys) 2) (eql (aref keys 0) ?\e)
                      (characterp (aref keys 1)))
                 (logior (aref keys 1) ?\M-\0))
                ;; A meta character typed as one event (M-DEL) is looked
                ;; up through the ESC map but keeps its one-event vector.
                ((and (= (length keys) 1)
                      (memq 'meta (event-modifiers (aref keys 0))))
                 (aref keys 0)))))
    (unless (and meta (or (tt-mirror--rga-hold-event meta)
                          (progn (when tt-mirror--rga-held
                                   (tt-mirror--rga-release-held))
                                 (tt-mirror--rga-line-event meta))
                          (tt-mirror--position-event meta)))
      (when tt-mirror--rga-held (tt-mirror--rga-release-held))
      ;; Never interpret a prefix in isolation: C-h f is help, not DEL.
      (when (> (length keys) 0) (tt-mirror--rga-finish))
      (if (and meta (or (tt-mirror--kill-command-p meta) (memq meta '(?\M-b ?\M-f))))
          (tt-mirror-send-event meta)
        (mapc #'tt-mirror-send-event (append keys nil))))))

;; Termux grows and shrinks its font with Ctrl+Alt+plus and Ctrl+Alt+minus.
;; Joe (2026-12-21) wants the same keys, scaling the whole phone frame,
;; mode line included, not one buffer as `text-scale-adjust' does.  The
;; resize changes the window's columns and lines, so the usual
;; `window-size-change-functions' hook sends the new SIZE to the host.
(defcustom tt-mirror-font-scale-step 1.1
  "Factor by which `tt-mirror-font-larger' grows the phone's default face."
  :type 'number :group 'tt-mirror)

(defun tt-mirror--font-height ()
  (let ((height (face-attribute 'default :height nil t)))
    (if (integerp height) height 100)))

(defun tt-mirror--font-clamp-height (height)
  (max 60 (round height)))

(defun tt-mirror--font-scale (factor)
  "Scale the phone's default face height by FACTOR, globally."
  (let* ((old (tt-mirror--font-height))
         (new (tt-mirror--font-clamp-height (* old factor))))
    (unless (= old new)
      (set-face-attribute 'default nil :height new)
      (message "tt-mirror: font %d" new))))

(defun tt-mirror-font-larger ()
  "Grow the font on the phone (all frames and the mode line); not sent to Zone."
  (interactive)
  (tt-mirror--font-scale tt-mirror-font-scale-step))

(defun tt-mirror-font-smaller ()
  "Shrink the font on the phone (all frames and the mode line); not sent to Zone."
  (interactive)
  (tt-mirror--font-scale (/ 1.0 tt-mirror-font-scale-step)))

(defvar touch-screen-aux-tool) ; Emacs' two-finger gesture, if available.
(defvar tt-mirror--pinch-gesture nil "Pair of native gesture and starting height.")
(defvar tt-mirror--pinch-height nil "Latest pending pinch target, before rounding.")
(defvar tt-mirror--pinch-timer nil)

(defun tt-mirror--apply-pinch-font ()
  (let ((height tt-mirror--pinch-height))
    (setq tt-mirror--pinch-timer nil tt-mirror--pinch-height nil)
    (when height
      (tt-mirror--font-scale (/ (float height) (tt-mirror--font-height))))))

(defun tt-mirror-font-pinch (event)
  "Scale the phone's default face for touchscreen pinch EVENT; stay local."
  (interactive "e")
  ;; Emacs 30 touch-screen.el emits (touchscreen-pinch POSN RATIO DX DY
  ;; RATIO-DIFF). RATIO is relative to the start of the gesture, not the
  ;; last update. The auxiliary tool is a fresh object for each gesture.
  (let ((ratio (nth 2 event))
        (diff (nth 5 event))
        (tool (bound-and-true-p touch-screen-aux-tool)))
    (when (and (numberp ratio) (>= ratio 0))
      (let ((height (or tt-mirror--pinch-height (tt-mirror--font-height))))
        (cond
         (tool
          (unless (eq tool (car tt-mirror--pinch-gesture))
            (setq tt-mirror--pinch-gesture
                  (cons tool (tt-mirror--font-clamp-height height))))
          (setq tt-mirror--pinch-height (* (cdr tt-mirror--pinch-gesture) ratio)))
         ;; Synthetic events can arrive without the native gesture object.
         ;; The quotient of consecutive ratios is the incremental factor.
         ((and (numberp diff) (> (- ratio diff) 0))
          (setq tt-mirror--pinch-height (* height (/ (float ratio) (- ratio diff)))))))
      ;; Apply the latest target once per 100 ms burst, rather than triggering
      ;; window-size-change/SIZE for every movement. Keep the trailing target
      ;; even if the fingers lift before the timer fires.
      (when (and tt-mirror--pinch-height (not tt-mirror--pinch-timer))
        (setq tt-mirror--pinch-timer
              (run-at-time 0.1 nil #'tt-mirror--apply-pinch-font))))))

(defvar tt-mirror-native-input-mode-map
  (let ((map (make-sparse-keymap))
        (remote-prefix (make-sparse-keymap))
        (c-c-prefix (make-sparse-keymap)))
    (define-key map [t] #'tt-mirror-type)
    (define-key map [touchscreen-pinch] #'tt-mirror-font-pinch)
    ;; A sparse keymap's [t] binding does not beat explicit global bindings.
    ;; Name character/control events and ordinary terminal function events so
    ;; an attached projection leaf cannot accidentally edit or navigate the
    ;; private projection buffer locally.
    (dotimes (event 128)
      (define-key map (vector event) #'tt-mirror-type))
    (dolist (event '(left right up down home end prior next insert delete
                     backspace return tab backtab escape
                     wheel-up wheel-down wheel-left wheel-right))
      (define-key map (vector event) #'tt-mirror-type))
    (define-key remote-prefix [t] #'tt-mirror-native-type-sequence)
    (define-key c-c-prefix [t] #'tt-mirror-native-type-sequence)
    (dotimes (event 128)
      (define-key remote-prefix (vector event)
                  #'tt-mirror-native-type-sequence)
      (define-key c-c-prefix (vector event)
                  #'tt-mirror-native-type-sequence))
    ;; Capital L: `C-c l' is a command on Zone (Joe's REPL hydra) and must
    ;; travel like any other C-c key (2027-01-01).
    (define-key c-c-prefix (kbd "L") tt-mirror-native-local-prefix-map)
    ;; Prefixes known to the local Emacs must not resolve through its global
    ;; map.  Consume the shortest complete prefix pair and send both events;
    ;; longer host sequences continue naturally in the next command.
    (define-key map (kbd "C-x") remote-prefix)
    (define-key map (kbd "C-c") c-c-prefix)
    (define-key map (kbd "C-h") remote-prefix)
    ;; ESC gets its own map so that the font keys (C-M-- is ESC C--) stay
    ;; local without also catching C-x C-- or C-h C--.
    (let ((esc-prefix (make-sparse-keymap)))
      (set-keymap-parent esc-prefix remote-prefix)
      (define-key esc-prefix (kbd "C--") #'tt-mirror-font-smaller)
      (define-key esc-prefix (kbd "C-_") #'tt-mirror-font-smaller)
      (define-key esc-prefix (kbd "C-=") #'tt-mirror-font-larger)
      (define-key esc-prefix (kbd "C-+") #'tt-mirror-font-larger)
      (define-key map (kbd "ESC") esc-prefix))
    map)
  "Remote command map for native projection leaf buffers.")

;; A GUI Emacs (Android) reports C-SPC, C-/, C-1 and modified arrow keys as
;; events outside the 128 codes named above, and the sparse map's [t] does
;; not beat their global bindings: C-SPC set a mark in the projection buffer
;; on the phone and never reached Zone (2027-01-01).  Name them too.
(defun tt-mirror-native--bind-gui-only-keys (map)
  "Bind in MAP the keys a GUI reports outside the 128 terminal codes."
  (dotimes (i 95)
    (let ((event (event-convert-list (list 'control (+ 32 i)))))
      (when (and (integerp event) (>= event 128))
        (define-key map (vector event) #'tt-mirror-type))))
  (dolist (base '(left right up down home end prior next delete backspace
                  return tab))
    (dolist (mods '((control) (meta) (shift) (control shift) (meta shift)
                    (control meta)))
      (define-key map (vector (event-convert-list (append mods (list base))))
                  #'tt-mirror-type))))

(tt-mirror-native--bind-gui-only-keys tt-mirror-native-input-mode-map)

;; Install on reload too: S-<insert> pastes the Android clipboard.
(define-key tt-mirror-native-input-mode-map (kbd "S-<insert>")
            #'tt-mirror-native-paste-clipboard)

;; Install on reload too: move the Android-local prefix from C-c l to C-c L.
(let ((c-c (lookup-key tt-mirror-native-input-mode-map (kbd "C-c"))))
  (when (keymapp c-c)
    (define-key c-c (kbd "l") #'tt-mirror-native-type-sequence)
    (define-key c-c (kbd "L") tt-mirror-native-local-prefix-map)))

;; Install on reload too: the native map may already exist from Part 2.
(dotimes (i 9)
  (let* ((number (1+ i))
         (key (kbd (format "C-M-%d" number)))
         (map tt-mirror-native-input-mode-map))
    (define-key map key #'tt-mirror-select-host-frame)
    (define-key map (kbd (format "ESC C-%d" number)) #'tt-mirror-select-host-frame)))

(define-minor-mode tt-mirror-native-input-mode
  "Send ordinary commands from this projection leaf to its Zone frame."
  :lighter " ⌨→host"
  :keymap tt-mirror-native-input-mode-map)

(defun tt-mirror-native--ensure-remote-selection (&optional frame tap)
  "Tell Zone which projected leaf is selected in attached FRAME.
While Zone's minibuffer is selected only a TAP moves Zone's selection: any
other local selection change would take keys away from the minibuffer."
  (let* ((frame (or frame (selected-frame)))
         (window (and (frame-live-p frame) (frame-selected-window frame)))
         (id (and window
                  (window-parameter window 'tt-mirror-remote-window-id))))
    (when (and id (frame-parameter frame 'tt-mirror-projection-key)
               (eq tt-mirror--keyboard-role 'keyboard)
               (not (plist-get tt-mirror-last-snapshot :command-input))
               (or tap (not (plist-get tt-mirror-last-snapshot
                                       :minibuffer-selected)))
               (not (equal id tt-mirror--requested-window-id))
               (or tap tt-mirror--requested-window-id
                   (not (equal id (plist-get tt-mirror-last-snapshot :selected-window-id)))))
      (cond
       ((and tt-mirror--connected
             (process-live-p tt-mirror--input-connection))
        (when (tt-mirror--send-selection-now id)
          (setq tt-mirror--requested-window-id id)))
       (tt-mirror--want
        (setq tt-mirror--queued-events
              (nconc tt-mirror--queued-events
                     (list (list :select-window id))))
        (setq tt-mirror--requested-window-id id))))))

(defun tt-mirror-native--selection-change (frame)
  "Propagate selection changes from an attached local FRAME."
  (tt-mirror-native--ensure-remote-selection frame))

(add-hook 'window-selection-change-functions
          #'tt-mirror-native--selection-change)

(defvar tt-mirror-input-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [t] #'tt-mirror-type)
    ;; Leave clicks on the bars, and the way out, to this Emacs.
    (dolist (area '(tab-bar tool-bar menu-bar mode-line header-line
                    vertical-scroll-bar horizontal-scroll-bar))
      (define-key map (vector area) nil))
    ;; Window layout belongs to the terminal Emacs even while ordinary keys
    ;; in the mirror buffer go to the host frame.
    (define-key map (kbd "C-x 0") #'tt-mirror-local-delete-window)
    (define-key map (kbd "C-x 1") #'tt-mirror-local-delete-other-windows)
    (define-key map (kbd "C-x 2") #'tt-mirror-local-split-window-below)
    (define-key map (kbd "C-x 3") #'tt-mirror-local-split-window-right)
    (define-key map (kbd "C-]") #'tt-mirror-switch-view)
    map)
  "Host input map with phone-local window commands and navigation.")

;; The catch-all does not override every global binding. Install these
;; explicitly, including on reload and for the indirect relay's parent.
(dolist (key '("C-k" "C-y" "C-w" "M-d" "M-w" "M-y" "M-DEL" "M-<backspace>"))
  (define-key tt-mirror-input-mode-map (kbd key) #'tt-mirror-type))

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
;;; pauses the app.  `tt-mirror-start' keeps its transport and the mirror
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
  "Report a quick failed transport PROC once, then schedule a retry."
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
        (message (if (process-get proc 'tt-mirror-agency)
                     "tt-mirror: Agency bridge failed; see *tt-tunnel*"
                   "tt-mirror: ssh tunnel failed; see *tt-tunnel*"))))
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

(defun tt-mirror--agency-arguments ()
  "Return arguments for the local terminal Agency bridge."
  (list "terminal"
        "--url" tt-mirror-agency-url
        "--room" (funcall tt-mirror-agency-room-function tt-mirror--port)
        "--snapshot-port" (number-to-string
                            (tt-mirror--snapshot-local-port tt-mirror--port))
        "--input-port" (number-to-string
                         (tt-mirror--input-local-port tt-mirror--port))))

(defun tt-mirror--agency-tunnel-filter (proc string)
  "Record Agency bridge readiness from PROC while retaining its output."
  (when (buffer-live-p (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      (let ((moving (= (point) (process-mark proc))))
        (save-excursion
          (goto-char (process-mark proc))
          (insert string)
          (set-marker (process-mark proc) (point)))
        (when moving (goto-char (process-mark proc))))))
  (when (string-match-p "READY" string)
    (process-put proc 'tt-mirror-ready t)
    (when tt-mirror--want (run-at-time 0 nil #'tt-mirror--ensure))))

(defun tt-mirror--start-tunnel ()
  "Start the selected SSH or Agency transport process."
  (let* ((agency? (stringp tt-mirror-agency-url))
         (program (if agency? tt-mirror--agency-bridge-program "ssh"))
         (arguments (if agency? (tt-mirror--agency-arguments)
                      (tt-mirror--ssh-arguments)))
         (proc (if agency?
                   (make-process
                    :name "tt-tunnel" :buffer "*tt-tunnel*"
                    :command (cons program arguments)
                    :filter #'tt-mirror--agency-tunnel-filter
                    :noquery t)
                 (apply #'start-process
                        "tt-tunnel" "*tt-tunnel*" program arguments))))
    (set-process-query-on-exit-flag proc nil)
    (process-put proc 'tt-mirror-agency agency?)
    (process-put proc 'tt-mirror-started-at (float-time))
    (process-put proc 'tt-mirror-output-start
                 (with-current-buffer (process-buffer proc) (point-max)))
    (set-process-sentinel proc #'tt-mirror--tunnel-sentinel)
    proc))

(defun tt-mirror--schedule-retry ()
  "Try to restore the tunnel and connection in a moment."
  (when (and tt-mirror--want (not (timerp tt-mirror--retry-timer)))
    (setq tt-mirror--retry-timer (run-at-time 2 nil #'tt-mirror--ensure))))

(defun tt-mirror--restart-stale-connection (&optional notice)
  "Reject a stale host view, show NOTICE, and arrange a paired reconnect."
  (setq tt-mirror--connected nil)
  (when tt-mirror--want
    (tt-mirror--set-local-status
     (string-remove-prefix "tt-mirror: "
                           (or notice "tt-mirror: host silent; reconnecting…"))))
  (tt-mirror--close-input)
  (let ((connection tt-mirror--connection))
    (setq tt-mirror--connection nil)
    (when (process-live-p connection) (delete-process connection)))
  ;; The Agency bridge accepts one local pair per process.  Restarting the
  ;; transport also gives SSH a clean forwarding path after network changes.
  (when (process-live-p (get-process "tt-tunnel"))
    (delete-process "tt-tunnel"))
  (tt-mirror--schedule-retry))

(defun tt-mirror--check-host-silence (&optional now)
  "Reconnect if host traffic has been silent through NOW.
NOW defaults to `float-time'; the argument makes the deadline testable."
  ;; After this Emacs was itself suspended (Android backgrounding), host
  ;; lines may be waiting unread; read them before judging the host silent.
  (when (and (not now) (processp tt-mirror--connection)
             (process-live-p tt-mirror--connection))
    (accept-process-output tt-mirror--connection 0))
  (when (and tt-mirror--want tt-mirror--connected
             tt-mirror--last-host-activity)
    (let ((silent (- (or now (float-time)) tt-mirror--last-host-activity)))
      (cond
       ((> silent tt-mirror-silence-timeout)
        (setq tt-mirror--silence-noticed nil)
        (tt-mirror--restart-stale-connection))
       ((> silent tt-mirror-silence-notice)
        (unless tt-mirror--silence-noticed
          (setq tt-mirror--silence-noticed t)
          (tt-mirror--set-local-status "host silent; the picture may be old")))
       (tt-mirror--silence-noticed
        (setq tt-mirror--silence-noticed nil)
        (tt-mirror--set-local-status nil))))))

(defun tt-mirror--connection-sentinel (proc _event)
  "Mark snapshot PROC disconnected and arrange a paired reconnect."
  (when (and (eq proc tt-mirror--connection) (not (process-live-p proc)))
    (setq tt-mirror--connection nil tt-mirror--connected nil)
    (when tt-mirror--want (tt-mirror--set-local-status "connecting…"))
    (tt-mirror--schedule-retry)))

(defun tt-mirror--ensure ()
  "Bring up whichever of the tunnel and the connection is down."
  (setq tt-mirror--retry-timer nil)
  (when tt-mirror--want
    (when (and (or tt-mirror-agency-url tt-mirror-ssh-host)
               (not (process-live-p (get-process "tt-tunnel"))))
      (tt-mirror--start-tunnel))
    (unless (or (process-live-p tt-mirror--connection)
                (let ((transport (get-process "tt-tunnel")))
                  (and tt-mirror-agency-url
                       (not (process-get transport 'tt-mirror-ready)))))
      (condition-case nil
          (let ((proc (tt-mirror-connect "localhost" tt-mirror--port)))
            (setq tt-mirror--tunnel-failure-reported nil)
            (set-process-sentinel proc #'tt-mirror--connection-sentinel))
        ;; The tunnel may not be listening yet.
        (error (tt-mirror--schedule-retry))))))

(defun tt-mirror-start (&optional port)
  "Mirror and type into the host on PORT, staying connected.
Opens the configured Agency bridge or ssh tunnel, shows *tt-mirror* with input
on, and reconnects whenever the transport or connection drops."
  (interactive (list (read-number "Port: " tt-mirror-default-port)))
  (unless tt-mirror-navigation-mode
    (setq tt-mirror--local-c-bracket-binding (key-binding (kbd "C-]"))))
  (setq tt-mirror--want t
        tt-mirror--port (or port tt-mirror-default-port)
        tt-mirror--tunnel-failure-reported nil
        tt-mirror--connected nil
        tt-mirror--queued-events nil
        tt-mirror--inflight-items nil tt-mirror--rga-begin-n nil tt-mirror--rga-command-n nil tt-mirror--rga-held nil
        tt-mirror--client-id (tt-mirror--new-client-id)
        tt-mirror--sent 0 tt-mirror--input-host-id nil tt-mirror--resume-line-grant nil
        tt-mirror--last-host-activity (float-time))
  (when (timerp tt-mirror--silence-timer)
    (cancel-timer tt-mirror--silence-timer))
  (setq tt-mirror--silence-timer
        (run-at-time 1 1 #'tt-mirror--check-host-silence))
  (message "tt-mirror: connecting…")
  (when tt-mirror-native-frame-enabled
    (setq tt-mirror--native-frame
          (tt-mirror-native-attach-frame (selected-frame))))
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
  (remove-function after-focus-change-function #'tt-mirror--clip-focus-change)
  (setq tt-mirror--clip-last nil tt-mirror--clip-number nil tt-mirror--clip-focused nil)
  (tt-mirror--cancel-line-edit)
  (clrhash tt-mirror-native--drafts)
  (when (frame-live-p tt-mirror--native-frame)
    (tt-mirror-native-detach-frame tt-mirror--native-frame))
  (let ((mirror (get-buffer "*tt-mirror*")))
    (when mirror
      (dolist (w (get-buffer-window-list mirror nil t))
        (set-window-buffer
         w (if (buffer-live-p tt-mirror--saved-buffer) tt-mirror--saved-buffer
             (other-buffer mirror t (window-frame w)))))
      (kill-buffer mirror)))
  (setq tt-mirror--saved-buffer nil tt-mirror--native-frame nil)
  (tt-mirror-navigation-mode -1)
  (setq tt-mirror--local-window nil
        tt-mirror--local-c-bracket-binding nil)
  (setq tt-mirror--want nil tt-mirror--connected nil
        tt-mirror--keyboard-role nil
        tt-mirror--queued-events nil tt-mirror-last-snapshot nil
        tt-mirror--remote-model nil
        tt-mirror--inflight-items nil tt-mirror--rga-begin-n nil tt-mirror--rga-command-n nil tt-mirror--rga-held nil tt-mirror--client-id nil
        tt-mirror--sent 0 tt-mirror--last-snapshot-seq nil
        tt-mirror--input-host-id nil tt-mirror--resume-line-grant nil
        tt-mirror--last-host-activity nil)
  (when (timerp tt-mirror--retry-timer) (cancel-timer tt-mirror--retry-timer))
  (setq tt-mirror--retry-timer nil)
  (when (timerp tt-mirror--silence-timer)
    (cancel-timer tt-mirror--silence-timer))
  (setq tt-mirror--silence-timer nil)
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

(provide 'tt-mirror-terminal)
;;; tt-mirror-terminal.el ends here
