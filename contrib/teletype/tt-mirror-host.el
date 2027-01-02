;;; tt-mirror-host.el --- Show one Emacs frame inside another Emacs  -*- lexical-binding: t -*-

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
(require 'tt-mirror-frame-keys
         (when-let* ((file (or load-file-name buffer-file-name
                              (bound-and-true-p byte-compile-current-file))))
           (expand-file-name "tt-mirror-frame-keys.el" (file-name-directory file))))

(declare-function turn-on-xterm-mouse-tracking-on-terminal "xt-mouse"
                  (&optional terminal))
(declare-function turn-off-xterm-mouse-tracking-on-terminal "xt-mouse"
                  (terminal))
(declare-function futon4a-together-empty-document "futon4a-together")
(declare-function futon4a-together-from-runs "futon4a-together" (runs))
(declare-function futon4a-together-apply-op "futon4a-together" (doc op))
(declare-function futon4a-together-text "futon4a-together" (doc))
(declare-function futon4a-together-runs "futon4a-together" (doc))

(defgroup tt-mirror nil
  "Show one Emacs frame inside another Emacs."
  :group 'convenience)

(defvar tt-mirror-default-port 7097
  "Default TCP port used by both the mirror host and terminal.")

;;;; Host side

(defvar tt-mirror-interval 0.1
  "Seconds between snapshot checks on the host.")

(defvar tt-mirror--server nil "The listening process.")
(defvar tt-mirror-host-mode nil "Non-nil while host mirror resources are owned.")
(defvar tt-mirror--clients nil "Connected terminal processes.")
(defvar tt-mirror--frame nil "The launch frame, or the publication pin for direct serve.")
(defvar tt-mirror--owned-terminal nil "The private tty owned by phoneclient.")
(defvar tt-mirror--owned-frames nil "Owned tty frames in creation order.")
(defvar tt-mirror--timer nil)
(defvar tt-mirror--last nil "The last snapshot sent (without :seq).")
(defvar tt-mirror--phoneclient nil "The pty-owning helper process.")
(defvar tt-mirror--last-line-state nil
  "Identity of the wire grant or end notice captured with `tt-mirror--last'.")
(defvar tt-mirror--position-results nil
  "Latest numbered POSITION outcome by client id, replaced on each result.")
(defvar tt-mirror--last-position-results nil
  "Results captured with the current picture, before client-specific delivery.")
(defvar tt-mirror--row-cache nil "Window rows from the last successful capture.")
(defvar tt-mirror--collect-rows nil "Non-nil while collecting rows for a capture.")
(defvar tt-mirror--new-rows nil "Rows collected so far during this capture.")
(defvar tt-mirror--row-end nil "Computed window end for the current row pass.")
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
(defvar tt-mirror--ack-refresh-pending nil
  "Non-nil when a completed mirror command still needs an idle ack refresh.")
(defvar tt-mirror--token nil "Current host authentication token.")
(defvar tt-mirror--token-file nil "File holding the current host token.")
(defvar tt-mirror--phoneclient-acks-file nil "Its written-key state file.")
(defvar tt-mirror--phoneclient-control nil "Its Unix control connection.")
(defvar tt-mirror--quit-reported nil
  "Non-nil after the command loop reported a quit not yet sent as QUITDONE.")
(defvar tt-mirror--phoneclient-stopping nil
  "Non-nil while deliberately tearing down the owned helper and frame.")
(defvar tt-mirror-agency-url nil
  "Agency WebSocket URL for the optional Q15 relay, or nil for TCP/SSH.")
(defvar tt-mirror-agency-room-function
  (lambda (port) (format "tt-mirror-%d" port))
  "Function mapping a mirror PORT to its Agency relay room name.")
(defvar tt-mirror--agency-bridge nil "Owned host-side Agency bridge process.")
(defvar tt-mirror--keyboard-owner nil "Client id holding the input lease.")
(defvar tt-mirror--keyboard-requests nil "Viewer client ids awaiting a grant.")
(defvar tt-mirror--clip-client nil "Keyboard owner's opted-in snapshot connection.")
(defvar tt-mirror--clip-original-paste nil)
(defvar tt-mirror--clip-original-cut nil)

(defun tt-mirror--clip-supported-p (proc)
  "Allow clipboard exchange only for the authenticated keyboard owner."
  (and (process-get proc 'tt-mirror-authenticated)
       tt-mirror--keyboard-owner
       (equal (process-get proc 'tt-mirror-client-id) tt-mirror--keyboard-owner)
       (processp tt-mirror--phoneclient)
       (process-get tt-mirror--phoneclient 'tt-mirror-clip-supported)))

(defun tt-mirror--clip-paste ()
  "Offer one unseen phone selection to Emacs's own `current-kill'."
  (let ((text (process-get tt-mirror--clip-client 'tt-mirror-clip-unseen)))
    (if text
        (progn
          (process-put tt-mirror--clip-client 'tt-mirror-clip-unseen nil)
          text)
      (when tt-mirror--clip-original-paste
        (funcall tt-mirror--clip-original-paste)))))

(defcustom tt-mirror-clip-commands
  '(kill-ring-save copy-region-as-kill clipboard-kill-ring-save)
  "Commands whose kills are sent to the phone's clipboard.
Other kills (M-DEL, C-k, C-w) stay in Zone's kill ring only: sending each
one-word deletion cluttered the Android clipboard (Joe, 2027-01-01)."
  :type '(repeat symbol)
  :group 'tt-mirror)

(defun tt-mirror--clip-cut (text)
  "Publish TEXT to the original selection and queue a copy for the phone.
Only kills made by `tt-mirror-clip-commands' are queued."
  (when tt-mirror--clip-original-cut
    (funcall tt-mirror--clip-original-cut text))
  (when-let* ((proc tt-mirror--clip-client))
    ;; A later Zone kill supersedes any clipboard value not yet yanked,
    ;; whether or not it goes to the phone: C-y yanks the newest kill.
    (process-put proc 'tt-mirror-clip-unseen nil)
    (cond
     ((not (memq this-command tt-mirror-clip-commands)))
     ((> (string-bytes (encode-coding-string text 'utf-8-unix)) 65536)
      (process-put proc 'tt-mirror-clip-pending nil)
      (message "tt-mirror: clipboard exceeds 64 KB; refused"))
     ((not (equal text (process-get proc 'tt-mirror-clip-last)))
      (let ((plain (substring-no-properties text)))
        (process-put proc 'tt-mirror-clip-last plain)
        (process-put proc 'tt-mirror-clip-pending plain))))))

(defun tt-mirror--clip-detach ()
  "Restore the exact hooks in use before this keyboard lease."
  (when tt-mirror--clip-client
    (dolist (key '(tt-mirror-clip-unseen tt-mirror-clip-pending
                   tt-mirror-clip-last tt-mirror-clip-number))
      (process-put tt-mirror--clip-client key nil))
    (setq interprogram-paste-function tt-mirror--clip-original-paste
          interprogram-cut-function tt-mirror--clip-original-cut
          tt-mirror--clip-client nil
          tt-mirror--clip-original-paste nil
          tt-mirror--clip-original-cut nil)))

(defun tt-mirror--clip-enable (proc)
  "Install the selection hooks once for a capable, opted-in PROC."
  (when (tt-mirror--clip-supported-p proc)
    (unless (eq proc tt-mirror--clip-client)
      (tt-mirror--clip-detach)
      (setq tt-mirror--clip-client proc
            tt-mirror--clip-original-paste interprogram-paste-function
            tt-mirror--clip-original-cut interprogram-cut-function
            interprogram-paste-function #'tt-mirror--clip-paste
            interprogram-cut-function #'tt-mirror--clip-cut))
    t))

(defun tt-mirror--clip-apply (client number text)
  "Record CLIENT's numbered external selection without editing the kill ring."
  (when-let* ((proc (seq-find (lambda (p)
                               (and (process-live-p p)
                                    (equal client (process-get p 'tt-mirror-client-id))))
                             tt-mirror--clients))
              ((tt-mirror--clip-enable proc)))
    (process-put proc 'tt-mirror-clip-number number)
    (process-put proc 'tt-mirror-clip-pending nil)
    (process-put proc 'tt-mirror-clip-last text)
    (process-put proc 'tt-mirror-clip-unseen text)
    t))
(defvar tt-mirror--host-id nil "Opaque identity of this serving host run.")
(defvar tt-mirror--identity-counter 0 "Counter for host-scoped object ids.")
(defvar tt-mirror--frame-ids nil "Identity alist for published frames.")
(defvar tt-mirror--window-ids nil "Identity alist for published windows.")
(defvar tt-mirror--buffer-ids nil "Identity alist for published buffers.")
(defcustom tt-mirror-line-mode-enabled t
  "Non-nil permits the keyboard owner to request an RGA input-region grant.
This is enabled by default for eligible REPL and minibuffer input regions.
Set it to nil on either end to retain key-at-a-time input."
  :type 'boolean :group 'tt-mirror)
(defcustom tt-mirror-reconnect-lease 30
  "Seconds to retain a negotiated line grant after its owner disconnects.
Zero disables retaining grants."
  :type 'number :group 'tt-mirror)
(defvar tt-mirror--reconnect-timer nil
  "Expiry timer for the disconnected keyboard owner's grant.")

(defun tt-mirror--cancel-reconnect-lease ()
  (when (timerp tt-mirror--reconnect-timer)
    (cancel-timer tt-mirror--reconnect-timer))
  (setq tt-mirror--reconnect-timer nil))

(defvar tt-mirror--line-grant nil "The one active phone-owned input grant.")
(defvar tt-mirror--line-ended nil
  "Last ended line grant as (:client CLIENT :id ID :reason REASON).")
(defvar tt-mirror--line-applying nil
  "Dynamically non-nil while applying a granted Together operation.")

(defun tt-mirror--protocol-id (object table prefix)
  "Return OBJECT's stable host-scoped id from TABLE, using PREFIX if new."
  (or (cdr (assq object (symbol-value table)))
      (let ((id (format "%s%d" prefix (cl-incf tt-mirror--identity-counter))))
        (set table (cons (cons object id) (symbol-value table)))
        id)))

(defun tt-mirror--prune-protocol-ids (frame)
  "Keep IDs for live frames, windows and displayed buffers on FRAME's mirror.
Hidden siblings on the owned tty keep their IDs; direct serve keeps IDs
only for objects on the pinned frame."
  (let* ((frames (if (tt-mirror--owned-frame-p frame)
                     (frames-on-display-list tt-mirror--owned-terminal)
                   (list frame)))
         (windows (cl-loop for sibling in frames append (window-list sibling t)))
         (buffers (mapcar #'window-buffer windows)))
    (setq tt-mirror--frame-ids
          (cl-delete-if-not (lambda (entry) (memq (car entry) frames))
                            tt-mirror--frame-ids)
          tt-mirror--window-ids
          (cl-delete-if-not (lambda (entry) (memq (car entry) windows))
                            tt-mirror--window-ids)
          tt-mirror--buffer-ids
          (cl-delete-if-not (lambda (entry) (memq (car entry) buffers))
                            tt-mirror--buffer-ids))))

(defun tt-mirror--window-tree-node (node)
  "Encode a node from `window-tree' as a surface-independent protocol tree."
  (if (windowp node)
      (list :type 'leaf :edges (window-edges node) :window-id
            (tt-mirror--protocol-id node 'tt-mirror--window-ids "w"))
    (list :type 'split
          :edges (cadr node)
          ;; A nil combination is left-to-right; t is top-to-bottom.
          :axis (if (car node) 'vertical 'horizontal)
          :children (mapcar #'tt-mirror--window-tree-node (cddr node)))))

(defun tt-mirror--publish-keyboard-owner ()
  "Publish the current keyboard owner to phoneclient and snapshot clients."
  (when (and tt-mirror--clip-client
             (not (tt-mirror--clip-supported-p tt-mirror--clip-client)))
    (tt-mirror--clip-detach))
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
  (when (and tt-mirror--line-grant
             (not (equal client-id (plist-get tt-mirror--line-grant :client))))
    (tt-mirror--line-end 'keyboard-transferred))
  (tt-mirror--cancel-reconnect-lease)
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

(defconst tt-mirror--wire-face-attributes
  '(:weight :slant :underline :overline :extend :strike-through :box
    :inverse-video :foreground :background)
  "Face attributes that are meaningful on the projected terminal frame.")

(defvar tt-mirror--resolved-face-cache nil
  "Snapshot-local cache of resolved host faces.")

(defun tt-mirror--face-spec-attribute (face attribute frame)
  "Return FACE's explicit ATTRIBUTE on FRAME, or `unspecified'."
  (cond
   ((and (symbolp face) (facep face))
    (let ((value (face-attribute face attribute frame nil)))
      (if (eq value 'unspecified)
          (let ((inherit (face-attribute face :inherit frame nil)))
            (if (eq inherit 'unspecified) 'unspecified
              (tt-mirror--face-spec-attribute inherit attribute frame)))
        value)))
   ((and (listp face) (keywordp (car face)))
    (if (plist-member face attribute)
        (plist-get face attribute)
      (let ((inherit (plist-get face :inherit)))
        (if inherit (tt-mirror--face-spec-attribute inherit attribute frame)
          'unspecified))))
   ((listp face)
    (let ((specs face) (value 'unspecified))
      (while (and specs (eq value 'unspecified))
        (setq value (tt-mirror--face-spec-attribute (pop specs) attribute frame)))
      value))
   (t 'unspecified)))

(defun tt-mirror--resolved-face (face &optional frame)
  "Return FACE as a plist of resolved attributes on host FRAME."
  (let* ((frame (or frame (selected-frame)))
         (key (cons face frame))
         (cached (and tt-mirror--resolved-face-cache
                      (gethash key tt-mirror--resolved-face-cache))))
    (if cached
        (cdr cached)
      (let (result)
        (dolist (attribute tt-mirror--wire-face-attributes)
          (let ((value (tt-mirror--face-spec-attribute face attribute frame)))
            (when (eq value 'unspecified)
              (setq value (face-attribute 'default attribute frame t)))
            (unless (eq value 'unspecified)
              (setq result (plist-put result attribute value)))))
        (when tt-mirror--resolved-face-cache
          (puthash key (cons t result) tt-mirror--resolved-face-cache))
        result))))

(defun tt-mirror--faces-only (string &optional frame)
  "Return STRING with face names resolved on host FRAME."
  (let ((out (substring-no-properties string))
        (pos 0)
        (len (length string)))
    (while (< pos len)
      (let ((next (next-single-property-change pos 'face string len))
            (face (get-text-property pos 'face string)))
        (when face
          (put-text-property pos next 'face
                             (tt-mirror--resolved-face face frame) out))
        (setq pos next)))
    out))

(defun tt-mirror--display-column (out column)
  "Return the column after OUT, which started at COLUMN on its first row."
  (let ((newline (cl-position ?\n out :from-end t)))
    (if newline
        (string-width out (1+ newline))
      (+ (or column 0) (string-width out)))))

(defun tt-mirror--display-space (display out column)
  "Expand an integer space DISPLAY after OUT, or return nil for other specs."
  (when (eq (car-safe display) 'space)
    (let ((align (plist-get (cdr display) :align-to))
          (width (plist-get (cdr display) :width)))
      (cond
       ((integerp align)
        (make-string (max 0 (- align (tt-mirror--display-column out column))) ?\s))
       ((and (integerp width) (>= width 0))
        (make-string width ?\s))))))

(defun tt-mirror--displayed-string (string &optional point depth column)
  "Return (DISPLAYED MAPPED-POINT) for STRING.
Replace each eq-identical display string or space run once.  COLUMN is
the initial display column.  POINT is a character offset in STRING and
is mapped to the corresponding character offset in DISPLAYED."
  (let ((pos 0) (len (length string)) (out "") mapped
        (depth (or depth 0)))
    (while (< pos len)
      (let* ((display (get-text-property pos 'display string))
             (next (next-single-property-change pos 'display string len)))
        ;; Be explicit about Emacs's one replacement for an eq-identical run.
        (while (and (< next len)
                    (eq (get-text-property next 'display string) display))
          (setq next (next-single-property-change next 'display string len)))
        (let* ((shown (or (tt-mirror--display-space display out column)
                          (and (stringp display) (< depth 8)
                               (car (tt-mirror--displayed-string
                                     display nil (1+ depth)
                                     (tt-mirror--display-column out column))))))
               (replacement (or shown (substring string pos next)))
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
              (setq mapped (+ out-start (if shown (length replacement)
                                          (- point pos)))))))
          (setq out (concat out replacement)
                pos next))))
    (list out (and point (or mapped (length out))))))

(defun tt-mirror--displayed-faces (string &optional point column)
  "Apply display strings and spaces in STRING from COLUMN, retaining faces.
Return (STRING MAPPED-POINT); see `tt-mirror--displayed-string'."
  (pcase-let ((`(,shown ,mapped) (tt-mirror--displayed-string string point nil column)))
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
                                      'face (tt-mirror--resolved-face face)
                                      out))
        (setq pos next)))
    out))

(defun tt-mirror--next-boundary (pos end)
  "The next position after POS, at most END, where display may change.
This counts invisibility, display strings and faces from text or overlays."
  (min (next-single-char-property-change pos 'invisible nil end)
       (next-single-char-property-change pos 'display nil end)
       (next-single-char-property-change pos 'face nil end)))

(defun tt-mirror--displayed-region (begin end &optional point window region-point column positions)
  "Return (DISPLAYED MAPPED-POINT) for buffer text BEGIN through END.
This applies display strings, spaces from initial COLUMN and invisibility
in one pass.  Invisible runs whose `invisible-p' value is 2 become one
ellipsis; other invisible runs disappear.  Character properties are
read from buffer positions so overlay invisibility is honored.
REGION-POINT is the window's point for highlighting the active region,
even when there is no POINT to map in this slice.
With POSITIONS, return a third element of sparse source spans."
  ;; A mapped leaf carries its source mark separately.  Baking the region
  ;; into its faces would leave a stale highlight after a local C-g.
  (let ((pos begin) (out "")
        (region-point (and (not positions) (or region-point point))) mapped spans)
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
        (let* ((shown (or (tt-mirror--display-space display out column)
                          (and (stringp display)
                               (car (tt-mirror--displayed-faces
                                     display nil (tt-mirror--display-column out column))))))
               (replacement (tt-mirror--one-line
                             (cond (ellipsis "...")
                                   (invisible "")
                                   (shown shown)
                                   (t (tt-mirror--region-with-faces
                                       pos next window region-point)))))
               ;; Only a display replacement borrows the covered text's
               ;; face; plain runs keep their own text-property faces.
               ;; (A run can span several faces, and overlay faces such
               ;; as the region are not mirrored yet.)
               (face (and shown
                          (tt-mirror--face-at pos window region-point)))
               (out-start (length out)))
          (when (and face (> (length replacement) 0)
                     (not (text-property-not-all
                           0 (length replacement) 'face nil replacement)))
            (setq replacement (copy-sequence replacement))
            (put-text-property 0 (length replacement) 'face
                               (tt-mirror--resolved-face face) replacement))
          (when (and point (null mapped))
            (cond
             ((<= point pos) (setq mapped out-start))
             ((<= point next)
              (setq mapped
                    (if (or invisible shown)
                        (+ out-start (length replacement))
                      (+ out-start (- point pos)))))))
          (when (and positions (or invisible shown))
            (push (vector out-start (length replacement) (- next pos)
                          (if (string-empty-p replacement) 'hidden 'display))
                  spans))
          (setq out (concat out replacement)
                pos next))))
    (let ((result (list out (and point (or mapped (length out))))))
      (if positions (append result (list (nreverse spans))) result))))

(defun tt-mirror--overlay-affix (overlay property)
  "Return OVERLAY's string PROPERTY with its face, or nil.
Keep display properties until the anchor's column is known."
  (let ((string (overlay-get overlay property)))
    (when (stringp string)
      (let ((face (overlay-get overlay 'face)))
        (when (and face (> (length string) 0)
                   (not (text-property-not-all
                         0 (length string) 'face nil string)))
          (setq string (copy-sequence string))
          (put-text-property 0 (length string) 'face face string)))
      string)))

(defun tt-mirror--overlay-affixes (window begin end)
  "Collect WINDOW's overlay strings anchored from BEGIN through END.
Return (POSITION AFTER BEFORE) entries ordered by buffer position.
AFTER is the combined after-string; BEFORE is a reversed list of before-strings."
  (let ((by-position (make-hash-table :test #'eql)) entries)
    ;; Include overlays ending just at BEGIN or starting just at END.  Unlike
    ;; `overlay-lists', `overlays-in' also finds empty overlays at point-max.
    (dolist (ov (overlays-in (max (point-min) (1- begin))
                            (min (point-max) (1+ end))))
      (let ((owner (overlay-get ov 'window)))
        (when (and (overlay-buffer ov) (or (null owner) (eq owner window)))
          (dolist (side '(after-string before-string))
            (let* ((before (eq side 'before-string))
                   (pos (if before (overlay-start ov) (overlay-end ov))))
              (when (<= begin pos end)
                (when-let* ((string (tt-mirror--overlay-affix ov side)))
                  (let ((entry (or (gethash pos by-position)
                                   (puthash pos (list pos nil nil) by-position))))
                    (push string (nth (if before 2 1) entry))))))))))
    (maphash (lambda (pos entry)
               (push (list pos (apply #'concat (nreverse (nth 1 entry)))
                           (nth 2 entry))
                     entries))
             by-position)
    (sort entries (lambda (a b) (< (car a) (car b))))))

(defun tt-mirror--displayed-with-affixes
    (begin end point window affixes &optional region-point column positions)
  "Render BEGIN through END in WINDOW with sorted AFFIXES and map POINT.
REGION-POINT is the window's point for highlighting the active region."
  (let ((pos begin) (out "") mapped spans)
    (cl-labels ((emit (stop include-stop)
                  (pcase-let ((`(,shown ,offset . ,extra)
                               (tt-mirror--displayed-region
                                pos stop
                                (and point (null mapped) (<= pos point)
                                     (or (< point stop)
                                         (and include-stop (= point stop)))
                                     point)
                                window region-point
                                (tt-mirror--display-column out column) positions)))
                    (dolist (span (car extra))
                      (aset span 0 (+ (length out) (aref span 0)))
                      (push span spans))
                    (when offset (setq mapped (+ (length out) offset)))
                    (setq out (concat out shown) pos stop))))
      (dolist (entry affixes)
        (pcase-let ((`(,anchor ,after ,before) entry))
          (emit anchor nil)
          ;; The cursor precedes an after-string but follows a before-string.
          (when (and point (= point anchor))
            (setq mapped (length out)))
          (cl-loop for string in (cons after (reverse before))
                   for side = 'after then 'before
                   for shown = (car (tt-mirror--displayed-faces
                                     string nil (tt-mirror--display-column out column)))
                   do (when (and positions (not (string-empty-p shown)))
                        (push (vector (length out) (length shown) 0 side) spans))
                   do (setq out (concat out shown)))
          (when (and before point (= point anchor))
            (setq mapped (length out)))))
      (emit end (null mapped)))
    (let ((result (list out (and point (or mapped (length out))))))
      (if positions (append result (list (nreverse spans))) result))))

(defun tt-mirror--minibuffer-displayed (window &optional point)
  "Return WINDOW's displayed minibuffer text and mapped POINT."
  (with-current-buffer (window-buffer window)
    (let ((begin (point-min)) (end (point-max)))
      (tt-mirror--displayed-with-affixes
       begin end point window (tt-mirror--overlay-affixes window begin end)))))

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

(defun tt-mirror--segment-spans (spans offset stop)
  "Clip SPANS to one rendered segment from OFFSET through STOP.
A newline inside an affix starts another fragment at the same anchor."
  (let (result)
    (dolist (span spans)
      (let* ((begin (aref span 0))
             (end (+ begin (aref span 1)))
             (kind (aref span 3)))
        (when (and (<= begin stop) (>= end offset))
          (push (vector (- (max offset begin) offset)
                        (- (min stop end) (max offset begin))
                        (aref span 2)
                        (cond ((>= begin offset) kind)
                              ((eq kind 'before) 'before-continuation)
                              (t 'after-continuation)))
                result))))
    (nreverse result)))

(defun tt-mirror--position-row (start segment column prefix spans)
  "Encode START and the source count for SEGMENT, then its exceptional spans.
SPANS use character offsets before expanding tabs and adding PREFIX."
  (let ((count (length segment))
        (shift (length prefix))
        (col column)
        (i 0) result)
    (unless (string-empty-p prefix)
      (push (vector 0 shift 0 'prefix) result))
    (dolist (span spans)
      (cl-incf count (- (aref span 2) (aref span 1))))
    (if (not (string-search "\t" segment))
        (dolist (span spans)
          (aset span 0 (+ shift (aref span 0)))
          (push span result))
      ;; Use the same tab stops as tt-mirror--expand-tabs. A tab inside
      ;; replacement text expands that span, not a second source character.
      (while (< i (length segment))
        (let* ((span (and spans (= i (aref (car spans) 0)) (pop spans)))
               (end (if span (+ i (aref span 1)) (1+ i)))
               (shown (+ i shift)))
          (while (< i end)
            (let* ((c (aref segment i))
                   (width (if (eq c ?\t) (- tab-width (% col tab-width)) (char-width c))))
              (when (eq c ?\t)
                (unless span (push (vector (+ i shift) width 1 'tab) result))
                (cl-incf shift (1- width)))
              (cl-incf col width)
              (cl-incf i)))
          (when span
            (aset span 0 shown)
            (aset span 1 (- (+ i shift) shown))
            (push span result))))
      (dolist (span spans)
        (aset span 0 (+ shift (aref span 0)))
        (push span result)))
    (apply #'vector start count (nreverse result))))

(defun tt-mirror--row-prefix (pos continuation)
  "Return the displayed string prefix at POS for this visual row.
CONTINUATION chooses `wrap-prefix'; otherwise use `line-prefix'."
  (let* ((property (if continuation 'wrap-prefix 'line-prefix))
         (value (or (get-char-property pos property)
                    (symbol-value property))))
    (if (stringp value)
        (tt-mirror--one-line (car (tt-mirror--displayed-faces value)))
      "")))

(defun tt-mirror--row-motion (window affixes)
  "Advance through one display row, joining splits at multiline AFFIXES."
  (let* ((begin (point))
         (moved (vertical-motion 1 window))
         (advanced (> (point) begin)))
    ;; A tty can stop right at an affix's anchor, despite the first fragment
    ;; belonging on the preceding row.  The shared renderer will insert its
    ;; actual row breaks, so advance past this split, not a buffer newline.
    (while (and advanced (not (eobp)) (not (eq (char-before) ?\n))
                (when-let* ((entry (assq (point) affixes)))
                  (or (string-search "\n" (nth 1 entry))
                      (seq-some (lambda (s) (string-search "\n" s)) (nth 2 entry)))))
      (let ((anchor (point)))
        (vertical-motion 1 window)
        (setq advanced (> (point) anchor))))
    moved))

(defvar-local tt-mirror--line-number-cache nil
  "(TICK POS . LINE) from the last absolute line count in this buffer.")

(defun tt-mirror--line-number-cached (pos)
  "Absolute line number of POS, counted again only after the text changed.
One count from the top of a 4.9 MB buffer takes about 10 ms, and the host
snapshots ten times a second (profile, 2027-01-01)."
  (let ((tick (buffer-chars-modified-tick))
        (cache tt-mirror--line-number-cache))
    (if (and cache (eql (car cache) tick) (eql (cadr cache) pos))
        (cddr cache)
      (let ((line (line-number-at-pos pos t)))
        (setq tt-mirror--line-number-cache (cons tick (cons pos line)))
        line))))

(defun tt-mirror--word-boundaries (positions width)
  "Return Zone's word stops within the visible source POSITIONS.
Scan in the original buffer, including short hidden delimiters.  A fold
larger than a row makes the map unavailable rather than scanning its body.
An edge reached inside the buffer is uncertain when a word touches it."
  ;; A single hidden run can be split across many soft-wrapped rows.
  ;; Budget the compressed source across the whole picture.
  (when (and positions
             (<= (cl-loop for entry in positions
                          sum (cl-loop for i from 2 below (length entry)
                                       for span = (aref entry i)
                                       sum (max 0 (- (aref span 2) (aref span 1)))))
                 width))
    (let* ((lo (aref (car positions) 0))
           (last (car (last positions)))
           (hi (+ (aref last 0) (aref last 1)))
           (before (> lo (point-min)))
           (after (< hi (point-max)))
           starts ends)
      (save-excursion
        (save-restriction
          (narrow-to-region lo hi)
          (goto-char lo)
          (while (and (< (point) hi) (forward-word 1))
            (push (point) ends))
          (goto-char hi)
          (while (and (> (point) lo) (backward-word 1))
            (push (point) starts))))
      (let ((open-start (and before (equal (car starts) lo)))
            (open-end (and after (equal (car ends) hi))))
        (list :backward (vconcat (if open-start (cdr starts) starts))
              :forward (vconcat (nreverse (if open-end (cdr ends) ends)))
              :open-start open-start :open-end open-end)))))

(defun tt-mirror--rows (w)
  "Return W's screen rows as a list of strings, and where point is.
The value is (ROWS POINT-ROW POINT-COL LINE-NUMBERS LINE-NUMBER-WIDTH
WRAPPED-ROWS POSITIONS ROW-ENDS WORDS).
POINT-COL is in buffer-text display columns.  Each LINE-NUMBERS entry
is (NUMBER . CURRENT), or nil for a continuation row.
Soft wraps follow `vertical-motion' and end in a tty-style backslash.
WRAPPED-ROWS lists the zero-based indices where a mark was appended.
Overlay string newlines add rows without a wrap marker.
For the selected ordinary window, POSITIONS and ROW-ENDS align with ROWS.
Each position vector starts with the absolute source start and count,
then exceptions [shown-offset shown-length source-length kind].  Row ends
are newline, soft, affix, clipped or end.  A synthetic mark is not counted."
  (with-current-buffer (window-buffer w)
    (save-excursion
      (let* ((body (window-body-height w))
             (end (or tt-mirror--row-end (window-end w t) (point-max)))
             (pt (window-point w))
             (numbers-on display-line-numbers)
             (number-width
              (and numbers-on
                   (+ 2 (with-selected-window w
                          (line-number-display-width)))))
             ;; One whole-buffer count per snapshot.  Counting each row from
             ;; the top of a 4.9 MB REPL buffer ten times a second took 11%
             ;; of the host's CPU (profile, 2027-01-01).
             (base-pos (and numbers-on
                            (save-excursion (goto-char (window-start w))
                                            (line-beginning-position))))
             (base-line (and numbers-on (tt-mirror--line-number-cached base-pos)))
             (line-at (lambda (pos)
                        (let ((bol (save-excursion (goto-char pos)
                                                   (line-beginning-position))))
                          (if (>= bol base-pos)
                              (+ base-line (count-lines base-pos bol))
                            (line-number-at-pos pos t)))))
             (current-number (and numbers-on (funcall line-at pt)))
             (affixes (tt-mirror--overlay-affixes w (window-start w) end))
             (row-count 0)
             (map-source (and (eq w (frame-selected-window (window-frame w)))
                              (not (and (equal (buffer-name) " *LV*")
                                        (window-dedicated-p w)))))
             rows row-positions point-row point-col wrapped-rows positions row-ends)
        (goto-char (window-start w))
        (while (and (< row-count body) (<= (point) end)
                    (not (and rows (eobp) (null affixes))))
          (let* ((b (point))
                 (start-col (current-column))
                 (continuation (/= b (line-beginning-position)))
                 (prefix (tt-mirror--row-prefix b continuation))
                 (moved (tt-mirror--row-motion w affixes))
                 (e (point))
                 (eol (and (> e b) (eq (char-before e) ?\n)))
                 (text-end (if eol (1- e) e))
                 (wrap (not (or eol (eobp) (= moved 0) (= e b))))
                 (target (and (null point-row) (<= b pt)
                              (or (< pt e) (and (not wrap) (= pt text-end))
                                  (and (= pt e) (eobp) (not (assoc e affixes))))
                              (min pt text-end)))
                 row-affixes)
            ;; A soft wrap shares an anchor with the next slice. Include it
            ;; there only, not at both ends. A newline position belongs here.
            (while (and affixes (let ((anchor (caar affixes)))
                                  (if wrap (< anchor text-end) (<= anchor text-end))))
              (push (pop affixes) row-affixes))
            (pcase-let* ((`(,shown ,mapped . ,extra)
                          (if row-affixes
                              (tt-mirror--displayed-with-affixes
                               b text-end target w (nreverse row-affixes) pt
                               (string-width prefix) map-source)
                            (tt-mirror--displayed-region b text-end target w pt
                                                         (string-width prefix) map-source)))
                         (segments (split-string shown "\n" nil))
                         (offset 0)
                         (row-pos b)
                         (source b))
              (while (and segments (< row-count body))
                (let* ((segment (pop segments))
                       (stop (+ offset (length segment)))
                       (row (concat prefix (tt-mirror--expand-tabs segment start-col))))
                  (when (and mapped (<= offset mapped stop))
                    (setq point-row row-count
                          point-col (+ (string-width prefix)
                                       (string-width
                                        (tt-mirror--expand-tabs
                                         (substring segment 0 (- mapped offset)) start-col)))))
                  (push row-pos row-positions)
                  (when map-source
                    (let ((entry (tt-mirror--position-row
                                  source segment start-col prefix
                                  (tt-mirror--segment-spans (car extra) offset stop))))
                      (push entry positions)
                      (cl-incf source (aref entry 1))
                      (push (cond ((and (= (1+ row-count) body)
                                        (or segments (not (eobp)))) 'clipped)
                                  (segments 'affix)
                                  (eol 'newline)
                                  (wrap 'soft)
                                  ((eobp) 'end)
                                  (t 'clipped))
                            row-ends)))
                  (when (and wrap (null segments))
                    (push row-count wrapped-rows)
                    (setq row (concat row "\\")))
                  (push row rows)
                  (cl-incf row-count)
                  (setq offset (1+ stop) start-col 0 prefix "" row-pos nil))))
            (when (or (= moved 0) (= e b)) (goto-char (1+ end)))))
        (setq rows (nreverse rows) row-positions (nreverse row-positions))
        (let ((i 0) numbers)
          (dolist (pos row-positions)
            (let* ((line (and numbers-on pos
                              (= pos (save-excursion
                                       (goto-char pos)
                                       (line-beginning-position)))
                              (funcall line-at pos)))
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
          (setq positions (nreverse positions))
          (list rows point-row point-col
                (and numbers-on (nreverse numbers)) number-width
                (nreverse wrapped-rows) positions (nreverse row-ends)
                (tt-mirror--word-boundaries positions (window-body-width w))))))))

(defun tt-mirror--hint-cells (line)
  "Return LINE's cells, using its alignment spaces as column boundaries."
  (let ((start 0) (pos 0) (end (length line)) cells)
    (while (< pos end)
      (let ((display (get-text-property pos 'display line))
            (next (next-single-property-change pos 'display line end)))
        (when (and (eq (car-safe display) 'space)
                   (integerp (plist-get (cdr display) :align-to)))
          (push (substring line start pos) cells)
          (setq start next))
        (setq pos next)))
    (push (substring line start) cells)
    (mapcar (lambda (cell) (car (tt-mirror--displayed-faces cell)))
            (nreverse cells))))

(defun tt-mirror--lv-hint ()
  "Describe the complete LV buffer independently of its visible screen rows."
  (let ((lines (split-string (buffer-string) "\n")))
    (when (equal (car (last lines)) "")
      (setq lines (butlast lines)))
    (list :kind 'lv :rows (mapcar #'tt-mirror--hint-cells lines))))

(defun tt-mirror--row-settings (w)
  "Return the cheap inputs to row layout in W's current buffer."
  (let ((frame (window-frame w)))
    (list (current-buffer) (buffer-modified-tick) (point-min) (point-max)
          (window-start w) tt-mirror--row-end (window-point w)
          (copy-sequence (syntax-table))
          (eq w (frame-selected-window frame)) (selected-frame)
          (and transient-mark-mode mark-active (mark t))
          (window-hscroll w) (window-vscroll w t)
          (window-edges w) (window-body-width w) (window-body-height w)
          (window-margins w) (window-fringes w) (window-scroll-bars w)
          (frame-char-width frame) (frame-char-height frame)
          (frame-parameter frame 'font)
          display-line-numbers display-line-numbers-current-absolute
          display-line-numbers-width display-line-numbers-widen
          display-line-numbers-offset
          truncate-lines truncate-partial-width-windows word-wrap
          (bound-and-true-p word-wrap-by-category) (bound-and-true-p auto-hscroll-mode)
          tab-width ctl-arrow bidi-display-reordering bidi-paragraph-direction
          (copy-tree buffer-invisibility-spec) (copy-tree face-remapping-alist)
          (tt-mirror--row-property line-prefix) (tt-mirror--row-property wrap-prefix)
          (copy-sequence (window-display-table w))
          (copy-sequence buffer-display-table)
          (copy-sequence standard-display-table))))

(defun tt-mirror--row-property (value &optional depth)
  "Freeze a display VALUE that can change without a buffer tick.
Conditional display may depend on arbitrary Lisp state.  A fresh symbol
forces a render for that window.  Bound recursion for self-referential specs."
  (setq depth (or depth 0))
  (cond ((or (> depth 32) (eq (car-safe value) 'when))
         (make-symbol "dynamic-display"))
        ((stringp value)
         (let ((pos 0) (copy (copy-sequence value)))
           (while (< pos (length value))
             (let ((next (next-property-change pos value (length value))))
               (dolist (prop '(display face))
                 (when-let* ((item (get-text-property pos prop value)))
                   (put-text-property pos next prop
                                      (tt-mirror--row-property item (1+ depth)) copy)))
               (setq pos next)))
           copy))
        ((consp value) (cons (tt-mirror--row-property (car value) (1+ depth))
                             (tt-mirror--row-property (cdr value) (1+ depth))))
        (t value)))

(defun tt-mirror--row-properties (w)
  "Collect visible display inputs in W, including zero-width overlays.
Ordinary buffer edits have a tick.  Overlays and edits to property strings
do not.  Walk property boundaries rather than characters or visual lines."
  (let ((begin (window-start w)) (end tt-mirror--row-end) properties)
    (dolist (ov (overlays-in (max (point-min) (1- begin))
                             (min (point-max) (1+ end))))
      (push (list ov (overlay-start ov) (overlay-end ov)
                  (overlay-get ov 'window) (overlay-get ov 'priority)
                  (tt-mirror--row-property (overlay-get ov 'before-string))
                  (tt-mirror--row-property (overlay-get ov 'after-string))
                  (tt-mirror--row-property (overlay-get ov 'face))
                  (tt-mirror--row-property (overlay-get ov 'invisible))
                  (tt-mirror--row-property (overlay-get ov 'display))
                  (tt-mirror--row-property (overlay-get ov 'line-prefix))
                  (tt-mirror--row-property (overlay-get ov 'wrap-prefix)))
            properties))
    (let ((pos begin))
      (while (< pos end)
        (let ((next (next-property-change pos nil end)))
          (push (list pos (tt-mirror--row-property (get-text-property pos 'face))
                      (tt-mirror--row-property (get-text-property pos 'invisible))
                      (tt-mirror--row-property (get-text-property pos 'display))
                      (tt-mirror--row-property (get-text-property pos 'line-prefix))
                      (tt-mirror--row-property (get-text-property pos 'wrap-prefix)))
                properties)
          (setq pos next))))
    properties))

(cl-defstruct tt-mirror--row-entry
  settings properties faces rows width-table saved-widths)

(defun tt-mirror--capture-rows (w)
  "Reuse W's rows only if their inputs and resolved faces still agree.
Direct snapshots remain full renders.  Capture caches only the windows in
the current picture, leaving mode lines and other live state to the caller."
  (if (not tt-mirror--collect-rows)
      (tt-mirror--rows w)
    (with-current-buffer (window-buffer w)
      (let* ((tt-mirror--row-end (or (window-end w t) (point-max)))
             (old (cdr (assq w tt-mirror--row-cache)))
             (settings (tt-mirror--row-settings w))
             (properties (tt-mirror--row-properties w))
             (same (and old
                        (equal-including-properties settings
                                                    (tt-mirror--row-entry-settings old))
                        (equal-including-properties properties
                                                    (tt-mirror--row-entry-properties old))))
             ;; Comparing the full character width table is expensive.  Only
             ;; do it on a possible hit.  A miss always renders with the live
             ;; table, and the next possible hit checks the saved copy again.
             (widths (and old (eq char-width-table (tt-mirror--row-entry-width-table old))
                          (tt-mirror--row-entry-saved-widths old)))
             (reuse (and same widths (equal widths char-width-table)
                         (or (not display-line-numbers)
                             (equal (nth 4 (tt-mirror--row-entry-rows old))
                                    (+ 2 (with-selected-window w
                                           (line-number-display-width)))))
                         (cl-loop for (face frame value) in (tt-mirror--row-entry-faces old)
                                  always (equal value
                                                (tt-mirror--resolved-face face frame)))))
             (entry
              (if reuse old
                (let* ((tt-mirror--resolved-face-cache (make-hash-table :test #'equal))
                       (rows (tt-mirror--rows w))
                       used)
                  (maphash (lambda (key value)
                             (push (list (car key) (cdr key) (cdr value)) used))
                           tt-mirror--resolved-face-cache)
                  (make-tt-mirror--row-entry
                   :settings settings :properties properties :faces used :rows rows
                   :width-table char-width-table
                   :saved-widths (if (and widths (not same)) widths
                                   (copy-sequence char-width-table)))))))
        (push (cons w entry) tt-mirror--new-rows)
        (tt-mirror--row-entry-rows entry)))))

;; phone2, 2027-01-01: every local move in a live agent REPL ended "cursor
;; move unconfirmed".  Output arrived above the cursor 15-30 times a second,
;; and a POSITION was checked against the picture's absolute positions (and
;; against the last 64 pictures' text, about 6 s of output).  Zone now logs
;; each text change and translates a POSITION through the changes made since
;; its picture, refusing only when a change touched the moved span.

(defvar-local tt-mirror--position-log nil
  "Text changes since `tt-mirror--position-log-since', newest first.
Each entry is (TICK TIME BEG END OLDLEN), as `after-change-functions' saw it.")

(defvar-local tt-mirror--position-log-since nil
  "Oldest picture tick the log can translate from, or nil when not logging.")

(defvar-local tt-mirror--position-log-tick nil
  "The chars-modified tick at the newest logged change.")

(defconst tt-mirror--position-log-age 60.0)
(defconst tt-mirror--position-log-limit 4096)

(defun tt-mirror--position-log-prune ()
  "Drop old entries; pins older than the newest dropped entry then refuse."
  (let ((now (float-time)) (kept nil) (count 0) (dropped nil))
    (dolist (entry tt-mirror--position-log)
      (if (and (not dropped) (< count tt-mirror--position-log-limit)
               (< (- now (nth 1 entry)) tt-mirror--position-log-age))
          (progn (push entry kept) (cl-incf count))
        (setq dropped (or dropped entry))))
    (when dropped
      (setq tt-mirror--position-log-since
            (max tt-mirror--position-log-since (car dropped))
            tt-mirror--position-log (nreverse kept)))))

(defun tt-mirror--position-log-change (beg end oldlen)
  "Log one text change for translating POSITIONs; ignore property changes."
  (when tt-mirror--position-log-since
    (let ((tick (buffer-chars-modified-tick)))
      (when (or (/= oldlen (- end beg))
                (not (eql tick tt-mirror--position-log-tick)))
        (setq tt-mirror--position-log-tick tick)
        (push (list tick (float-time) beg end oldlen) tt-mirror--position-log)
        (when (> (length tt-mirror--position-log)
                 (* 2 tt-mirror--position-log-limit))
          (tt-mirror--position-log-prune))))))

(defun tt-mirror--position-record (w)
  "Start logging changes in W's buffer, which now publishes positions."
  (with-current-buffer (window-buffer w)
    (if tt-mirror--position-log-since
        (tt-mirror--position-log-prune)
      (setq tt-mirror--position-log-since (buffer-chars-modified-tick)
            tt-mirror--position-log-tick (buffer-chars-modified-tick)
            tt-mirror--position-log nil)
      (add-hook 'after-change-functions #'tt-mirror--position-log-change nil t))))

(defconst tt-mirror--position-keys '(:from :point :mark :from-mark))

(defun tt-mirror--position-map (payload)
  "Translate PAYLOAD's positions from its picture's tick to the buffer now.
Return PAYLOAD with translated positions, or nil when the log does not reach
back that far or a change since the picture touched the moved span (from the
lowest position through the character after the highest)."
  (when-let* ((tick (plist-get payload :tick))
              ((integerp tick))
              (since tt-mirror--position-log-since)
              ((<= since tick (buffer-chars-modified-tick)))
              ((equal (car (plist-get payload :bounds)) (point-min)))
              (spots (cl-loop for key in tt-mirror--position-keys
                              for value = (plist-get payload key)
                              when (integerp value) collect (cons key value)))
              ((assq :from spots)))
    (let* ((lo (apply #'min (mapcar #'cdr spots)))
           (top (apply #'max (mapcar #'cdr spots)))
           ;; Through the character after the span, where there was one.
           (hi (if (eql top (cadr (plist-get payload :bounds))) top (1+ top)))
           (shift 0) (held t))
      (dolist (change (reverse (seq-take-while (lambda (c) (> (car c) tick))
                                               tt-mirror--position-log)))
        (when held
          (pcase-let* ((`(,_ ,_ ,beg ,end ,oldlen) change)
                       (lo* (+ lo shift)) (hi* (+ hi shift)))
            (cond
             ;; Wholly before the span (an insertion exactly at its start
             ;; lands inside it, after the window's point marker).
             ((and (<= (+ beg oldlen) lo*) (< beg lo*))
              (cl-incf shift (- (- end beg) oldlen)))
             ((>= beg hi*))
             (t (setq held nil))))))
      (when held
        (let ((mapped (copy-sequence payload)))
          (dolist (spot spots)
            (setq mapped (plist-put mapped (car spot) (+ (cdr spot) shift))))
          (and (cl-every (lambda (spot)
                           (<= (point-min) (plist-get mapped (car spot)) (point-max)))
                         spots)
               mapped))))))

(defun tt-mirror--window (w)
  "Snapshot of window W."
  (pcase-let ((`(,rows ,prow ,pcol ,line-numbers ,line-number-width ,wrapped-rows
                     ,positions ,row-ends ,words)
               (tt-mirror--capture-rows w)))
    (with-current-buffer (window-buffer w)
      (let ((tab (and (> (window-tab-line-height w) 0)
                      tab-line-format))
            (header (and (> (window-header-line-height w) 0)
                         header-line-format))
            (mode (> (window-mode-line-height w) 0)))
        (append
         (when (and (equal (buffer-name) " *LV*") (window-dedicated-p w))
           (list :hint (tt-mirror--lv-hint)))
         (when positions
           (tt-mirror--position-record w)
           (list :start (window-start w) :point (window-point w)
                 :mark (mark t) :mark-active (and mark-active t)
                 :mark-keys (cl-loop for key in '(?\C-@ ?\C-\s)
                                     when (eq (key-binding (vector key) nil nil (window-point w))
                                              'set-mark-command)
                                     collect key)
                 :bounds (list (point-min) (point-max))
                 :tick (buffer-chars-modified-tick)
                 :positions positions :row-ends row-ends :words words))
         (list :id (tt-mirror--protocol-id w 'tt-mirror--window-ids "w")
              :buffer-id (tt-mirror--protocol-id (current-buffer)
                                                 'tt-mirror--buffer-ids "b")
              :buffer (buffer-name)
              :edges (window-edges w)
              ;; Long lines are cut, not wrapped: by `truncate-lines', or
              ;; because the window is narrow (`truncate-partial-width-windows').
              :truncate (or truncate-lines
                            (truncated-partial-width-window-p w))
              :word-wrap (and word-wrap t)
              :tab-line (and tab (tt-mirror--faces-only
                                  (format-mode-line tab 'tab-line w)))
              :header-line (and header (tt-mirror--faces-only
                                        (format-mode-line header
                                                          'header-line w)))
              :rows rows
              :wrapped-rows wrapped-rows
              :line-numbers line-numbers
              :line-number-width line-number-width
              :line-number-face
              (and line-numbers (tt-mirror--resolved-face 'line-number))
              :line-number-current-face
              (and line-numbers
                   (tt-mirror--resolved-face 'line-number-current-line))
              :point-row prow
              :point-col pcol
              :mode-line-present mode
              :mode-line (and mode (tt-mirror--faces-only
                                    (format-mode-line mode-line-format nil w)))))))))

(defun tt-mirror--display-masked-p (start end)
  "Return non-nil when every character from START to END is display-masked."
  (and (< start end)
       (cl-loop for pos from start below end
                always (get-char-property pos 'display))))

(defun tt-mirror--input-start ()
  "Return (KIND . START) for the current buffer's editable prompt region.
The region runs from START to `point-max'.  Return nil when the buffer has no
eligible region.  Password minibuffers are never eligible: their underlying
text must remain host-only even though P7 masks it in ordinary snapshots."
  (unless (or buffer-read-only (bound-and-true-p read-passwd-mode))
    (cond
     ((minibufferp)
      (let ((start (condition-case nil (minibuffer-prompt-end) (error nil))))
        (and start (cons 'minibuffer start))))
     ((and (boundp 'agent-chat--input-start)
           (markerp agent-chat--input-start)
           (eq (marker-buffer agent-chat--input-start) (current-buffer)))
      (cons 'agent-chat (marker-position agent-chat--input-start)))
     ((derived-mode-p 'comint-mode)
      (let ((process (get-buffer-process (current-buffer))))
        (when (process-live-p process)
          (cons 'comint (marker-position (process-mark process)))))))))

(defun tt-mirror--input-region ()
  "Describe the editable prompt region at point in the current buffer.
The returned :point is relative to :start.  See `tt-mirror--input-start'."
  (let* ((found (tt-mirror--input-start))
         (kind (car found)) (start (cdr found))
         (end (point-max)) (position (point)))
    (when (and kind (integer-or-marker-p start)
               (<= (point-min) start position end)
               (not (tt-mirror--display-masked-p start end)))
      (let ((text (buffer-substring-no-properties start end)))
        (list :kind kind :prompt t :start start :end end
              :point (- position start) :text text
              :revision (secure-hash 'sha1 text))))))

(defun tt-mirror--window-input-region (window)
  "Return the prompt input descriptor at WINDOW's point, if eligible."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (goto-char (window-point window))
      (tt-mirror--input-region))))

(defun tt-mirror--projection-window (id frame)
  "Return the live projected window named ID if it belongs to FRAME."
  (let ((window (car (rassoc id tt-mirror--window-ids))))
    (when (and frame (window-live-p window) (eq (window-frame window) frame))
      window)))

(defun tt-mirror--line-window (id)
  "Resolve ID only when it names the shown frame's keyboard target."
  (when-let* ((frame (tt-mirror--shown-frame))
              (window (tt-mirror--projection-window id frame)))
    (and (eq window (frame-selected-window frame))
         (not (tt-mirror--command-input-p frame))
         window)))

(defun tt-mirror--line-end (reason)
  "End the current line grant for REASON and return non-nil when one existed."
  (when tt-mirror--line-grant
    (let ((grant tt-mirror--line-grant))
      (setq tt-mirror--line-ended
            (append (list :client (plist-get grant :client)
                          :id (plist-get grant :id) :reason reason)
                    ;; Bind the last applied OP, even if a host edit races
                    ;; the first snapshot on the replacement connection.
                    (when (eq reason 'owner-disconnected)
                      (list :revision
                            (secure-hash 'sha1 (futon4a-together-text
                                                (plist-get grant :doc))))))
            tt-mirror--line-grant nil)
      (set-marker (plist-get grant :start) nil)
      (set-marker (plist-get grant :end) nil)
      t)))

(defvar tt-mirror--line-dirty nil
  "Non-nil when the granted buffer changed since the grant was last checked.")

(defun tt-mirror--line-after-change (_beg _end _length)
  "Note an unowned change to the granted buffer; check it once the host settles.
Agent REPLs redraw their prompt and status around the input, and text
property repairs run the change hooks too, so a change near the region is not
by itself a competing edit.  `tt-mirror--line-reconcile' decides."
  (when (and tt-mirror--line-grant (not tt-mirror--line-applying)
             (eq (current-buffer) (plist-get tt-mirror--line-grant :buffer))
             (not tt-mirror--line-dirty))
    (setq tt-mirror--line-dirty t)
    (run-at-time 0 nil #'tt-mirror--line-check-live)))

(defun tt-mirror--line-reconcile ()
  "Keep the grant if its buffer's input text still equals the granted text.
A host edit that changed the input text itself ends the grant as `host-edit'.
Otherwise the grant's markers move to the input region as it now stands."
  (when tt-mirror--line-dirty
    (setq tt-mirror--line-dirty nil)
    (when-let* ((grant tt-mirror--line-grant)
                (buffer (plist-get grant :buffer)))
      (if (not (buffer-live-p buffer))
          (tt-mirror--line-end 'context-lost)
        (with-current-buffer buffer
          (let* ((start (cdr (tt-mirror--input-start)))
                 (end (point-max))
                 (granted (futon4a-together-text (plist-get grant :doc))))
            (if (and (integer-or-marker-p start) (<= (point-min) start end)
                     (equal (buffer-substring-no-properties start end) granted))
                (progn (set-marker (plist-get grant :start) start)
                       (set-marker (plist-get grant :end) end))
              (tt-mirror--line-end 'host-edit))))))))

(defun tt-mirror--line-seed-document (text)
  "Return a Together document seeded from TEXT with stable host ids."
  (unless (require 'futon4a-together nil t)
    (error "tt-mirror line mode needs futon4a-together on load-path"))
  (if (string-empty-p text) (futon4a-together-empty-document)
    (futon4a-together-from-runs
     `(((id . ("host" 1)) (text . ,text)
        (attrs . ((author . "host"))) (deleted . nil))))))

(defun tt-mirror--line-begin (client payload)
  "Grant CLIENT the input region described by PAYLOAD, or return nil."
  (let* ((window-id (plist-get payload :window))
         (revision (plist-get payload :revision))
         (window (and (stringp window-id) (tt-mirror--line-window window-id)))
         (region (and window (tt-mirror--window-input-region window))))
    (when (and tt-mirror-line-mode-enabled
               (equal client tt-mirror--keyboard-owner)
               (stringp revision) region
               (equal revision (plist-get region :revision)))
      (tt-mirror--line-end 'replaced)
      (let* ((buffer (window-buffer window))
             ;; The control filter need not run with WINDOW's buffer current.
             (start (set-marker (make-marker)
                                (plist-get region :start) buffer))
             (end (let ((marker (make-marker)))
                    (set-marker-insertion-type marker t)
                    (set-marker marker (plist-get region :end) buffer)))
             (id (secure-hash 'sha1
                              (format "%s:%s:%s:%s" client window-id revision
                                      (float-time)))))
        (setq tt-mirror--line-ended nil
              tt-mirror--line-grant
              (list :id id :client client :window-id window-id :buffer buffer
                    :start start :end end :wire nil
                    :doc (tt-mirror--line-seed-document
                          (plist-get region :text))))
        id))))

(defun tt-mirror--line-run-minibuffer-hooks (buffer)
  "Run BUFFER's own `post-command-hook' functions after a granted edit.
A grant edits the minibuffer from a process filter, where no command runs,
so Vertico and the like never saw the new input and did not filter until
TAB (Joe, 2027-01-01).  Only buffer-local functions run, each guarded, in
the minibuffer's window as an ordinary command would see it."
  (when (and (buffer-live-p buffer) (minibufferp buffer))
    (let ((window (seq-find (lambda (w) (eq (window-buffer w) buffer))
                            (list (active-minibuffer-window)
                                  (minibuffer-window)))))
      (with-current-buffer buffer
        (dolist (fn (buffer-local-value 'post-command-hook buffer))
          (unless (eq fn t)
            (condition-case err
                (if (window-live-p window)
                    (with-selected-window window (funcall fn))
                  (funcall fn))
              (error (message "tt-mirror: minibuffer hook %S failed: %s"
                              fn (error-message-string err))))))))))

(defun tt-mirror--line-apply (client payload)
  "Apply CLIENT's Together operation in PAYLOAD to its grant."
  (tt-mirror--line-check-live)
  (let ((grant tt-mirror--line-grant))
    (when (and grant (equal client (plist-get grant :client))
               (equal (plist-get payload :grant) (plist-get grant :id)))
      (let* ((old-doc (plist-get grant :doc))
             ;; A nil op is an ordered point update after local motion.
             (new-doc (if (plist-get payload :op)
                          (futon4a-together-apply-op
                           old-doc (plist-get payload :op))
                        old-doc))
             (text (futon4a-together-text new-doc))
             (point (plist-get payload :point))
             (buffer (plist-get grant :buffer))
             (start (plist-get grant :start))
             (end (plist-get grant :end))
             (window (tt-mirror--line-window (plist-get grant :window-id))))
        (unless (and (integerp point) (<= 0 point (length text)))
          (signal 'futon4a-together-error (list :invalid-point)))
        (when (and (buffer-live-p buffer) (marker-position start)
                   (marker-position end) window)
          (when (plist-get payload :op)
            (with-current-buffer buffer
              (let ((tt-mirror--line-applying t)
                    (inhibit-read-only t))
                (save-excursion
                  (replace-region-contents start end (lambda () text))
                  (set-marker end (+ (marker-position start) (length text)))))))
          (set-window-point window (+ (marker-position start) point))
          (when (plist-get payload :op)
            (tt-mirror--line-run-minibuffer-hooks buffer))
          ;; Together returns an immutable document.  Point-only operations
          ;; keep its identity and can reuse the same public grant.
          (unless (eq old-doc new-doc)
            (plist-put grant :doc new-doc)
            (plist-put grant :wire nil))
          t)))))

(defun tt-mirror--line-wire-grant (client)
  "Return CLIENT's public line grant, with no buffers or markers."
  (let ((grant tt-mirror--line-grant))
    (when (and grant (equal client (plist-get grant :client)))
      (or (plist-get grant :wire)
          (let ((wire (list :id (plist-get grant :id)
                            :window (plist-get grant :window-id)
                            :runs (futon4a-together-runs (plist-get grant :doc)))))
            (plist-put grant :wire wire)
            wire)))))

(defun tt-mirror--line-check-scope ()
  "End a grant whose owner, shown window, buffer or markers changed."
  (when tt-mirror--line-grant
    (let* ((grant tt-mirror--line-grant)
           (window (tt-mirror--line-window (plist-get grant :window-id))))
      (unless (and (equal (plist-get grant :client) tt-mirror--keyboard-owner)
                   window
                   (eq (window-buffer window) (plist-get grant :buffer))
                   (marker-position (plist-get grant :start))
                   (marker-position (plist-get grant :end)))
        (tt-mirror--line-end 'context-lost)))))

(defun tt-mirror--line-check-live ()
  "Check the grant's scope before reconciling edits in its buffer."
  (tt-mirror--line-check-scope)
  (tt-mirror--line-reconcile))

;; A live grant's own END wins over a reconcile still pending.  Every OP
;; before it was applied in order while the grant was live, so the client's
;; text is in the buffer and nothing is lost.  Before 2027-01-02 the END ran
;; the text check first: agent output arriving as RET was pressed could end
;; the grant as `host-edit', the END was refused, and the client kept the
;; line as lost (kill ring) although the host went on to send it.
(defun tt-mirror--line-client-end (client-id payload)
  "End the grant at CLIENT-ID's own request in PAYLOAD; non-nil when ended."
  (tt-mirror--line-check-scope)
  (when (and tt-mirror--line-grant
             (equal client-id (plist-get tt-mirror--line-grant :client))
             (equal (plist-get payload :grant)
                    (plist-get tt-mirror--line-grant :id)))
    (tt-mirror--line-end 'client-ended)))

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

(defun tt-mirror--command-input-p (frame)
  "Return t when FRAME's next key belongs to a command, not a local edit.
The transient map is terminal-local.  A control filter can run while
the desk terminal is selected, so read the mirrored terminal's binding."
  (let* ((window (frame-selected-window frame))
         (keys (and (eq frame (selected-frame)) (this-command-keys-vector)))
         (terminal-map
          (if (eq (frame-terminal frame) (frame-terminal))
              overriding-terminal-local-map
            (tt-mirror--minibuffer-stays
              (with-selected-frame frame overriding-terminal-local-map)))))
    (with-current-buffer (window-buffer window)
      (or (and terminal-map t)
          (and overriding-local-map t)
          (and prefix-arg t)
          (and (bound-and-true-p isearch-mode) t)
          ;; A timer may see the last *completed* command's keys.  Only
          ;; a prefix binding, e.g. C-x 8, means more keys are needed.
          (and (> (length keys) 0) (keymapp (key-binding keys)))))))

(defun tt-mirror-snapshot (frame)
  "Return a snapshot of FRAME as a plist."
  (tt-mirror--prune-protocol-ids frame)
  (tt-mirror--minibuffer-stays (tt-mirror--snapshot-1 frame)))

(defun tt-mirror--completion-face-spans (string)
  "Return printable face spans from STRING as (BEGIN END FACE)."
  (let ((pos 0) spans)
    (while (< pos (length string))
      (let* ((next (next-single-property-change pos 'face string
                                                 (length string)))
             (face (get-text-property pos 'face string)))
        (when face (push (list pos next face) spans))
        (setq pos next)))
    (nreverse spans)))

(defun tt-mirror--completion (frame mini mini-display)
  "Return structured completion state for FRAME's minibuffer MINI."
  (when (minibuffer-window-active-p mini)
    (with-current-buffer (window-buffer mini)
      (cond
       ((and (boundp 'vertico--input) vertico--input
             (boundp 'vertico--candidates) (fboundp 'vertico--affixate))
        (let* ((start (or (and (boundp 'vertico--scroll) vertico--scroll) 0))
               (count (if (boundp 'vertico-count) vertico-count 10))
               (raw (seq-take (nthcdr start vertico--candidates) count))
               (affixed (vertico--affixate
                         (mapcar (lambda (c)
                                   (if (fboundp 'vertico--hilit)
                                       (vertico--hilit c) c)) raw)))
               (group-fun (and (boundp 'vertico-group-format)
                               vertico-group-format
                               (fboundp 'vertico--metadata-get)
                               (vertico--metadata-get 'group-function)))
               groups candidates last-group)
          (cl-loop for item in affixed for offset from 0 do
                   (let* ((text (nth 0 item))
                          (prefix (nth 1 item))
                          (annotation (nth 2 item))
                          (group (and group-fun (funcall group-fun text nil)))
                          (shown (if group-fun
                                     (funcall group-fun text 'transform) text))
                          (faced (tt-mirror--faces-only shown frame)))
                     (when (and group (not (equal group last-group)))
                       (push (list :offset offset :title group) groups)
                       (setq last-group group))
                     (push (list :text (substring-no-properties shown)
                                 :prefix (and prefix (substring-no-properties prefix))
                                 :suffix nil
                                 :annotation (and annotation
                                                  (substring-no-properties annotation))
                                 :faces (tt-mirror--completion-face-spans faced))
                           candidates)))
          (list :ui 'vertico :total (or (symbol-value 'vertico--total)
                                        (length vertico--candidates))
                :index (or (symbol-value 'vertico--index) -1) :start start
                :candidates (nreverse candidates) :groups (nreverse groups))))
       ((> (window-height mini) 1)
        (let ((rows (cdr (split-string (car mini-display) "\n"))))
          (and rows (list :ui 'rows :rows rows))))))))

(defun tt-mirror--delete-nil-plist-member (key plist)
  "Return PLIST without KEY when its value is nil."
  (if (plist-get plist key)
      plist
    (cl-loop for (k v) on plist by #'cddr
             unless (eq k key) append (list k v))))

(defun tt-mirror--snapshot-1 (frame)
  "The body of `tt-mirror-snapshot'."
  (let* ((tt-mirror--resolved-face-cache (make-hash-table :test #'equal))
         (mini (minibuffer-window frame))
         (selected (frame-selected-window frame))
         (mini-display
          (tt-mirror--minibuffer-displayed mini (window-point mini)))
         (command-input (tt-mirror--command-input-p frame))
         (in-key-sequence (or command-input
                              (and (eq (selected-frame) frame)
                                   (> (length (this-command-keys-vector)) 0))))
         (windows (sort (window-list frame 'no-minibuf)
                        (lambda (a b)
                          (let ((ea (window-edges a)) (eb (window-edges b)))
                            (or (< (nth 1 ea) (nth 1 eb))
                                (and (= (nth 1 ea) (nth 1 eb))
                                     (< (nth 0 ea) (nth 0 eb)))))))))
    (tt-mirror--delete-nil-plist-member
     :completion
     (list :host-id tt-mirror--host-id
          :frame-id (tt-mirror--protocol-id frame 'tt-mirror--frame-ids "f")
          :frame-number (tt-mirror--owned-frame-number frame)
          :command-input command-input
          :default-face (tt-mirror--resolved-face 'default frame)
          :size (cons (frame-width frame) (frame-height frame))
          :tree (tt-mirror--window-tree-node (car (window-tree frame)))
          :selected-window-id
          (and (not (eq selected mini))
               (tt-mirror--protocol-id selected 'tt-mirror--window-ids "w"))
          :windows (mapcar (lambda (w)
                             (append (tt-mirror--window w)
                                     (list :selected (eq w selected)
                                           :input-region
                                           (and (eq w selected)
                                                (tt-mirror--window-input-region w)))))
                           windows)
          :minibuffer (car mini-display)
          :minibuffer-window-id
          (and (eq selected mini)
               (tt-mirror--protocol-id mini 'tt-mirror--window-ids "w"))
          :minibuffer-buffer-id
          (and (eq selected mini)
               (tt-mirror--protocol-id (window-buffer mini)
                                       'tt-mirror--buffer-ids "b"))
          :completion (tt-mirror--completion frame mini mini-display)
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
                              (eq (key-binding "a") 'self-insert-command)))))))

(defun tt-mirror--position-mark-valid-p (payload)
  "Check both ends of a mark change before moving point or mark."
  (let ((mark (plist-get payload :mark))
        (active (plist-get payload :mark-active)))
    (and (plist-member payload :from-mark)
         (plist-member payload :from-mark-active)
         (plist-member payload :mark)
         (plist-member payload :mark-active)
         (equal (plist-get payload :from-mark) (mark t))
         (eq (plist-get payload :from-mark-active) (and mark-active t))
         (memq active '(nil t))
         (if mark
             (and (integerp mark) (<= (point-min) mark (point-max)))
           (and (not active) (not (mark t)))))))

(defun tt-mirror--position-apply (client payload)
  "Move the selected window only if CLIENT's entire source pin still holds."
  (when-let* ((frame (tt-mirror--shown-frame))
              ((stringp (plist-get payload :window)))
              (window (tt-mirror--line-window (plist-get payload :window)))
              (point (plist-get payload :point)))
    (with-current-buffer (window-buffer window)
      (let* ((mapped (tt-mirror--position-map payload))
             (payload (or mapped payload))
             (point (plist-get payload :point))
             (region (or (plist-member payload :mark)
                        (plist-member payload :mark-active)
                        (plist-member payload :from-mark)
                        (plist-member payload :from-mark-active))))
        (when (and (stringp client) (equal client tt-mirror--keyboard-owner)
                 (not tt-mirror--line-grant)
                 (not (minibufferp))
                 (not (minibuffer-window-active-p (minibuffer-window frame)))
                 (stringp (plist-get payload :host-id))
                 (stringp (plist-get payload :frame-id))
                 (stringp (plist-get payload :buffer-id))
                 (equal (plist-get payload :host-id) tt-mirror--host-id)
                 (equal (plist-get payload :frame-id) (cdr (assq frame tt-mirror--frame-ids)))
                 (equal (plist-get payload :buffer-id) (cdr (assq (current-buffer) tt-mirror--buffer-ids)))
                 mapped
                 (equal (plist-get payload :from) (window-point window))
                 (integerp point) (<= (point-min) point (point-max))
                 (or (not region) (tt-mirror--position-mark-valid-p payload)))
          (set-window-point window point)
          (when region
            (let ((mark (plist-get payload :mark))
                  (active (plist-get payload :mark-active)))
              (when (and mark (not (equal mark (mark t))))
                (push-mark mark t active))
              (cond ((and active (not mark-active)) (activate-mark))
                    ((and (not active) mark-active) (deactivate-mark t)))))
          t)))))

(defun tt-mirror--client-snapshot (proc snapshot)
  "Return SNAPSHOT with PROC's executed key number."
  (let* ((client (process-get proc 'tt-mirror-client-id))
         (grant (tt-mirror--line-wire-grant client))
         (ended (and tt-mirror--line-ended
                     (equal client (plist-get tt-mirror--line-ended :client))
                     (let ((notice (copy-sequence tt-mirror--line-ended)))
                       (cl-remf notice :client)
                       notice))))
    (append snapshot
            (when-let* (((eq proc tt-mirror--clip-client))
                        (text (process-get proc 'tt-mirror-clip-pending)))
              (list :clip text))
            (list :acked (or (process-get proc 'tt-mirror-key-acked) 0)
                  :clip-supported (tt-mirror--clip-supported-p proc)
                  :position-supported (and (processp tt-mirror--phoneclient)
                                           (process-get tt-mirror--phoneclient
                                                        'tt-mirror-position-supported))
                  :position-region-supported t
                  :position-result (and (eq snapshot tt-mirror--last)
                                        (cdr (assoc client tt-mirror--last-position-results)))
                  :resume-line-grant (and (> tt-mirror-reconnect-lease 0)
                                          (process-get proc 'tt-mirror-resume-line))
                  :line-grant grant :line-grant-ended ended))))

(defun tt-mirror--row-edits (old new shift)
  "Return indexed edits after mapping new row I to old row I + SHIFT."
  (cl-loop for row across new for i from 0
           for source = (+ i shift)
           unless (and (<= 0 source) (< source (length old))
                       (equal-including-properties (aref old source) row))
           collect (list i row)))

(define-hash-table-test 'tt-mirror--row-equal
  #'equal-including-properties #'sxhash-equal-including-properties)

(defun tt-mirror--row-shift-candidate (old rows)
  "Return the nonzero shift that maps the most ROWS onto OLD, or nil.
One pass over each side: old rows are indexed by content (with faces), and
every new row votes for the shifts that would reuse an identical old row."
  (let ((index (make-hash-table :test 'tt-mirror--row-equal))
        (votes (make-hash-table :test 'eql))
        best (best-votes 0))
    (cl-loop for row across old for j from 0
             do (push j (gethash row index)))
    (cl-loop for row across rows for i from 0
             do (dolist (j (gethash row index))
                  (let ((shift (- j i)))
                    (unless (zerop shift)
                      (puthash shift (1+ (gethash shift votes 0)) votes)))))
    (maphash (lambda (shift count)
               (when (or (> count best-votes)
                         (and (= count best-votes) best
                              (< (abs shift) (abs best))))
                 (setq best shift best-votes count)))
             votes)
    best))

(defun tt-mirror--row-delta (old new shift-capable)
  "Encode OLD and NEW rows, considering scroll shifts when SHIFT-CAPABLE.
An index patch of at most one row (typing) is used as is.  Otherwise the
shift most rows agree on is tried, and used when it carries fewer rows
than the index patch.  Cost is linear in the rows: on a 65-row window the
earlier all-shifts search took about 9 ms per changed window, compiled."
  (let* ((old (vconcat old))
         (rows (vconcat new))
         (edits (tt-mirror--row-edits old rows 0))
         (patch (cons :patch edits)))
    (if (or (not shift-capable) (<= (length edits) 1))
        patch
      (let ((shift (tt-mirror--row-shift-candidate old rows)))
        (if (not shift)
            patch
          ;; Compare by rows carried, not printed bytes: printing a whole
          ;; window's rows to measure them cost more than the search.  The
          ;; caller still sends the full picture when it is smaller.
          (let* ((moved (tt-mirror--row-edits old rows shift))
                 (best (if (< (length moved) (length edits))
                           (cons :shift (cons shift moved))
                         patch)))
            ;; When most rows travel anyway, plain rows may be smaller than
            ;; the indices; only then is printing them worth its cost.
            (if (and (>= (* 2 (min (length moved) (length edits))) (length rows))
                     (< (tt-mirror--wire-size new) (tt-mirror--wire-size best)))
                new
              best)))))))

(defun tt-mirror--wire-size (message)
  "Return the byte size of MESSAGE as printed for a picture."
  (let ((print-escape-newlines t) (print-escape-control-characters t)
        (print-length nil) (print-level nil))
    (string-bytes (prin1-to-string message))))

(defun tt-mirror--plist-delta (old new &optional rows shift-capable)
  "Return changed properties from plist OLD to NEW.
When ROWS is non-nil, encode a same-length :rows change as a patch.
SHIFT-CAPABLE permits a scroll shift before the patch."
  (let (changes tail)
    ;; A selection change removes the map from the previously selected leaf.
    ;; The delta otherwise visits only keys still present in NEW.
    (when (and rows (plist-get old :positions) (not (plist-get new :positions)))
      (setq changes (list :start nil :point nil :mark nil :mark-active nil
                          :mark-keys nil :bounds nil :tick nil :positions nil
                          :row-ends nil :words nil)))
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
                                  (tt-mirror--row-delta before value shift-capable)
                                value)))))))
    changes))

(defun tt-mirror--snapshot-delta (old new &optional shift-capable)
  "Return a row-oriented delta which changes full snapshot OLD into NEW.
Emit row shifts only when SHIFT-CAPABLE is non-nil."
  (let ((old-windows (plist-get old :windows))
        (new-windows (plist-get new :windows))
        window-changes)
    (if (/= (length old-windows) (length new-windows))
        (list :changes (tt-mirror--plist-delta old new) :windows nil)
      (cl-loop for a in old-windows for b in new-windows for i from 0
               for change = (tt-mirror--plist-delta a b t shift-capable)
               when change do (push (cons i change) window-changes))
      (list :changes (tt-mirror--plist-delta
                      (let ((copy (copy-sequence old)))
                        (plist-put copy :windows nil))
                      (let ((copy (copy-sequence new)))
                        (plist-put copy :windows nil)))
            :windows (nreverse window-changes)))))

(defun tt-mirror--same-topology-p (old new)
  "Return non-nil when OLD and NEW have the same stable window topology."
  (and (equal (plist-get old :frame-id) (plist-get new :frame-id))
       (equal (plist-get old :tree) (plist-get new :tree))
       (equal (mapcar (lambda (window) (plist-get window :id))
                      (plist-get old :windows))
              (mapcar (lambda (window) (plist-get window :id))
                      (plist-get new :windows)))))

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

(defun tt-mirror--send (proc snapshot)
  "Send SNAPSHOT to PROC as its single outstanding numbered message."
  (let ((clip (plist-get snapshot :clip))
        (print-escape-newlines t)
        (print-escape-control-characters t)
        (print-length nil)
        (print-level nil)
        (seq (1+ (or (process-get proc 'tt-mirror-next-seq) 0))))
    ;; A clip is a one-shot delivery, not picture state. Keep it out of
    ;; both delta bases and restorable pictures, even on a full resync.
    (when clip
      (cl-remf snapshot :clip)
      (process-put proc 'tt-mirror-clip-pending nil))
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
           (shift-capable (process-get proc 'tt-mirror-row-shift))
           (delta (and base base-seq
                       (tt-mirror--same-topology-p base snapshot)
                       (tt-mirror--snapshot-delta base snapshot shift-capable)))
           (delta-message (and delta (append (list :seq seq :base base-seq :delta t)
                                             delta)))
           (message (if (and delta-message
                             (if shift-capable
                                 (< (tt-mirror--wire-size delta-message)
                                    (tt-mirror--wire-size full))
                               (< (length (prin1-to-string delta-message))
                                  (length (prin1-to-string full)))))
                        delta-message full))
           (wire (concat (prin1-to-string
                          (if clip
                              (append message (list :clip clip :clip-after
                                                    (process-get proc 'tt-mirror-clip-number)))
                            message))
                         "\n")))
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

(defun tt-mirror--capture-shown-frame ()
  "Capture and remember the current picture, or nil without a live frame."
  (tt-mirror--line-check-live)
  (when-let* ((frame (tt-mirror--shown-frame)))
    (let* ((tt-mirror--collect-rows t)
           (tt-mirror--new-rows nil)
           (snap (tt-mirror-snapshot frame)))
      ;; The picture can compare equal across grant changes, including edits
      ;; that leave the same visible text.  Pin the wire object on every
      ;; capture, outside the recorded picture and the wire protocol.
      (setq tt-mirror--row-cache tt-mirror--new-rows
            tt-mirror--last-line-state
            (or (tt-mirror--line-wire-grant (plist-get tt-mirror--line-grant :client))
                tt-mirror--line-ended))
      (unless (equal-including-properties snap tt-mirror--last)
        (setq tt-mirror--seq (1+ tt-mirror--seq))
        (tt-mirror--record-snapshot snap))
      ;; A refusal may leave the pixels identical. Pin even that new capture
      ;; separately so an older snapshot cannot acquire its result.
      (setq tt-mirror--last snap
            tt-mirror--last-position-results tt-mirror--position-results)
      snap)))

(defun tt-mirror--offer-cached-frame (proc)
  "Offer PROC the cached picture only with its original grant and no new ack.
The next tick captures a fresh picture after reading the ack file."
  (when-let* ((frame (tt-mirror--shown-frame))
              (id (cdr (assq frame tt-mirror--frame-ids))))
    (when (and (eq tt-mirror--last-position-results tt-mirror--position-results)
               (equal id (plist-get tt-mirror--last :frame-id))
               (or (not (processp proc))
                   (<= (or (process-get proc 'tt-mirror-key-acked) 0)
                       (or (plist-get (process-get proc 'tt-mirror-acked-snapshot)
                                      :acked) 0))))
      (tt-mirror--line-check-live)
      ;; A LINE can arrive after capture but before :got, even before
      ;; phoneclient publishes its acknowledgement.  Wait for the next
      ;; capture rather than combining the old picture with live runs.
      (when (eq tt-mirror--last-line-state
                (if tt-mirror--line-grant
                    (or (plist-get tt-mirror--line-grant :wire)
                        tt-mirror--line-grant)
                  tt-mirror--line-ended))
        (tt-mirror--offer proc tt-mirror--last)))))

(defun tt-mirror--tick-1 ()
  "Offer the latest snapshot to clients and enforce client liveness."
  (when tt-mirror--clients
    ;; A fast command can reach post-command-hook before phoneclient publishes
    ;; its completed write.  Close that race under the complete-input guard.
    (tt-mirror--refresh-pending-acks)
    ;; The same race exists when no further input was pending at the end of
    ;; the command: the hook read the file before phoneclient wrote the new
    ;; number, and nothing read it again until the next command, so the last
    ;; key stayed unacknowledged and the phone withheld line editing
    ;; (measured 2027-01-01).  Read it on every tick once input is drained.
    (unless (let ((inhibit-quit t)) (input-pending-p))
      (tt-mirror--refresh-client-acks))
    (let ((snap (tt-mirror--capture-shown-frame))
          (now (float-time)))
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
          (let ((client-snap (and snap (tt-mirror--client-snapshot c snap))))
            (cond
             ((and client-snap (not (equal-including-properties
                                     client-snap (process-get c 'tt-mirror-last-snapshot))))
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
  ;; `input-pending-p' reads the tty.  A C-g read there sets `quit-flag', and
  ;; a quit signalled inside `post-command-hook' is caught by the hook runner:
  ;; the C-g is lost and this function is removed from the hook.  With quit
  ;; inhibited the flag survives until the command loop handles it.
  (when (and tt-mirror--clients
             (or (tt-mirror--mirror-frame-p (selected-frame))
                 (tt-mirror--mirror-frame-p last-event-frame)))
    ;; A grant must not survive a completed switch followed by a return
    ;; before the snapshot timer fires.  Reconcile buffer edits in the timer,
    ;; not in the command hook.
    (tt-mirror--line-check-scope)
    ;; This hook runs only after a complete command, never while Emacs is
    ;; waiting for the rest of a prefix key sequence.
    ;; If several messages were written before the command loop caught up,
    ;; do not acknowledge their highest number after only the first command.
    (let ((inhibit-quit t))
      (if (input-pending-p)
          (setq tt-mirror--ack-refresh-pending t)
        (setq tt-mirror--ack-refresh-pending nil)
        (tt-mirror--refresh-client-acks)))
    (when (and (timerp tt-mirror--timer) (not tt-mirror--tick-soon))
      (setq tt-mirror--tick-soon
            (run-at-time 0.005 nil
                         (lambda ()
                           (setq tt-mirror--tick-soon nil)
                           (tt-mirror--tick)))))))

(defun tt-mirror--refresh-pending-acks ()
  "Refresh delayed mirror acknowledgements once command input is drained.
`post-command-hook' does not run for an incomplete prefix.  Therefore this
flag records a completed command that observed more queued input, instead of
trying to infer prefix state later from `this-command-keys-vector', which
continues to describe the last completed command in a timer."
  (when (and tt-mirror--ack-refresh-pending
             (not (input-pending-p)))
    (setq tt-mirror--ack-refresh-pending nil)
    (tt-mirror--refresh-client-acks)
    t))

(defun tt-mirror--owner-disconnected ()
  "Release the keyboard and any retained grant after a disconnect."
  (tt-mirror--cancel-reconnect-lease)
  (tt-mirror--line-end 'owner-disconnected)
  (setq tt-mirror--keyboard-owner nil)
  (message "tt-mirror: keyboard owner disconnected; grant a viewer explicitly"))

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
    (when (eq proc tt-mirror--clip-client)
      (tt-mirror--clip-detach))
    (let ((timer (process-get proc 'tt-mirror-hello-timer)))
      (when (timerp timer) (cancel-timer timer)))
    (let ((id (process-get proc 'tt-mirror-client-id)))
      (when (and id (equal id tt-mirror--keyboard-owner)
                 (not (seq-some
                       (lambda (client)
                         (and (process-live-p client)
                              (equal id (process-get client 'tt-mirror-client-id))))
                       tt-mirror--clients)))
        (if (and tt-mirror--line-grant (process-get proc 'tt-mirror-resume-line)
                 (> tt-mirror-reconnect-lease 0))
            (progn
              (tt-mirror--cancel-reconnect-lease)
              (setq tt-mirror--reconnect-timer
                    (run-at-time tt-mirror-reconnect-lease nil
                                 #'tt-mirror--owner-disconnected)))
          (tt-mirror--owner-disconnected))))
    (setq tt-mirror--clients (delq proc tt-mirror--clients)
          tt-mirror--position-results
          (seq-remove (lambda (entry)
                        (equal (car entry) (process-get proc 'tt-mirror-client-id)))
                      tt-mirror--position-results))))

(defun tt-mirror--suspend (original &rest args)
  "Refuse to suspend the mirror frame; otherwise call ORIGINAL with ARGS."
  (if (tt-mirror--mirror-frame-p (selected-frame))
      (message "C-z: the mirror frame cannot be suspended")
    (apply original args)))

(defun tt-mirror--suspend-tty (original &optional tty)
  "Do not let ORIGINAL suspend the owned terminal named by TTY."
  (let ((target (or tty (selected-frame))))
    (if (if tt-mirror--owned-terminal
            (eq tt-mirror--owned-terminal
                (if (frame-live-p target) (frame-terminal target) target))
          (tt-mirror--mirror-frame-p (selected-frame)))
        (message "C-z: the mirror tty cannot be suspended")
      (funcall original tty))))

(defvar tt-mirror-browse-url-max-length 8192
  "Largest URL the host will hand to a mirror terminal.")

(defun tt-mirror--browse-url (original url &rest args)
  "Hand URL from the mirror frame to terminals; otherwise call ORIGINAL.
ARGS are the ordinary optional arguments to `browse-url'."
  (if (not (tt-mirror--mirror-frame-p last-event-frame))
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
        tt-mirror--last-line-state nil
        tt-mirror--ack-refresh-pending nil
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
  (advice-add 'suspend-frame :around #'tt-mirror--suspend)
  (advice-add 'browse-url :around #'tt-mirror--browse-url)
  (when (fboundp 'suspend-tty)
    (advice-add 'suspend-tty :around #'tt-mirror--suspend-tty))
  (add-hook 'delete-frame-functions #'tt-mirror--mirror-frame-deleted)
  (add-hook 'post-command-hook #'tt-mirror--after-command)
  (add-hook 'after-change-functions #'tt-mirror--line-after-change)
  (setq tt-mirror-host-mode t)
  tt-mirror--server)

(define-minor-mode tt-mirror-host-mode
  "Globally own the host mirror and its resources.
Disabling the mode removes hooks and advice, detaches viewers, and closes
an owned terminal (or deletes the pinned frame when serving directly)."
  :global t :lighter nil
  (unless tt-mirror-host-mode (tt-mirror-stop)))

(defun tt-mirror--owned-frame-p (frame)
  "Whether FRAME is live on the private phoneclient tty."
  (and tt-mirror--owned-terminal (frame-live-p frame)
       (eq (frame-terminal frame) tt-mirror--owned-terminal)))

(defun tt-mirror--owned-top-frame ()
  "Return the frame visible on the owned tty, independent of desk focus."
  (when (and tt-mirror--owned-terminal
             (terminal-live-p tt-mirror--owned-terminal))
    (tty-top-frame tt-mirror--owned-terminal)))

(defun tt-mirror--shown-frame ()
  "Return the frame to publish and target, or nil if there is none."
  (if tt-mirror--owned-terminal
      (tt-mirror--owned-top-frame)
    (and (frame-live-p tt-mirror--frame) tt-mirror--frame)))

(defun tt-mirror--mirror-frame-p (frame)
  "Whether FRAME is an input origin for this mirror."
  (if tt-mirror--owned-terminal
      (tt-mirror--owned-frame-p frame)
    (and (frame-live-p frame) (eq frame tt-mirror--frame))))

(defun tt-mirror--owned-frame-layout (frame)
  "Register a newly created owned FRAME and give it the full tty height."
  (when (tt-mirror--owned-frame-p frame)
    (setq tt-mirror--owned-frames (append tt-mirror--owned-frames (list frame)))
    (set-frame-parameter frame 'menu-bar-lines 0)))

(defun tt-mirror--owned-frame-number (frame)
  "Return FRAME's current one-based position on the owned tty, or nil."
  (when-let* ((index (cl-position frame tt-mirror--owned-frames)))
    (1+ index)))

(defconst tt-mirror--frame-key-events
  [tt-mirror-frame-1 tt-mirror-frame-2 tt-mirror-frame-3
   tt-mirror-frame-4 tt-mirror-frame-5 tt-mirror-frame-6
   tt-mirror-frame-7 tt-mirror-frame-8 tt-mirror-frame-9]
  "Decoded events private to the owned tty.")

(defun tt-mirror--select-owned-frame (number)
  "Select owned tty frame NUMBER, filling missing positions as needed."
  (unless (tt-mirror--owned-frame-p (selected-frame))
    (user-error "tt-mirror: frame shortcuts belong to the phone tty"))
  (let* ((source (tt-mirror--owned-top-frame))
         (window (frame-selected-window source))
         (buffer (window-buffer (if (window-minibuffer-p window)
                                    (frame-first-window source)
                                  window))))
    (dotimes (_ (max 0 (- number (length tt-mirror--owned-frames))))
      (let ((created (make-frame-command)))
        (set-window-buffer (frame-selected-window created) buffer)))
    (let ((target (nth (1- number) tt-mirror--owned-frames)))
      (unless (tt-mirror--owned-frame-p target)
        (error "tt-mirror: frame %d was not registered on the owned tty" number))
      (select-frame target))))

(defun tt-mirror--dispatch-frame-key ()
  "Run a decoded private frame key from the owned tty command loop."
  (interactive)
  (when-let* ((index (cl-position last-command-event tt-mirror--frame-key-events)))
    (tt-mirror--select-owned-frame (1+ index))))

;; Ordinary desk keyboards cannot produce these symbols.  The decoder is
;; installed only on the private tty, and dispatch also checks ownership.
(dotimes (index (length tt-mirror--frame-key-events))
  (global-set-key (vector (aref tt-mirror--frame-key-events index))
                  #'tt-mirror--dispatch-frame-key))

(defun tt-mirror--install-frame-key-decoder (frame)
  "Decode private frame keys only on the terminal of FRAME."
  (with-selected-frame frame
    ;; input-decode-map has a terminal-local value.  Copy that map so no
    ;; shared parent object or desk keymap is modified.
    (setq input-decode-map (copy-keymap input-decode-map))
    (dotimes (index (length tt-mirror--frame-key-events))
      (define-key input-decode-map (tt-mirror-frame-key-bytes (1+ index))
                  (vector (aref tt-mirror--frame-key-events index))))))

(defun tt-mirror--mirror-frame-deleted (frame)
  "Detach before FRAME's client exits, but keep a tty with sibling frames.
On an unowned terminal only deletion of the pinned frame matters."
  (unless tt-mirror--phoneclient-stopping
    (let ((pinned (eq frame tt-mirror--frame)))
      (when pinned (setq tt-mirror--frame nil))
      (cond
       ((tt-mirror--owned-frame-p frame)
        (setq tt-mirror--owned-frames (delq frame tt-mirror--owned-frames))
        ;; This hook runs before FRAME is removed from the display list.
        (unless (remq frame (frames-on-display-list tt-mirror--owned-terminal))
          (tt-mirror--stop t)))
       (pinned (tt-mirror--stop))))))

(defun tt-mirror--stop-serving ()
  "Stop the snapshot service and detach all terminals."
  (tt-mirror-record-stop)
  (when tt-mirror--timer (cancel-timer tt-mirror--timer))
  (advice-remove 'suspend-frame #'tt-mirror--suspend)
  (advice-remove 'browse-url #'tt-mirror--browse-url)
  (when (fboundp 'suspend-tty)
    (advice-remove 'suspend-tty #'tt-mirror--suspend-tty))
  (remove-hook 'delete-frame-functions #'tt-mirror--mirror-frame-deleted)
  (remove-hook 'post-command-hook #'tt-mirror--after-command)
  (remove-hook 'after-change-functions #'tt-mirror--line-after-change)
  (tt-mirror--clip-detach)
  (tt-mirror--cancel-reconnect-lease)
  (tt-mirror--line-end 'host-stopped)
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
        tt-mirror--row-cache nil
        tt-mirror--last-line-state nil
        tt-mirror--position-results nil tt-mirror--last-position-results nil
        tt-mirror--token nil tt-mirror--token-file nil
        tt-mirror--ack-refresh-pending nil
        tt-mirror--keyboard-owner nil tt-mirror--keyboard-requests nil
        tt-mirror--line-ended nil))

(defun tt-mirror-stop ()
  "Stop serving and stop an owned `phoneclient', if any."
  (interactive)
  (tt-mirror--stop))

(defun tt-mirror--stop (&optional terminal-closing)
  "Release mirror resources; TERMINAL-CLOSING means Emacs is deleting it."
  (tt-mirror--stop-serving)
  (tt-mirror--stop-agency-bridge)
  (tt-mirror--stop-phoneclient terminal-closing)
  (setq tt-mirror-host-mode nil))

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

(defconst tt-mirror--agency-bridge-program
  (expand-file-name "tt-mirror-agency"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The packaged stdlib-only Agency stream bridge.")

(defvar tt-mirror--phoneclient-control nil "Its Unix control connection.")
(defvar tt-mirror--phoneclient-socket nil "Its Unix control socket path.")
(defvar tt-mirror--phoneclient-input-socket nil "Its authenticated input socket.")
(defvar tt-mirror--phoneclient-slave nil "Slave tty published at startup.")
(defvar tt-mirror--phoneclient-ready nil "Non-nil after it loads the host token.")
(defvar tt-mirror--phoneclient-starting nil)
(defvar tt-mirror--pty nil
  "Compatibility alias for `tt-mirror--phoneclient'.")

(defun tt-mirror--voxterm-prefer-mirror (window)
  "Prefer the attached mirror's window on WINDOW's buffer, if there is one.
Voxterm's ghost preview is scoped to its target window.  When the desk
and phone show the same REPL, use the mirrored window so its snapshot
includes the preview.  Do not change the target buffer."
  (let ((frame (tt-mirror--shown-frame)))
    (or (and (window-live-p window)
             frame
             (process-live-p tt-mirror--phoneclient)
             (not (eq (window-frame window) frame))
             (get-buffer-window (window-buffer window) frame))
        window)))

(with-eval-after-load 'voxterm
  ;; Detach clears the frame/helper, so the named advice becomes a no-op.
  (advice-add 'voxterm--target-window :filter-return #'tt-mirror--voxterm-prefer-mirror))

(defun tt-mirror--agency-bridge-filter (proc string)
  "Notice readiness lines from host Agency bridge PROC."
  (let ((text (concat (or (process-get proc 'partial) "") string)))
    (while (string-match "\\`\\([^\n]+\\)\n" text)
      (when (equal (match-string 1 text) "READY")
        (process-put proc 'ready t))
      (setq text (substring text (match-end 0))))
    (process-put proc 'partial text)))

(defun tt-mirror--agency-bridge-sentinel (proc event)
  "Stop mirroring when owned Agency bridge PROC exits unexpectedly."
  (when (and (eq proc tt-mirror--agency-bridge)
             (not (process-live-p proc))
             (not tt-mirror--phoneclient-starting)
             (not tt-mirror--phoneclient-stopping))
    (message "tt-mirror: Agency bridge exited (%s); stopped mirroring"
             (string-trim event))
    (setq tt-mirror--agency-bridge nil)
    (tt-mirror-stop)))

(defun tt-mirror--stop-agency-bridge ()
  "Stop exactly the owned host Agency bridge, if any."
  (let ((proc tt-mirror--agency-bridge))
    (setq tt-mirror--agency-bridge nil)
    (when (process-live-p proc)
      (set-process-sentinel proc #'ignore)
      (ignore-errors (process-send-eof proc))
      (let ((until (+ (float-time) 1.0)))
        (while (and (process-live-p proc) (< (float-time) until))
          (accept-process-output proc 0.05)))
      (when (process-live-p proc) (ignore-errors (delete-process proc))))))

(defun tt-mirror--start-agency-bridge (port token-file input-socket)
  "Start and await the host Agency bridge for PORT."
  (unless (file-executable-p tt-mirror--agency-bridge-program)
    (error "not executable: %s" tt-mirror--agency-bridge-program))
  (let ((proc (make-process
               :name "tt-mirror-agency-host"
               :command (list tt-mirror--agency-bridge-program "host"
                              "--url" tt-mirror-agency-url
                              "--room" (funcall tt-mirror-agency-room-function port)
                              "--token-file" token-file
                              "--snapshot-port" (number-to-string port)
                              "--input-socket" input-socket)
               :connection-type 'pipe :coding 'utf-8 :noquery t
               :stderr (get-buffer-create "*tt-agency-host*")
               :filter #'tt-mirror--agency-bridge-filter
               :sentinel #'tt-mirror--agency-bridge-sentinel)))
    (setq tt-mirror--agency-bridge proc)
    (let ((until (+ (float-time) 7.0)))
      (while (and (process-live-p proc) (not (process-get proc 'ready))
                  (< (float-time) until))
        (accept-process-output proc 0.05)))
    (unless (and (process-live-p proc) (process-get proc 'ready))
      (error "Agency bridge did not become ready"))
    proc))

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
            (cond ((equal line "CLIP")
                   (process-put proc 'tt-mirror-clip-supported t))
                  ((equal line "POSITION")
                   (process-put proc 'tt-mirror-position-supported t))
                  ((equal line "READY") (setq tt-mirror--phoneclient-ready t)))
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

;; Emacs discards typeahead when a quit reaches the command loop, so a key
;; written to the tty right behind C-g is lost.  phoneclient therefore holds
;; later input after each C-g until one QUITDONE arrives.  It is sent from
;; `post-command-hook', which runs after `command-error-function' has done the
;; discarding, and also after a C-g which ended as an ordinary command (for
;; example the first C-g in a failing isearch).  Nothing is typed into Emacs.
(defun tt-mirror--note-quit-error (data &rest _)
  "Remember that the command loop reported the quit in DATA."
  (when (memq (car-safe data) '(quit minibuffer-quit))
    (setq tt-mirror--quit-reported t)))

(defun tt-mirror--report-quit-done ()
  "Tell phoneclient that a command involving C-g has finished."
  (let ((inhibit-quit t))               ; a quit here would unhook this function
    (when (or tt-mirror--quit-reported
              (memq ?\C-g (append (this-command-keys-vector) nil)))
      (setq tt-mirror--quit-reported nil)
      (when (process-live-p tt-mirror--phoneclient-control)
        (process-send-string tt-mirror--phoneclient-control "QUITDONE\n")))))

(defun tt-mirror--phoneclient-control-filter (proc string)
  "Apply ordered selection and synchronization records from phoneclient PROC."
  (let ((buffer (concat (or (process-get proc 'tt-mirror-partial) "") string)))
    (while (string-match "\n" buffer)
      (let* ((line (substring buffer 0 (match-beginning 0)))
             (parts (split-string line " " t)))
        (setq buffer (substring buffer (match-end 0)))
        (cond
         ((and (= (length parts) 5) (equal (car parts) "LINE")
               (string-match-p "\\`[[:xdigit:]]\\{32\\}\\'" (nth 1 parts))
               (string-match-p "\\`[1-9][0-9]*\\'" (nth 2 parts))
               (member (nth 3 parts) '("BEGIN" "OP" "END" "POSITION" "CLIP"))
               (<= (length (nth 4 parts)) 131072)
               (zerop (% (length (nth 4 parts)) 2))
               (string-match-p "\\`[[:xdigit:]]+\\'" (nth 4 parts)))
          (let* ((client-id (downcase (nth 1 parts)))
                 (number (string-to-number (nth 2 parts)))
                 (kind (nth 3 parts))
                 (decoded (decode-coding-string
                           (apply #'unibyte-string
                                  (cl-loop for i from 0
                                           below (length (nth 4 parts)) by 2
                                           collect (string-to-number
                                                    (substring (nth 4 parts)
                                                               i (+ i 2)) 16)))
                           'utf-8-unix))
                 (read-result (unless (equal kind "CLIP")
                                (let ((read-circle nil))
                                  (condition-case nil
                                      (read-from-string decoded)
                                    (error nil)))))
                 (payload (and read-result
                               (= (cdr read-result) (length decoded))
                               (car read-result)))
                 (status
                  (condition-case nil
                      (cond
                       ((equal kind "CLIP")
                        (if (tt-mirror--clip-apply client-id number decoded)
                            "APPLIED" "REFUSED"))
                       ((not (listp payload)) "REFUSED")
                       ((equal kind "POSITION")
                        (if (tt-mirror--position-apply client-id payload)
                            "APPLIED" "REFUSED"))
                       ((equal kind "BEGIN")
                        (if (tt-mirror--line-begin client-id payload)
                            "GRANTED" "REFUSED"))
                       ((equal kind "OP")
                        (if (tt-mirror--line-apply client-id payload)
                            "APPLIED" "REFUSED"))
                       ((tt-mirror--line-client-end client-id payload)
                        "ENDED")
                       (t "REFUSED"))
                    (error "REFUSED"))))
            (when (equal kind "POSITION")
              (setq tt-mirror--position-results
                    (cons (cons client-id
                                (list :number number :status
                                      (if (equal status "APPLIED") 'applied 'refused)))
                          (seq-remove (lambda (entry) (equal (car entry) client-id))
                                      tt-mirror--position-results))))
            ;; Refusal is ordered and acknowledged too: a malformed/stale
            ;; operation cannot swallow the ordinary keys behind it.
            (process-send-string proc
                                 (format "LINEDONE %s %d %s\n"
                                         client-id number status))))
         ((and (= (length parts) 4) (equal (car parts) "SELECT")
                   (string-match-p "\\`[[:xdigit:]]\\{32\\}\\'" (nth 1 parts))
                   (string-match-p "\\`[1-9][0-9]*\\'" (nth 2 parts))
                   (string-match-p "\\`\\(?:[[:xdigit:]]\\{2\\}\\)+\\'"
                                   (nth 3 parts)))
          (let* ((client-id (downcase (nth 1 parts)))
                 (number (string-to-number (nth 2 parts)))
                 (window-id (decode-coding-string
                             (apply #'unibyte-string
                                    (cl-loop for i from 0
                                             below (length (nth 3 parts)) by 2
                                             collect (string-to-number
                                                      (substring (nth 3 parts)
                                                                 i (+ i 2))
                                                      16)))
                             'utf-8)))
            (when (equal client-id tt-mirror--keyboard-owner)
              (tt-mirror--select-projection-window window-id))
            ;; A vanished window is an ordered no-op.  Acknowledging it lets
            ;; later keys proceed instead of being swallowed behind it.
            (process-send-string proc
                                 (format "SELECTED %s %d\n"
                                         client-id number)))))))
    (process-put proc 'tt-mirror-partial buffer)))

(defun tt-mirror--stop-phoneclient (terminal-closing)
  "Stop the owned helper, closing its tty unless TERMINAL-CLOSING."
  (let ((proc tt-mirror--phoneclient)
        (control tt-mirror--phoneclient-control)
        (socket tt-mirror--phoneclient-socket)
        (input-socket tt-mirror--phoneclient-input-socket)
        (acks-file tt-mirror--phoneclient-acks-file)
        (tt-mirror--phoneclient-stopping t))
    (remove-hook 'post-command-hook #'tt-mirror--report-quit-done)
    (remove-function command-error-function #'tt-mirror--note-quit-error)
    (setq tt-mirror--quit-reported nil)
    (remove-hook 'after-make-frame-functions #'tt-mirror--owned-frame-layout)
    (if tt-mirror--owned-terminal
        (when (terminal-live-p tt-mirror--owned-terminal)
          (ignore-errors
            (require 'xt-mouse)
            (turn-off-xterm-mouse-tracking-on-terminal tt-mirror--owned-terminal))
          (unless terminal-closing
            (ignore-errors (delete-terminal tt-mirror--owned-terminal t))))
      (when (frame-live-p tt-mirror--frame)
        (ignore-errors (delete-frame tt-mirror--frame t))))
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
          tt-mirror--owned-terminal nil
          tt-mirror--owned-frames nil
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
              ;; A stalled Emacs may accept the connection before dispatching
              ;; a timer that is already due.
              (when (and tt-mirror--reconnect-timer
                         (not (time-less-p nil (timer--time tt-mirror--reconnect-timer))))
                (tt-mirror--owner-disconnected))
              (when (and tt-mirror--reconnect-timer
                         (equal (process-get proc 'tt-mirror-client-id)
                                tt-mirror--keyboard-owner))
                (tt-mirror--cancel-reconnect-lease)
                (process-put proc 'tt-mirror-resume-line t)
                ;; Check the actual region before offering the retained grant.
                (setq tt-mirror--line-dirty t))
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
              (when-let* ((snap (tt-mirror--capture-shown-frame)))
                (tt-mirror--offer proc snap)))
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
             (tt-mirror--offer-cached-frame proc)))
          (:resync
           (when (and (= (length msg) 2) (integerp (cadr msg)))
             (process-put proc 'tt-mirror-outstanding nil)
             (process-put proc 'tt-mirror-outstanding-at nil)
             (process-put proc 'tt-mirror-acked-snapshot nil)
             (process-put proc 'tt-mirror-acked-snapshot-seq nil)
             (process-put proc 'tt-mirror-last-snapshot nil)
             (tt-mirror--offer-cached-frame proc)))
          ;; Pre-D1d terminals sent keys on the snapshot connection.  Ignore
          ;; them: accepting them would put frame selection back in this
          ;; network filter and make unrelated running Lisp change frames.
          (:key nil)
          (:ping
           (when (and (= (length msg) 2) (numberp (cadr msg)))
             (process-send-string proc (format "(:pong %S)\n" (cadr msg)))))
          (:resume-line-grant
           (when (= (length msg) 1)
             (process-put proc 'tt-mirror-resume-line t)))
          (:row-shift
           (when (= (length msg) 1)
             (process-put proc 'tt-mirror-row-shift t)))
          (:clip-enable
           (when (= (length msg) 1) (tt-mirror--clip-enable proc)))
          (:request-keyboard
           (let ((id (process-get proc 'tt-mirror-client-id)))
             (when (and (= (length msg) 1) id
                        (not (equal id tt-mirror--keyboard-owner)))
               (cl-pushnew id tt-mirror--keyboard-requests :test #'equal)
               (message "tt-mirror: viewer %s requests the keyboard; run M-x tt-mirror-grant-keyboard"
                        id))))
          (:select-window
           ;; Selection is ordered with keys through phoneclient.  Ignoring
           ;; the former snapshot-channel command prevents reintroducing the
           ;; cross-channel race for older terminals.
           nil)
          (:size
           (let ((cols (plist-get msg :cols)) (lines (plist-get msg :lines)))
             (when (and (equal (process-get proc 'tt-mirror-client-id)
                               tt-mirror--keyboard-owner)
                        (= (length msg) 6) (integerp cols) (integerp lines)
                        (<= 1 cols 1000) (<= 1 lines 1000))
               (tt-mirror--resize cols lines)))))))))

(defun tt-mirror--select-projection-window (window-id)
  "Select WINDOW-ID inside the mirrored frame without selecting that frame."
  (let* ((frame (tt-mirror--shown-frame))
         (window (tt-mirror--projection-window window-id frame)))
    (when (and window (not (tt-mirror--command-input-p frame)))
      (set-frame-selected-window frame window 'norecord)
      (unless tt-mirror--tick-soon
        (setq tt-mirror--tick-soon
              (run-at-time 0 nil
                           (lambda ()
                             (setq tt-mirror--tick-soon nil)
                             (tt-mirror--tick)))))
      t)))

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

(defun tt-mirror--host-start-now (port &optional cols lines)
  "Make a frame on a pseudo-terminal owned by `phoneclient' and mirror it.
The frame is COLS by LINES (default 80 by 30) and is not selected.

The helper continuously drains frame output so a busy redisplay cannot
fill the pty.  Its child `emacsclient -t' owns an ordinary client frame on the
slave tty, so C-x C-c closes that frame without host-wide advice."
  (tt-mirror-host-stop)
  (setq tt-mirror--host-id (concat "h" (tt-mirror--new-token))
        tt-mirror--identity-counter 0
        tt-mirror--frame-ids nil
        tt-mirror--window-ids nil
        tt-mirror--buffer-ids nil)
  (let* ((cols (or cols 80)) (lines (or lines 30))
         (socket (tt-mirror-phoneclient-socket port))
         (input-socket (tt-mirror-phoneclient-input-socket port))
         (acks-file (tt-mirror-phoneclient-acks-file port))
         (token-file (expand-file-name (tt-mirror-token-file port)))
         (emacsclient (expand-file-name "emacsclient" invocation-directory))
         (server (if (boundp 'server-name) server-name "server"))
         (previous-frame (selected-frame))
         (proc nil) (frame nil) (stage "phoneclient executable")
         (tt-mirror--phoneclient-starting t))
    (condition-case err
        (progn
          (unless (file-executable-p tt-mirror--phoneclient-program)
            (error "not executable: %s" tt-mirror--phoneclient-program))
          (setq stage "emacsclient executable")
          (unless (file-executable-p emacsclient)
            (error "emacsclient not executable: %s" emacsclient))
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
                                     (number-to-string tt-mirror-hello-timeout)
                                     "--emacsclient" emacsclient
                                     "--server-name" server)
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
          (setq stage "emacsclient tty frame publication")
          (let ((until (+ (float-time) 5.0)))
            (while (and (process-live-p proc) (not frame)
                        (< (float-time) until))
              (setq frame
                    (seq-find
                     (lambda (candidate)
                       (and (frame-live-p candidate)
                            (equal (terminal-name candidate)
                                   tt-mirror--phoneclient-slave)
                            (processp (frame-parameter candidate 'client))))
                     (frame-list)))
              ;; The frame arrives through the Emacs server connection, not
              ;; phoneclient's stdout pipe, so service all process filters.
              (unless frame (accept-process-output nil 0.05))))
          (unless frame
            (error "emacsclient did not publish its tty frame"))
          ;; A daemon's `terminal-frame' is its synthetic initial frame.  If
          ;; we reselect it, bytes arriving on the new tty are dispatched to
          ;; *scratch* there instead of to the mirror frame.  A real desk
          ;; frame must still retain selection when it started the host.
          ;; Outside a daemon `terminal-frame' can be the user's own tty
          ;; frame (`emacs -nw'), which must keep selection too.
          (when (and (frame-live-p previous-frame)
                     (not (and (daemonp)
                               (eq previous-frame terminal-frame))))
            (select-frame previous-frame))
          (setq tt-mirror--owned-terminal (frame-terminal frame)
                tt-mirror--owned-frames (list frame))
          (add-hook 'after-make-frame-functions #'tt-mirror--owned-frame-layout)
          (setq stage "tty frame key decoder")
          (tt-mirror--install-frame-key-decoder frame)
          (setq stage "tty mouse decoding")
          (require 'xt-mouse)
          ;; Install the decoder only on the private mirror terminal.  The
          ;; global minor mode would also change Joe's desk terminals.
          (let ((xterm-mouse-mode t))
            (turn-on-xterm-mouse-tracking-on-terminal tt-mirror--owned-terminal))
          (setq stage "control socket connection")
          (setq tt-mirror--phoneclient-control
                (make-network-process
                 :name "tt-mirror-phoneclient-control"
                 :family 'local :service socket :coding 'binary :noquery t
                 :filter #'tt-mirror--phoneclient-control-filter
                 :sentinel #'tt-mirror--control-sentinel))
          (set-process-query-on-exit-flag tt-mirror--phoneclient-control nil)
          (add-function :before command-error-function
                        #'tt-mirror--note-quit-error)
          (add-hook 'post-command-hook #'tt-mirror--report-quit-done)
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
          (when tt-mirror-agency-url
            (setq stage "Agency relay bridge")
            (tt-mirror--start-agency-bridge port token-file input-socket))
          (setq tt-mirror--phoneclient-starting nil)
          frame)
      (error
       (setq tt-mirror--phoneclient-starting nil)
       (tt-mirror-host-stop)
       (error "tt-mirror host start failed at %s: %s"
              stage (error-message-string err))))))

(defun tt-mirror-host-start (port &optional cols lines)
  "Start mirroring on PORT with an optional COLS by LINES tty frame.

Startup is deferred to the next timer turn.  The new `emacsclient -t' which
owns the mirror frame cannot finish connecting while an `emacsclient --eval'
request is still active, and using one path keeps interactive and Lisp callers
consistent."
  (interactive (list (read-number "Port: " tt-mirror-default-port)))
  (run-at-time 0 nil #'tt-mirror--host-start-now port cols lines)
  'scheduled)

(defun tt-mirror--resize (cols lines)
  "Resize the owned tty to COLS by LINES without selecting a frame.
The pty owner applies TIOCSWINSZ and sends SIGWINCH back to Emacs."
  (when (process-live-p tt-mirror--phoneclient-control)
    (process-send-string tt-mirror--phoneclient-control
                         (format "SIZE %d %d\n" cols lines))))

(defun tt-mirror-host-stop ()
  "Stop serving and delete the host frame and its `phoneclient'."
  (interactive)
  (tt-mirror-stop))


(provide 'tt-mirror-host)

;;; tt-mirror-host.el ends here
