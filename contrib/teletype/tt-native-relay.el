;;; tt-native-relay.el --- Phone-local editing relayed to tt-mirror -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;;; Commentary:

;; Experimental native-edit embodiment for tt-mirror.  Android Emacs owns the
;; editable buffer and redisplays commands immediately.  Each supported local
;; command emits the corresponding canonical tt-mirror key event; the existing
;; authenticated, numbered phoneclient input channel remains the transport.
;;
;; This is intentionally narrower than `tt-mirror-line-mode': it is a separate
;; native buffer used to measure whether local ownership removes reconciliation
;; dither.  It does not yet reconcile arbitrary host-side prompt changes.

;;; Code:

(require 'cl-lib)
(require 'tt-mirror-terminal)

(defgroup tt-native-relay nil
  "Edit locally on Android and relay commands through tt-mirror."
  :group 'tt-mirror)

(defconst tt-native-relay-view-buffer-name "*tt-mirror*"
  "Canonical name of the phone-local indirect editing view.
This is deliberately not customizable: existing tt-mirror rendering and sizing
code resolve this exact buffer name.")

(defcustom tt-native-relay-words-per-minute 90
  "Default speed for `tt-native-relay-type-text'.
One word is treated as five characters."
  :type 'integer)

(defcustom tt-native-relay-idle-handover nil
  "When non-nil, hand a local draft to Zone after tt-mirror's idle delay.
The native relay defaults to nil: a REPL draft remains phone-local until RET,
so a thinking pause cannot put the next character behind an in-flight commit."
  :type 'boolean)

(defvar tt-native-relay--typing-timer nil)
(defvar tt-native-relay--typing-queue nil)
(defvar tt-native-relay--typing-mode 'relay)
(defvar tt-native-relay--typing-buffer nil)
(defvar tt-native-relay--event-log nil)
(defvar tt-native-relay--render-barrier nil
  "Newest submitted item whose completed host command must precede redraw.")
(defvar tt-native-relay--base-buffer nil)
(defvar tt-native-relay--saved-input-mode nil)
(defvar tt-native-relay--saved-line-mode nil)
(defvar tt-native-relay-global-mode nil)
(defvar tt-native-relay-mode nil
  "Non-nil in the Android buffer whose commands use native relay routing.")
(defconst tt-native-relay--base-buffer-name " *tt-mirror-relay-base*")

(defun tt-native-relay--buffer ()
  "Return the native indirect relay view, creating it when necessary."
  (let ((current (get-buffer tt-native-relay-view-buffer-name)))
    (cond
     ((and current (buffer-base-buffer current)) current)
     ((not (buffer-live-p current))
      (error "tt-native-relay: no mirror buffer to make indirect"))
     (t
      (setq tt-native-relay--base-buffer current
            tt-native-relay--saved-input-mode
            (buffer-local-value 'tt-mirror--buffer-input-mode current))
      (with-current-buffer current
        (rename-buffer tt-native-relay--base-buffer-name t))
      (let ((view (make-indirect-buffer
                   current tt-native-relay-view-buffer-name 'clone)))
        (with-current-buffer view
          ;; The cloned catch-all map would send keys before native editing.
          ;; Leave all other renderer-local state in place.
          (setq tt-mirror--buffer-input-mode nil
                buffer-read-only nil
                cursor-type 'box)
          (tt-native-relay-mode 1))
        view)))))

(defun tt-native-relay--restore-base-buffer ()
  "Remove the indirect view and restore the original mirror buffer name."
  (let ((view (get-buffer tt-native-relay-view-buffer-name))
        (base tt-native-relay--base-buffer))
    (when (and (buffer-live-p view) (buffer-base-buffer view))
      (kill-buffer view))
    (when (buffer-live-p base)
      (with-current-buffer base
        (rename-buffer tt-native-relay-view-buffer-name t)
        (setq tt-mirror--buffer-input-mode
              tt-native-relay--saved-input-mode)))
    (setq tt-native-relay--base-buffer nil)))

(defun tt-native-relay--connected-p ()
  "Return non-nil when tt-mirror's direct input channel can take events."
  (and (bound-and-true-p tt-mirror--connected)
       (process-live-p tt-mirror--connection)
       (process-live-p tt-mirror--input-connection)))

(defun tt-native-relay--send (event)
  "Send canonical tt-mirror EVENT and record its local emission time."
  (unless (tt-native-relay--connected-p)
    (user-error "tt-native-relay: tt-mirror input is not connected"))
  (push (list :time (float-time) :event event)
        tt-native-relay--event-log)
  (tt-mirror-send-event event))

(defun tt-native-relay--sync-point ()
  "Put the indirect view's real cursor at tt-mirror's drawn cursor."
  (when-let* ((view (get-buffer tt-native-relay-view-buffer-name)))
    (with-current-buffer view
      (when-let* ((position (tt-mirror--cursor-pos)))
        (goto-char position)
        (dolist (window (get-buffer-window-list view nil t))
          (set-window-point window position))))))

(defun tt-native-relay--use-local-display ()
  "Keep the native editing view wrapped and horizontally unscrolled.

The terminal renderer uses truncated physical rows.  If that setting leaks
into a long Android-local draft, Emacs horizontally scrolls the entire mirror
picture and its modeline off screen."
  (when-let* ((view (get-buffer tt-native-relay-view-buffer-name)))
    (with-current-buffer view
      (setq-local truncate-lines nil
                  word-wrap nil
                  mode-line-format
                  '((:eval (tt-native-relay--selected-host-mode-line))))
      (dolist (window (get-buffer-window-list view nil t))
        (set-window-hscroll window 0)))))

(defvar-local tt-native-relay--painted-mode-line-overlay nil)

(defun tt-native-relay--hide-painted-selected-mode-line (&optional snapshot)
  "Hide the selected host mode line painted inside the mirror buffer.

Native mode presents the same snapshot string in Android's fixed mode line;
a buffer-local display overlay avoids mutating the shared base buffer and
keeps side-by-side windows' other mode lines intact."
  (when (overlayp tt-native-relay--painted-mode-line-overlay)
    (delete-overlay tt-native-relay--painted-mode-line-overlay))
  (setq tt-native-relay--painted-mode-line-overlay nil)
  (when-let* ((view (get-buffer tt-native-relay-view-buffer-name))
              (snap (or snapshot tt-mirror-last-snapshot))
              (host-window
               (seq-find (lambda (window) (plist-get window :selected))
                         (plist-get snap :windows)))
              (edges (plist-get host-window :edges))
              ((plist-get host-window :mode-line-present)))
    (with-current-buffer view
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- (nth 3 edges)))
        (move-to-column (nth 0 edges))
        (let* ((full-width
                (= (- (nth 2 edges) (nth 0 edges))
                   (apply #'max
                          (mapcar (lambda (window)
                                    (nth 2 (plist-get window :edges)))
                                  (plist-get snap :windows)))))
               (start (point))
               (width (- (nth 2 edges) (nth 0 edges)))
               (end (if full-width
                        (line-beginning-position 2)
                      (min (line-end-position) (+ start width))))
               (overlay (make-overlay start end view)))
          (if full-width
              (progn
                (add-to-invisibility-spec 'tt-native-relay-mode-line)
                (overlay-put overlay 'invisible 'tt-native-relay-mode-line))
            (overlay-put overlay 'display (make-string width ?\s)))
          (setq tt-native-relay--painted-mode-line-overlay overlay))))))

(defun tt-native-relay--selected-host-mode-line ()
  "Return the selected host window's mode line for Android's fixed chrome."
  (or (plist-get
       (seq-find (lambda (window) (plist-get window :selected))
                 (plist-get tt-mirror-last-snapshot :windows))
       :mode-line)
      " Native→Zone "))

(defun tt-native-relay--after-render (&optional snapshot)
  "Keep the indirect view cursor aligned after an incoming snapshot."
  (when tt-native-relay-global-mode
    (tt-native-relay--hide-painted-selected-mode-line snapshot)
    (tt-native-relay--use-local-display)
    (tt-native-relay--sync-point)))

(defun tt-native-relay--rebase-draft (snapshot)
  "Attach a speculative local draft to SNAPSHOT's now-current host prompt."
  (when (and tt-mirror--line-edit
             (plist-get tt-mirror--line-edit :speculative))
    (when-let* ((region (tt-mirror--snapshot-input-region snapshot)))
      (setq tt-mirror--line-edit
            (plist-put tt-mirror--line-edit :kind
                       (plist-get region :kind)))
      (setq tt-mirror--line-edit
            (plist-put tt-mirror--line-edit :revision
                       (plist-get region :revision)))
      (setq tt-mirror--line-edit
            (plist-put tt-mirror--line-edit :base
                       (plist-get region :text)))
      (setq tt-mirror--line-edit
            (plist-put tt-mirror--line-edit :painted
                       (plist-get region :text)))
      (setq tt-mirror--line-edit
            (plist-put tt-mirror--line-edit :host-point
                       (plist-get region :point)))
      (setq tt-mirror--line-edit
            (plist-put tt-mirror--line-edit :buffer-start nil))
      (setq tt-mirror--line-edit
            (plist-put tt-mirror--line-edit :speculative nil)))))

(defun tt-native-relay--render (render snapshot)
  "Run RENDER for SNAPSHOT once submitted local commands have completed.
Until `tt-native-relay--render-barrier' is acknowledged, Android's local
buffer remains authoritative.  Acknowledgements still retire retained input."
  (let ((acked (or (plist-get snapshot :acked) 0)))
    (if (and tt-native-relay--render-barrier
             (or (not (integerp tt-native-relay--render-barrier))
                 (< acked tt-native-relay--render-barrier)))
        (tt-mirror--ack-inflight-items acked)
      (when tt-native-relay--render-barrier
        (setq tt-native-relay--render-barrier nil)
        (tt-native-relay--rebase-draft snapshot))
      (funcall render snapshot))))

(defun tt-native-relay--number-queued-barrier (&rest _)
  "Replace a `queued' redraw barrier with its reconnect-assigned number."
  (when (eq tt-native-relay--render-barrier 'queued)
    (when-let* ((numbers (delq nil
                               (mapcar (lambda (item) (plist-get item :n))
                                       tt-mirror--inflight-items))))
      ;; All queued input is flushed in order in one call.  Waiting for the
      ;; newest assigned item is conservative when several local lines queued.
      (setq tt-native-relay--render-barrier (apply #'max numbers)))))

(defun tt-native-relay--begin-next-draft ()
  "Open a fresh Android-local line after submitting the current one."
  (when-let* ((commit (and tt-mirror--line-edit
                           (plist-get tt-mirror--line-edit :commit-n))))
    (setq tt-native-relay--render-barrier commit)
    (let ((kind (plist-get tt-mirror--line-edit :kind))
          (inhibit-read-only t))
      (goto-char (or (tt-mirror--cursor-pos) (point)))
      (insert "\n")
      (setq tt-mirror--line-edit
            (list :kind kind :revision :speculative :base "" :text ""
                  :painted "" :host-point 0 :buffer-start (point) :point 0
                  :undo nil :speculative t))
      (tt-mirror--cursor-at (point)))))

(defun tt-native-relay--native-operation (operation)
  "Apply line-edit OPERATION directly in the Android buffer.
Return non-nil when the operation was owned locally.  Unlike the generic
mirror predictor, this mutates the Emacs buffer in place and never repaints the
whole draft for an ordinary insertion, deletion, or motion."
  (when (and tt-mirror-line-mode-enabled operation
             (not (eq operation :return))
             (not (and tt-mirror--line-edit
                       (plist-get tt-mirror--line-edit :commit-n)))
             (or tt-mirror--line-edit (tt-mirror--start-line-edit)))
    (if (eq (plist-get tt-mirror--line-edit :kind) 'minibuffer)
        ;; The phone's minibuffer embodiment is a separate displayed buffer.
        ;; Its generic editor already mutates that buffer and places its
        ;; cursor correctly; using the *tt-mirror* fast path below would miss
        ;; it and fall back to mosh-like per-key host input.
        (progn (tt-mirror--line-edit-apply operation) t)
      (let* ((start (plist-get tt-mirror--line-edit :buffer-start))
           (old-text (plist-get tt-mirror--line-edit :text))
           (old-point (plist-get tt-mirror--line-edit :point))
           (end (and start (+ start (length old-text)))))
      (when (and start end (<= (point-min) start (point) end (point-max)))
        (let ((inhibit-read-only t)
              (before-size (buffer-size))
              (undo (cons (cons old-text old-point)
                          (plist-get tt-mirror--line-edit :undo))))
          (pcase operation
            (`(:insert . ,char) (insert (char-to-string char)))
            (:delete-backward
             (when (> (point) start) (delete-region (1- (point)) (point))))
            (:delete-forward
             (when (< (point) end) (delete-region (point) (1+ (point)))))
            (:kill-line
             (when (< (point) end) (kill-region (point) end)))
            (:backward (when (> (point) start) (backward-char 1)))
            (:forward (when (< (point) end) (forward-char 1)))
            (:beginning (goto-char start))
            (:end (goto-char end))
            (:backward-word
             (goto-char (+ start (tt-mirror--line-edit-move-word
                                  (- (point) start) -1 old-text))))
            (:forward-word
             (goto-char (+ start (tt-mirror--line-edit-move-word
                                  (- (point) start) 1 old-text))))
            (:delete-backward-word
             (let ((before (tt-mirror--line-edit-move-word
                            (- (point) start) -1 old-text)))
               (delete-region (+ start before) (point))))
            (:yank (insert (condition-case nil (current-kill 0 t) (error ""))))
            (:undo
             (let ((prior (car (plist-get tt-mirror--line-edit :undo))))
               (when prior
                 (delete-region start (+ start (length old-text)))
                 (goto-char start)
                 (insert (car prior))
                 (goto-char (+ start (cdr prior)))
                 (setq undo (cdr (plist-get tt-mirror--line-edit :undo)))))))
          (let* ((new-end (+ end (- (buffer-size) before-size)))
                 (new-text (buffer-substring-no-properties start new-end)))
            (setq tt-mirror--line-edit
                  (plist-put tt-mirror--line-edit :text new-text))
            (setq tt-mirror--line-edit
                  (plist-put tt-mirror--line-edit :painted new-text))
            (setq tt-mirror--line-edit
                  (plist-put tt-mirror--line-edit :point (- (point) start)))
            (setq tt-mirror--line-edit
                  (plist-put tt-mirror--line-edit :undo undo))
            (tt-mirror--cursor-at (point))
            (when tt-native-relay-idle-handover
              (tt-mirror--line-edit-schedule))
            t)))))))

(defun tt-native-relay--continue-after-commit ()
  "Keep editing locally while the preceding draft revision is in flight.

The numbered commit becomes a redraw barrier.  The new speculative revision
starts from exactly what Android displayed, then rebases onto the host prompt
when that barrier is acknowledged."
  (when-let* ((commit (and tt-mirror--line-edit
                           (plist-get tt-mirror--line-edit :commit-n))))
    (let ((old tt-mirror--line-edit))
      (setq tt-native-relay--render-barrier commit
            tt-mirror--line-edit
            (list :kind (plist-get old :kind)
                  :revision :speculative
                  :base (plist-get old :text)
                  :text (plist-get old :text)
                  :painted (plist-get old :painted)
                  :host-point (plist-get old :point)
                  :buffer-start (plist-get old :buffer-start)
                  :point (plist-get old :point)
                  :undo (plist-get old :undo)
                  :speculative t)))))

(defun tt-native-relay--edit-event (event)
  "Apply EVENT through tt-mirror's authoritative local line editor."
  ;; During an idle handover the line editor intentionally refuses to start
  ;; from its still-stale snapshot.  Ordinary tt-mirror falls back to the exact
  ;; event path here; the indirect view must do the same, especially for RET.
  (let* ((operation (tt-mirror--line-edit-operation event)))
    (when (and operation (not (eq operation :return)))
      (tt-native-relay--continue-after-commit))
    (let ((owned (if (eq operation :return)
                     (tt-mirror--line-edit-event event)
                   (tt-native-relay--native-operation operation))))
      (unless owned (tt-mirror-send-event event))
      (when (and owned (not tt-native-relay-idle-handover)
                 (not (memq event (list ?\C-m 'return))))
        (when (timerp tt-mirror--line-edit-timer)
          (cancel-timer tt-mirror--line-edit-timer))
        (setq tt-mirror--line-edit-timer nil))))
  (tt-native-relay--sync-point))

(defun tt-native-relay-self-insert (count)
  "Insert the typed character COUNT times locally and relay each copy."
  (interactive "p")
  (let ((event last-command-event))
    (dotimes (_ count) (tt-native-relay--edit-event event))))

(defun tt-native-relay--local-text-event (event)
  "Return the local text character represented by EVENT, or EVENT itself.

Android physical keyboards can report the space following a shifted capital
as `S-SPC' when Shift has not yet been released.  In an editable draft that
is text, not a host key command; letting it escape the local editor creates a
handover barrier in the middle of a word and permits a stale host snapshot to
replace the draft."
  (if (and (equal (event-basic-type event) ?\s)
           (equal (event-modifiers event) '(shift)))
      ?\s
    event))

(defun tt-native-relay-type (count)
  "Handle COUNT events caught by tt-mirror's inherited catch-all locally.

The parent map binds ordinary characters directly to `tt-mirror-type', so a
remap of `self-insert-command' alone never reaches the real command loop."
  (interactive "p")
  (dotimes (_ count)
    (tt-native-relay--edit-event
     (tt-native-relay--local-text-event last-command-event))))

(defun tt-native-relay-delete-backward (count)
  "Delete COUNT local characters backward and relay DEL for each one."
  (interactive "p")
  (dotimes (_ count)
    (tt-native-relay--edit-event (aref (kbd "DEL") 0))))

(defun tt-native-relay-delete-forward (count)
  "Delete COUNT local characters forward."
  (interactive "p")
  (dotimes (_ count)
    (tt-native-relay--edit-event ?\C-d)))

(defun tt-native-relay-kill-line ()
  "Kill from point to the end of the local draft."
  (interactive)
  (tt-native-relay--edit-event ?\C-k))

(defun tt-native-relay-return ()
  "Insert a local newline and relay RET."
  (interactive)
  (tt-native-relay--edit-event 'return)
  (tt-native-relay--begin-next-draft)
  (tt-native-relay--sync-point))

(defun tt-native-relay--move-and-send (_command event count)
  "Apply relay motion EVENT COUNT times.
COMMAND is retained in the call shape for compatibility with the prototype."
  (dotimes (_ count) (tt-native-relay--edit-event event)))

(defun tt-native-relay-backward-char (count)
  "Move backward COUNT characters locally and on the host."
  (interactive "p")
  (tt-native-relay--move-and-send #'backward-char ?\C-b count))

(defun tt-native-relay-forward-char (count)
  "Move forward COUNT characters locally and on the host."
  (interactive "p")
  (tt-native-relay--move-and-send #'forward-char ?\C-f count))

(defun tt-native-relay-backward-word (count)
  "Move backward COUNT words in the local draft."
  (interactive "p")
  (dotimes (_ count) (tt-native-relay--edit-event (aref (kbd "M-b") 0))))

(defun tt-native-relay-forward-word (count)
  "Move forward COUNT words in the local draft."
  (interactive "p")
  (dotimes (_ count) (tt-native-relay--edit-event (aref (kbd "M-f") 0))))

(defun tt-native-relay-delete-backward-word (count)
  "Delete COUNT words backward in the local draft."
  (interactive "p")
  (dotimes (_ count)
    (tt-native-relay--edit-event (aref (kbd "M-DEL") 0))))

(defun tt-native-relay-yank ()
  "Yank into the local draft without contacting Zone."
  (interactive)
  (tt-native-relay--edit-event ?\C-y))

(defun tt-native-relay-undo ()
  "Undo one local draft edit without contacting Zone."
  (interactive)
  (tt-native-relay--edit-event ?\C-_))

(defun tt-native-relay-send-key-sequence ()
  "Send this complete key sequence to Zone through ordinary tt-mirror input."
  (interactive)
  (mapc #'tt-mirror-send-event (append (this-command-keys-vector) nil)))

(defconst tt-native-relay--local-commands
  '(tt-native-relay-self-insert tt-native-relay-type
    tt-native-relay-delete-backward
    tt-native-relay-delete-forward tt-native-relay-kill-line
    tt-native-relay-return tt-native-relay-backward-char
    tt-native-relay-forward-char tt-native-relay-backward-word
    tt-native-relay-forward-word tt-native-relay-delete-backward-word
    tt-native-relay-beginning-of-line
    tt-native-relay-end-of-line tt-native-relay-yank tt-native-relay-undo
    tt-native-relay-send-key-sequence tt-mirror-local-delete-window
    tt-mirror-local-delete-other-windows tt-mirror-local-split-window-below
    tt-mirror-local-split-window-right tt-mirror-switch-view
    dramaturge-capture-start dramaturge-capture-stop)
  "Commands intentionally executed by Android while native relay is active.")

(defun tt-native-relay--gui-event-p (event)
  "Return non-nil when EVENT belongs to phone GUI chrome, not host input."
  (let ((start (and event (event-start event))))
    (and (consp start)
         (memq (car start) '(tab-bar tool-bar menu-bar mode-line header-line
                             vertical-scroll-bar horizontal-scroll-bar)))))

(defun tt-native-relay--route-command-args (args)
  "Replace command-execute ARGS with the Zone relay at the authority boundary."
  (let ((command (car args)))
    (if (and tt-native-relay-mode
             (commandp command)
             (not (memq command tt-native-relay--local-commands))
             (not (tt-native-relay--gui-event-p last-command-event)))
        (cons #'tt-native-relay-send-key-sequence (cdr args))
      args)))

(defun tt-native-relay-beginning-of-line ()
  "Move to beginning of the local draft."
  (interactive)
  (tt-native-relay--edit-event ?\C-a))

(defun tt-native-relay-end-of-line ()
  "Move to end of the local draft."
  (interactive)
  (tt-native-relay--edit-event ?\C-e))

(defvar-keymap tt-native-relay-mode-map
  :doc "Keymap for `tt-native-relay-mode'.")

(defconst tt-native-relay--bindings
  '(("<remap> <self-insert-command>" . tt-native-relay-self-insert)
    ("<remap> <tt-mirror-type>" . tt-native-relay-type)
    ("DEL" . tt-native-relay-delete-backward)
    ("<backspace>" . tt-native-relay-delete-backward)
    ("<delete>" . tt-native-relay-delete-forward)
    ("C-d" . tt-native-relay-delete-forward)
    ("C-k" . tt-native-relay-kill-line)
    ("RET" . tt-native-relay-return)
    ("C-m" . tt-native-relay-return)
    ("C-b" . tt-native-relay-backward-char)
    ("<left>" . tt-native-relay-backward-char)
    ("C-f" . tt-native-relay-forward-char)
    ("<right>" . tt-native-relay-forward-char)
    ("M-b" . tt-native-relay-backward-word)
    ("M-f" . tt-native-relay-forward-word)
    ("M-DEL" . tt-native-relay-delete-backward-word)
    ("M-<backspace>" . tt-native-relay-delete-backward-word)
    ("C-a" . tt-native-relay-beginning-of-line)
    ("C-e" . tt-native-relay-end-of-line)
    ("C-y" . tt-native-relay-yank)
    ("C-/" . tt-native-relay-undo)
    ("C-_" . tt-native-relay-undo)
    ("C-c C-c" . tt-native-relay-send-key-sequence))
  "Bindings owned by Android while native relay is active.")

(defun tt-native-relay--install-bindings ()
  "Install all native relay bindings, including into an existing live map.

`defvar-keymap' deliberately preserves an already-bound map, which means that
adding a binding in a hot-loaded version does not update Android's live map.
This installer is the single idempotent activation path for the whole set."
  (set-keymap-parent tt-native-relay-mode-map tt-mirror-input-mode-map)
  (dolist (binding tt-native-relay--bindings)
    (keymap-set tt-native-relay-mode-map (car binding) (cdr binding))))

;; Commands not owned by the native draft retain tt-mirror's established
;; routing: ordinary key sequences go to Zone, while C-x window operations,
;; C-], menu/tool bars and the other explicit carve-outs stay on Android.
(tt-native-relay--install-bindings)

;;;###autoload
(define-minor-mode tt-native-relay-mode
  "Edit this phone-local buffer and relay supported commands to tt-mirror."
  :lighter " Native→Zone"
  :keymap tt-native-relay-mode-map
  (when tt-native-relay-mode
    (tt-native-relay--install-bindings)
    (tt-native-relay--hide-painted-selected-mode-line)
    (tt-native-relay--use-local-display)))

(defun tt-native-relay--disable-buffer-mode ()
  "Disable the buffer-local relay embodiment if its buffer exists."
  (when-let* ((buffer (get-buffer tt-native-relay-view-buffer-name)))
    (with-current-buffer buffer
      (tt-native-relay-mode -1))))

;;;###autoload
(define-minor-mode tt-native-relay-global-mode
  "Manage one phone-local editing embodiment for the tt-mirror connection.

This is the lifecycle controller.  It deliberately does not install relay
bindings in every buffer: `tt-native-relay-mode' owns commands only in
`tt-native-relay-view-buffer-name'.  Disabling the controller stops automated
typing and returns that buffer to ordinary local Emacs editing."
  :global t
  :group 'tt-native-relay
  (if tt-native-relay-global-mode
      (condition-case err
          (progn
            (setq tt-native-relay--saved-line-mode
                  tt-mirror-line-mode-enabled
                  tt-mirror-line-mode-enabled t)
            (advice-add 'command-execute :filter-args
                        #'tt-native-relay--route-command-args)
            (advice-add 'tt-mirror-render :after
                        #'tt-native-relay--after-render)
            (advice-add 'tt-mirror-render :around
                        #'tt-native-relay--render)
            (advice-add 'tt-mirror--flush-queued-events :after
                        #'tt-native-relay--number-queued-barrier)
            (tt-native-relay-open))
        (error
         (advice-remove 'command-execute #'tt-native-relay--route-command-args)
         (advice-remove 'tt-mirror-render #'tt-native-relay--after-render)
         (advice-remove 'tt-mirror-render #'tt-native-relay--render)
         (advice-remove 'tt-mirror--flush-queued-events
                        #'tt-native-relay--number-queued-barrier)
         (setq tt-mirror-line-mode-enabled tt-native-relay--saved-line-mode)
         (tt-native-relay--restore-base-buffer)
         (setq tt-native-relay-global-mode nil)
         (signal (car err) (cdr err))))
    (tt-native-relay-stop-typing)
    (setq tt-native-relay--typing-queue nil
          tt-native-relay--typing-buffer nil)
    (advice-remove 'command-execute #'tt-native-relay--route-command-args)
    (advice-remove 'tt-mirror-render #'tt-native-relay--after-render)
    (advice-remove 'tt-mirror-render #'tt-native-relay--render)
    (advice-remove 'tt-mirror--flush-queued-events
                   #'tt-native-relay--number-queued-barrier)
    (setq tt-native-relay--render-barrier nil)
    (setq tt-mirror-line-mode-enabled tt-native-relay--saved-line-mode)
    (tt-native-relay--disable-buffer-mode)
    (tt-native-relay--restore-base-buffer)))

;;;###autoload
(defun tt-native-relay-open ()
  "Open and enable the native edit relay buffer."
  (interactive)
  (unless (tt-native-relay--connected-p)
    (user-error "Start tt-mirror before opening the native relay"))
  (pop-to-buffer (tt-native-relay--buffer))
  (tt-native-relay-mode 1))

(defun tt-native-relay-stop-typing ()
  "Stop an automated typing run, preserving unsent text in the queue."
  (interactive)
  (when (timerp tt-native-relay--typing-timer)
    (cancel-timer tt-native-relay--typing-timer))
  (setq tt-native-relay--typing-timer nil))

(defun tt-native-relay--type-next ()
  "Insert and relay the next automated character."
  (condition-case err
      (with-current-buffer (or (and (buffer-live-p tt-native-relay--typing-buffer)
                                    tt-native-relay--typing-buffer)
                               (current-buffer))
        (if (null tt-native-relay--typing-queue)
            (progn
              (tt-native-relay-stop-typing)
              (message "tt-native-relay: automated passage complete"))
          (let* ((char (pop tt-native-relay--typing-queue))
                 (event (pcase char
                          (?\b (aref (kbd "DEL") 0))
                          (?\n 'return)
                          (_ char)))
               (native (eq tt-native-relay--typing-mode 'native))
               (remote (eq tt-native-relay--typing-mode 'mirror))
               (relay (eq tt-native-relay--typing-mode 'relay)))
            (when native
              (pcase char
                (?\b (when (> (point) (point-min)) (delete-char -1)))
                (?\n (newline))
                (_ (insert char))))
            (when remote (tt-native-relay--send event))
            (when relay
              (if (eq event 'return)
                  (tt-native-relay-return)
                (tt-native-relay--edit-event event))))))
    (error
     (tt-native-relay-stop-typing)
     (message "tt-native-relay: typing stopped: %s"
              (error-message-string err)))))

;;;###autoload
(defun tt-native-relay-type-text (text &optional words-per-minute mode)
  "Type TEXT at WORDS-PER-MINUTE using MODE.
MODE is `native' (local buffer only), `mirror' (current tt-mirror transport
only), or `relay' (local buffer plus transport).  Backspace and newline
characters perform their corresponding editing events."
  (interactive
   (list (read-string "Passage: ")
         (read-number "Words per minute: " tt-native-relay-words-per-minute)
         (intern (completing-read "Mode: " '(native mirror relay) nil t nil nil
                                  "relay"))))
  (setq mode (or mode 'relay))
  (unless (memq mode '(native mirror relay))
    (user-error "Unknown typing mode: %S" mode))
  (when (and (memq mode '(mirror relay))
             (not (tt-native-relay--connected-p)))
    (user-error "tt-native-relay: tt-mirror input is not connected"))
  (let* ((wpm (or words-per-minute tt-native-relay-words-per-minute))
         (interval (/ 60.0 (* wpm 5))))
    (unless (> wpm 0) (user-error "Words per minute must be positive"))
    (tt-native-relay-stop-typing)
    (setq tt-native-relay--typing-queue (string-to-list text)
          tt-native-relay--typing-mode mode
          tt-native-relay--typing-buffer (current-buffer)
          tt-native-relay--event-log nil
          tt-native-relay--typing-timer
          (run-at-time 0 interval #'tt-native-relay--type-next))
    (message "tt-native-relay: %s typing at %d WPM" mode wpm)))

(provide 'tt-native-relay)
;;; tt-native-relay.el ends here
