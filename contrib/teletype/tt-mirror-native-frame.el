;;; tt-mirror-native-frame.el --- Native frame embodiment for tt-mirror -*- lexical-binding: t -*-

;;; Commentary:
;; D2 embodiment: map one validated remote frame to one ordinary local Emacs
;; frame.  Every remote leaf gets a real local window and a private projection
;; buffer.  Transport and model validation remain in `tt-mirror-model.el'.

;;; Code:

(require 'cl-lib)
(require 'disp-table)
(require 'seq)
(require 'subr-x)
(require 'tt-mirror-model)

(defcustom tt-mirror-native-frame-enabled t
  "Non-nil makes `tt-mirror-start' project Zone into its selected frame.
Set this to nil for the one-release rollback to the monolithic *tt-mirror*
renderer.  Direct `tt-mirror-connect' callers remain legacy unless they attach
a frame explicitly."
  :type 'boolean
  :group 'convenience)

(defun tt-mirror-native-attach-frame (&optional frame)
  "Reserve local FRAME for one remote frame projection and save its state."
  (let* ((frame (or frame (selected-frame)))
         (mini (minibuffer-window frame)))
    (unless (frame-parameter frame 'tt-mirror-saved-window-state)
      (set-frame-parameter frame 'tt-mirror-saved-window-state
                           (window-state-get (frame-root-window frame) t)))
    (unless (frame-parameter frame 'tt-mirror-saved-minibuffer-buffer)
      (set-frame-parameter frame 'tt-mirror-saved-minibuffer-buffer
                           (window-buffer mini)))
    frame))

(defun tt-mirror-native--buffer-name (snapshot window-id)
  "Return the private projection-buffer name for WINDOW-ID in SNAPSHOT."
  (format " *tt:%s/%s/%s*" (plist-get snapshot :host-id)
          (plist-get snapshot :frame-id) window-id))

(defun tt-mirror-native--payload (snapshot window-id)
  "Return WINDOW-ID's payload in SNAPSHOT."
  (seq-find (lambda (payload) (equal (plist-get payload :id) window-id))
            (plist-get snapshot :windows)))

(defun tt-mirror-native--projection-buffer (frame snapshot payload)
  "Return FRAME's projection buffer for PAYLOAD from SNAPSHOT."
  (let* ((id (plist-get payload :id))
         (leaves (frame-parameter frame 'tt-mirror-projection-leaves))
         (buffer (cdr (assoc id leaves))))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer
                    (tt-mirror-native--buffer-name snapshot id)))
      (set-frame-parameter frame 'tt-mirror-projection-leaves
                           (cons (cons id buffer) (assoc-delete-all id leaves))))
    buffer))

(defun tt-mirror-native--line-number-prefix (entry payload)
  "Return the structured line-number gutter for ENTRY in PAYLOAD."
  (let ((width (or (plist-get payload :line-number-width) 0)))
    (cond
     ((zerop width) "")
     ((null entry) (make-string width ?\s))
     (t
      (propertize
       (format (format "%%%dd " (max 1 (1- width))) (car entry))
       'face (if (cdr entry)
                 (plist-get payload :line-number-current-face)
               (plist-get payload :line-number-face)))))))

(defun tt-mirror-native--rows-with-line-numbers (payload)
  "Return PAYLOAD rows prefixed by its structured line-number data."
  (let ((numbers (plist-get payload :line-numbers)))
    (if (null numbers)
        (plist-get payload :rows)
      (cl-loop for row in (plist-get payload :rows)
               for entry in numbers
               collect (concat
                        (tt-mirror-native--line-number-prefix entry payload)
                        row)))))

(defun tt-mirror-native--hide-wrap-marks (rows wrapped-rows)
  "Return ROWS with the host marks at WRAPPED-ROWS hidden for display."
  (cl-loop for row in rows for index from 0
           collect (if (and (memq index wrapped-rows) (string-suffix-p "\\" row))
                       (let* ((painted (copy-sequence row))
                              (end (length painted)))
                         ;; Keep the character for line-mode restore. Local
                         ;; edits after it must not inherit the display property.
                         (add-text-properties (1- end) end
                                              '(display "" rear-nonsticky (display))
                                              painted)
                         painted)
                     row)))

(defun tt-mirror-native--apply-default-face (frame face)
  "Apply resolved host default FACE to projection FRAME.
A host with no theme reports its tty frame's colours as the pseudo-colours
\"unspecified-fg\" and \"unspecified-bg\", which a graphical frame rejects;
every render then failed with \"Undefined color\" (emulator against a fresh
emacs -Q host, 2026-12-24).  Those attributes are left alone."
  (when face
    (let (clean)
      (while face
        (let ((key (pop face)) (value (pop face)))
          (unless (and (stringp value) (string-prefix-p "unspecified" value))
            (setq clean (append clean (list key value))))))
      (when clean
        (apply #'set-face-attribute 'default frame clean)))))

(defun tt-mirror-native--hint-wrap (text width)
  "Wrap TEXT at WIDTH columns, keeping its faces and preferring word breaks."
  (let (lines)
    (while (> (string-width text) width)
      (let* ((limit (length (truncate-string-to-width text width)))
             (space (cl-position ?\s text :end (1+ limit) :from-end t))
             (cut (if (and space (> space 0)) space (max 1 limit))))
        (push (substring text 0 cut) lines)
        (setq text (substring text (if (eq cut space) (1+ cut) cut)))))
    (nreverse (cons text lines))))

(defun tt-mirror-native--hint-table (rows width)
  "Fit rectangular ROWS into WIDTH, keeping headers with their columns."
  (let* ((count (length (car rows)))
         (widths (cl-loop for i below count
                          collect (cl-loop for row in rows
                                           maximize (string-width (nth i row)))))
         (start 0) lines)
    (while (< start count)
      (let ((end (1+ start)) (used (nth start widths)))
        (while (and (< end count) (<= (+ used 2 (nth end widths)) width))
          (setq used (+ used 2 (nth end widths))
                end (1+ end)))
        (dolist (row rows)
          (let ((line ""))
            (cl-loop for i from start below end
                     for cell = (nth i row)
                     do (setq line (concat line cell))
                     when (< (1+ i) end)
                     do (setq line (concat line
                                           (make-string (+ 2 (- (nth i widths)
                                                                (string-width cell)))
                                                        ?\s))))
            (unless (string-blank-p line)
              (dolist (part (tt-mirror-native--hint-wrap
                             (string-trim-right line) width))
                (push part lines)))))
        (setq start end)))
    (nreverse lines)))

(defun tt-mirror-native--hint-rows (payload window)
  "Reflow PAYLOAD's structured hint for WINDOW, or nil for ordinary leaves."
  (when-let* ((rows (plist-get (plist-get payload :hint) :rows))
              ;; Leave the tty's last column free for its continuation indicator.
              (width (max 1 (1- (window-body-width window)))))
    (let (lines)
      (while rows
        (let ((count (length (car rows))) table)
          (if (<= count 1)
              (let ((text (car (pop rows))))
                ;; Use the height for the menu rather than LV's blank separators.
                (unless (string-blank-p text)
                  (dolist (line (tt-mirror-native--hint-wrap text width))
                    (push line lines))))
            (while (and rows (= (length (car rows)) count))
              (push (pop rows) table))
            (dolist (line (tt-mirror-native--hint-table (nreverse table) width))
              (push line lines)))))
      (nreverse lines))))

(defvar tt-mirror-native--held-projection nil
  "Projection (BUFFER . POINT) to keep during a single handover redraw.")

(defun tt-mirror-native--wrap-settings (payload)
  "Use PAYLOAD's wrapping for text painted locally into this projection."
  ;; Host rows already have explicit breaks. A grant replaces them with
  ;; editable text, so Emacs must wrap that text without adding arrows.
  (setq-local word-wrap (plist-get payload :word-wrap)
              truncate-partial-width-windows nil
              ;; Zone draws continuation rows under its line-number gutter.
              ;; Host rows carry that gutter as text, but a granted line is
              ;; one logical line, so its continuations need the same indent
              ;; or every handover to Zone moves the text sideways (phone2,
              ;; 2027-01-01: M-DEL shifted the wrapped prompt line by 11
              ;; columns and back).
              wrap-prefix
              (let ((width (or (plist-get payload :line-number-width) 0)))
                (and (> width 0) (make-string width ?\s))))
  (unless (equal (cdr (assq 'continuation fringe-indicator-alist)) '(nil nil))
    (setq-local fringe-indicator-alist
                (cons '(continuation nil nil) fringe-indicator-alist)))
  (unless (and buffer-display-table (eq (display-table-slot buffer-display-table 'wrap) ?\s))
    (setq-local buffer-display-table
                (if-let* ((table (or buffer-display-table standard-display-table)))
                    (copy-sequence table)
                  (make-display-table)))
    (set-display-table-slot buffer-display-table 'wrap ?\s)))

(defun tt-mirror-native--draw-leaf (frame window snapshot node &optional hint-rows)
  "Draw leaf NODE from SNAPSHOT in local WINDOW on FRAME."
  (let* ((id (plist-get node :window-id))
         (payload (or (tt-mirror-native--payload snapshot id)
                      (error "tt-mirror: missing payload for %s" id)))
         (buffer (tt-mirror-native--projection-buffer frame snapshot payload))
         (hint-rows (or hint-rows (tt-mirror-native--hint-rows payload window)))
         (held (eq buffer (car tt-mirror-native--held-projection))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (unless held
          (erase-buffer)
          (let ((rows (or hint-rows (tt-mirror-native--rows-with-line-numbers payload)))
                (wrapped-rows (and (not hint-rows) (plist-get payload :wrapped-rows))))
            (insert (mapconcat #'identity
                               (if wrapped-rows
                                   (tt-mirror-native--hide-wrap-marks rows wrapped-rows)
                                 rows)
                               "\n"))))
        ;; A line painted locally under a grant can outgrow its host row and
        ;; take one more screen line before the host's redraw arrives.  With
        ;; the default `scroll-conservatively' redisplay then recentres the
        ;; window, and the next redraw puts it back: the page jumps up and
        ;; down.  Scroll by one line instead, as the host itself does.
        (setq-local scroll-conservatively 101
                    scroll-margin 0)
        (unless hint-rows (tt-mirror-native--wrap-settings payload))
        (setq-local truncate-lines (and (not hint-rows) (plist-get payload :truncate))
                    cursor-type (and (plist-get payload :selected)
                                     (not (plist-get snapshot :minibuffer-selected))
                                     'box)
                    header-line-format (plist-get payload :header-line)
                    tab-line-format (plist-get payload :tab-line)
                    mode-line-format
                    (and (plist-get payload :mode-line-present)
                         (append (list (plist-get payload :mode-line))
                                 (and (plist-get payload :selected)
                                      '((:eval (and (boundp 'tt-mirror--local-status)
                                                    tt-mirror--local-status
                                                    (concat " [" tt-mirror--local-status "]"))))))))
        (setq buffer-read-only t)))
    (set-window-buffer window buffer)
    (with-current-buffer buffer
      (let ((row (or (plist-get payload :point-row) 0))
            (column (+ (or (plist-get payload :line-number-width) 0)
                       (or (plist-get payload :point-col) 0))))
        (if held
            (goto-char (cdr tt-mirror-native--held-projection))
          (goto-char (point-min))
          (forward-line row)
          (move-to-column column))
        (set-window-point window (point))
        (set-window-start window (point-min) t)))
    (set-window-parameter window 'tt-mirror-remote-window-id id)
    (with-current-buffer buffer
      (setq-local tt-mirror-native--payload payload)
      (when (and (not held) (fboundp 'tt-mirror-native--restore-draft))
        (tt-mirror-native--restore-draft buffer payload window)))
    (when (fboundp 'tt-mirror-native-input-mode)
      (with-current-buffer buffer (tt-mirror-native-input-mode 1)))
    window))

(defun tt-mirror-native--remote-span (tree axis)
  "Return TREE's remote width or height for AXIS."
  (let ((edges (plist-get tree :edges)))
    (max 1 (- (nth (if (eq axis 'horizontal) 2 3) edges)
              (nth (if (eq axis 'horizontal) 0 1) edges)))))

(defun tt-mirror-native--draw-node (frame window snapshot tree)
  "Recursively embody protocol TREE from SNAPSHOT at local WINDOW on FRAME."
  (if (eq (plist-get tree :type) 'leaf)
      (tt-mirror-native--draw-leaf frame window snapshot tree)
    (let* ((axis (plist-get tree :axis))
           (side (if (eq axis 'horizontal) 'right 'below))
           (children (plist-get tree :children))
           (remaining-window window)
           (last-child (car (last children)))
           (above-hint (car (last children 2)))
           (hint-rows (and (eq axis 'vertical)
                           (eq (plist-get last-child :type) 'leaf)
                           (tt-mirror-native--hint-rows
                            (tt-mirror-native--payload snapshot (plist-get last-child :window-id))
                            window)))
           (remaining-span (apply #'+ (mapcar (lambda (child)
                                                (tt-mirror-native--remote-span child axis))
                                              children))))
      (dolist (child (butlast children))
        (let* ((child-span (tt-mirror-native--remote-span child axis))
               (local-span (if (eq axis 'horizontal)
                               (window-total-width remaining-window)
                             (window-total-height remaining-window)))
               (size (max (if (eq axis 'horizontal) window-min-width
                            window-min-height)
                          (floor (* local-span child-span) remaining-span)))
               ;; The bottom hint needs its local row count, not the host's
               ;; height ratio. Leave a usable window above it.
               (size (if (and hint-rows (eq child above-hint))
                         (max window-min-height
                              (- local-span (max window-min-height (length hint-rows))))
                       size))
               (next (split-window remaining-window size side)))
          (tt-mirror-native--draw-node frame remaining-window snapshot child)
          (setq remaining-window next
                remaining-span (- remaining-span child-span))))
      (if hint-rows
          (tt-mirror-native--draw-leaf frame remaining-window snapshot last-child hint-rows)
        (tt-mirror-native--draw-node frame remaining-window snapshot last-child)))))

(defun tt-mirror-native--buffer-checkpoint (buffer)
  "Return the projection state needed to restore BUFFER after an error."
  (with-current-buffer buffer
    (list buffer (buffer-string) buffer-read-only truncate-lines word-wrap
          truncate-partial-width-windows fringe-indicator-alist buffer-display-table
          header-line-format tab-line-format mode-line-format)))

(defun tt-mirror-native--restore-buffer (checkpoint)
  "Restore one projection buffer from CHECKPOINT."
  (pcase-let ((`(,buffer ,text ,read-only ,truncate ,wrap ,partial ,fringes ,table
                         ,header ,tab ,mode)
               checkpoint))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert text)
          (setq buffer-read-only read-only
                truncate-lines truncate
                word-wrap wrap
                truncate-partial-width-windows partial
                fringe-indicator-alist fringes
                buffer-display-table table
                header-line-format header
                tab-line-format tab
                mode-line-format mode))))))

(defun tt-mirror-native--discard-stale-leaves (frame previous-leaves snapshot)
  "Release dismissed hints in FRAME after successfully drawing SNAPSHOT.
Ordinary leaves can be reused when the host switches frames."
  (let ((current (frame-parameter frame 'tt-mirror-projection-leaves)))
    (dolist (entry previous-leaves)
      (when (and (buffer-live-p (cdr entry))
                 (plist-get (buffer-local-value 'tt-mirror-native--payload (cdr entry)) :hint)
                 (not (tt-mirror-native--payload snapshot (car entry))))
        (setq current (assoc-delete-all (car entry) current))
        (kill-buffer (cdr entry))))
    (set-frame-parameter frame 'tt-mirror-projection-leaves current)))

(defun tt-mirror-native--minibuffer-text (snapshot)
  "Return the visible host bottom-area text from SNAPSHOT."
  (let ((mini (or (plist-get snapshot :minibuffer) ""))
        (echo (or (plist-get snapshot :echo) "")))
    (if (plist-get snapshot :minibuffer-active)
        mini
      (if (string-empty-p echo) mini echo))))

(defun tt-mirror-native--completion-text (snapshot prompt)
  "Return PROMPT with SNAPSHOT's completion rows, each drawn once.
The host's minibuffer text already carries the completion UI's own
candidate rows after the input line, with the host's faces (they are
overlay strings, which the terminal client also draws as they are).  When
PROMPT has those rows it is returned unchanged; the :completion record is
drawn only for a one-line PROMPT."
  (let ((completion (and (not (string-search "\n" prompt))
                         (plist-get snapshot :completion))))
    (pcase (plist-get completion :ui)
      ('rows
       (concat prompt (and (plist-get completion :rows) "\n")
               (string-join (plist-get completion :rows) "\n")))
      ('vertico
       (let* ((index (plist-get completion :index))
              (start (plist-get completion :start))
              (total (plist-get completion :total))
              (groups (plist-get completion :groups))
              (prompt (if (string-match-p "[0-9!*]+/[0-9]+" prompt)
                          prompt
                        (concat prompt (format " %d/%d" (1+ (max -1 index)) total))))
              lines)
         (cl-loop for candidate in (plist-get completion :candidates)
                  for offset from 0 do
                  (dolist (group groups)
                    (when (= (plist-get group :offset) offset)
                      (push (propertize (plist-get group :title) 'face 'shadow)
                            lines)))
                  (let* ((text (concat (or (plist-get candidate :prefix) "")
                                       (or (plist-get candidate :text) "")
                                       (or (plist-get candidate :suffix) "")))
                         (face-offset (length (or (plist-get candidate :prefix) "")))
                         (annotation (plist-get candidate :annotation)))
                    (dolist (span (plist-get candidate :faces))
                      (when (<= (+ face-offset (nth 1 span)) (length text))
                        (add-face-text-property (+ face-offset (nth 0 span))
                                                (+ face-offset (nth 1 span))
                                                (nth 2 span) t text)))
                    (when annotation
                      (setq text (concat text (propertize annotation 'face 'shadow))))
                    (when (= (+ start offset) index)
                      (add-face-text-property 0 (length text) 'highlight t text))
                    (push text lines)))
         (concat prompt (and lines "\n") (string-join (nreverse lines) "\n"))))
      (_ prompt))))

(defun tt-mirror-native--minibuffer-buffer (frame snapshot)
  "Return FRAME's private minibuffer projection buffer for SNAPSHOT."
  (or (frame-parameter frame 'tt-mirror-projection-minibuffer-buffer)
      (let ((buffer
             (generate-new-buffer
              (format " *tt:%s/%s/minibuffer*"
                      (plist-get snapshot :host-id)
                      (plist-get snapshot :frame-id)))))
        (set-frame-parameter frame 'tt-mirror-projection-minibuffer-buffer
                             buffer)
        buffer)))

;; While a projection is attached the phone's own Emacs must not resize the
;; minibuffer window.  Each key typed on the phone runs a local command that
;; clears the echo area, and with `resize-mini-windows' non-nil that shrank
;; the projected Vertico list to one row until the next redraw grew it back:
;; one bounce per C-n (emulator, 2026-12-21).  The height is set explicitly
;; from the snapshot below, so automatic resizing is off until detach.
(defvar tt-mirror-native--saved-resize-mini-windows 'unset
  "Value of `resize-mini-windows' before a projection turned it off.")

(defcustom tt-mirror-native-minibuffer-scale 2.0
  "Text size of a one-line minibuffer or echo message, relative to the frame's.
Joe, 2026-12-29: twice the size, so that what was sent and any error can
be read at a glance on the phone.  It applies to a single line only; a
completion list keeps the frame's size, or ten candidates would take
twenty lines.  1.0 turns it off."
  :type 'number)

(defcustom tt-mirror-native-minibuffer-max-lines 2
  "Most wrapped lines a prompt or message may take at the large size.
Longer text wraps at the frame's ordinary size."
  :type 'integer)

(defcustom tt-mirror-native-minibuffer-foreground "#2ec4b6"
  "Colour of a large one-line message, or nil for the frame's own.
Joe, 2026-12-29: teal or ocean green, \"so that it's visually distinct
from the buttons below\".  Text the host sent with a colour of its own
keeps that colour."
  :type '(choice (const nil) color))

(defcustom tt-mirror-native-minibuffer-large-p
  #'tt-mirror-native-portrait-frame-p
  "Predicate of one FRAME: whether its one-line messages are large and teal.
Joe, 2027-01-01: not on the external screen.  Android Emacs reports one
\"Android device monitor\" for either screen, with a meaningless size, so
the default tells them apart by shape: the phone's own screen is used in
portrait and the external screen is landscape."
  :type 'function
  :group 'tt-mirror)

(defun tt-mirror-native-portrait-frame-p (frame)
  "Non-nil when FRAME is a text frame, or a graphical one taller than wide."
  (or (not (display-graphic-p frame))
      (> (frame-pixel-height frame) (frame-pixel-width frame))))

(defun tt-mirror-native--large-mini-p (frame)
  "Whether one-line messages in FRAME use the large face."
  (and (> tt-mirror-native-minibuffer-scale 1.0)
       (frame-live-p frame)
       (funcall tt-mirror-native-minibuffer-large-p frame)))

(defun tt-mirror-native--mini-face ()
  "The face attributes of a large one-line message."
  (append (list :height tt-mirror-native-minibuffer-scale)
          (and tt-mirror-native-minibuffer-foreground
               (list :foreground tt-mirror-native-minibuffer-foreground))))

(defvar tt-mirror-native--echo-remaps nil
  "Alist (BUFFER . COOKIE) of the face remaps put on the echo area buffers.")

(defun tt-mirror-native--scale-echo-area (on &optional frame)
  "Show the phone's own echo messages at the minibuffer scale when ON.
With FRAME, only when FRAME's messages are large
\(`tt-mirror-native-minibuffer-large-p')."
  (dolist (entry tt-mirror-native--echo-remaps)
    (when (buffer-live-p (car entry))
      (with-current-buffer (car entry)
        (face-remap-remove-relative (cdr entry)))))
  (setq tt-mirror-native--echo-remaps nil)
  (when (and on (> tt-mirror-native-minibuffer-scale 1.0)
             (or (null frame) (tt-mirror-native--large-mini-p frame)))
    (dolist (name '(" *Echo Area 0*" " *Echo Area 1*"))
      (with-current-buffer (get-buffer-create name)
        (push (cons (current-buffer)
                    (apply #'face-remap-add-relative
                           'default (tt-mirror-native--mini-face)))
              tt-mirror-native--echo-remaps)))))

(defun tt-mirror-native--mini-rows (window text)
  "Choose the face for TEXT in the current projection buffer and return its height.
WINDOW already displays the buffer, including the remote cursor."
  (let ((scale tt-mirror-native-minibuffer-scale)
        wrapped)
    (when (and (not truncate-lines)
               (tt-mirror-native--large-mini-p (window-frame window)))
      (setq face-remapping-alist
            `((default ,@(tt-mirror-native--mini-face))))
      ;; Graphical frames can measure the remapped font.  A text frame
      ;; ignores face height, so calculate the scaled width in columns.
      (setq wrapped (if (display-graphic-p (window-frame window))
                        (count-screen-lines nil nil nil window)
                      (max 1 (ceiling (* scale (string-width text))
                                      (max 1 (window-body-width window))))))
      (when (> wrapped (max 1 tt-mirror-native-minibuffer-max-lines))
        (setq face-remapping-alist nil)))
    (cond (truncate-lines (1+ (cl-count ?\n text)))
          ((and face-remapping-alist (not (display-graphic-p (window-frame window))))
           (ceiling (* scale wrapped)))
          (t (max 1 (ceiling (cdr (window-text-pixel-size window))
                             (frame-char-height (window-frame window))))))))

(defun tt-mirror-native--hold-mini-window-size (&optional frame)
  "Turn off automatic minibuffer resizing, remembering the old value.
Also keep the echo area's size in step with FRAME's screen: the frame can
move between the phone and an external screen while attached."
  (when (eq tt-mirror-native--saved-resize-mini-windows 'unset)
    (setq tt-mirror-native--saved-resize-mini-windows resize-mini-windows))
  (let ((large (and (or (null frame) (tt-mirror-native--large-mini-p frame)) t)))
    (unless (eq large (and tt-mirror-native--echo-remaps t))
      (tt-mirror-native--scale-echo-area large frame)))
  (setq resize-mini-windows nil))

(defun tt-mirror-native--release-mini-window-size ()
  "Restore `resize-mini-windows' as it was before the projection."
  (unless (eq tt-mirror-native--saved-resize-mini-windows 'unset)
    (tt-mirror-native--scale-echo-area nil)
    (setq resize-mini-windows tt-mirror-native--saved-resize-mini-windows
          tt-mirror-native--saved-resize-mini-windows 'unset)))

(defun tt-mirror-native--draw-minibuffer (frame snapshot)
  "Draw SNAPSHOT's bottom-area object in FRAME's real minibuffer window."
  (let* ((window (minibuffer-window frame))
         (buffer (tt-mirror-native--minibuffer-buffer frame snapshot))
         (text (tt-mirror-native--completion-text
                snapshot (tt-mirror-native--minibuffer-text snapshot)))
         rows
         (point (and (plist-get snapshot :minibuffer-selected)
                     (plist-get snapshot :minibuffer-point)))
         ;; Vertico's candidate rows are a before-string at the end of the
         ;; input, so the host maps point past them.  Its cursor is shown at
         ;; the end of the input line; a point on the last candidate row
         ;; scrolled the truncated minibuffer sideways off the screen.
         (input-end (and (eq (plist-get (plist-get snapshot :completion) :ui)
                             'vertico)
                         (string-search "\n" text)))
         (point (if (and point input-end) (min point input-end) point)))
    (tt-mirror-native--hold-mini-window-size frame)
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; Snapshot strings already contain safe display substitutions and
        ;; completion affix faces.  Never recover concealed source text here.
        (insert text)
        (remove-overlays nil nil 'tt-mirror-minibuffer-cursor t)
        (when point
          (let* ((position (min (point-max) (1+ point)))
                 (on-character (and (< position (point-max))
                                    (not (eq (char-after position) ?\n))))
                 (overlay (make-overlay (if on-character
                                            position
                                          (max (point-min) (1- position)))
                                        (if on-character (1+ position) position)
                                        nil nil nil)))
            (overlay-put overlay 'tt-mirror-minibuffer-cursor t)
            (if on-character
                (overlay-put overlay 'face 'cursor)
              (overlay-put overlay 'after-string
                           (propertize " " 'face 'cursor)))))
        ;; Android keeps the projected main window selected locally, and an
        ;; inactive real minibuffer does not paint its native cursor.  The
        ;; overlay above embodies the remote cursor without selecting it.
        ;; Wrap a single line at either size; a list stays truncated.
        (setq-local truncate-lines (and (string-search "\n" text) t)
                    cursor-type nil face-remapping-alist nil)
        (setq buffer-read-only t)))
    (set-window-buffer window buffer)
    (with-current-buffer buffer
      (set-window-point window (min (point-max) (1+ (or point 0))))
      (when (or (not truncate-lines)
                (< (save-excursion (goto-char (window-point window))
                                   (current-column))
                   (window-body-width window)))
        (set-window-hscroll window 0))
      (setq rows (tt-mirror-native--mini-rows window text)))
    (condition-case nil
        (fit-window-to-buffer window rows rows)
      (error nil))
    ;; In batch Emacs and some Android builds an inactive minibuffer ignores
    ;; `fit-window-to-buffer'; resizing its dedicated window is supported.
    (let ((difference (- rows (window-total-height window))))
      (unless (zerop difference)
        (condition-case nil
            (window-resize window difference nil t)
          (error nil))))
    ;; If even ordinary text exceeds the frame, keep the remote cursor
    ;; in view.  A subsequent shorter message must start at the top again.
    (with-current-buffer buffer
      (set-window-start
       window (if (and point (not truncate-lines)
                       (> rows (window-body-height window)))
                  (save-excursion
                    ;; At an exact wrap boundary the cursor's after-string
                    ;; can occupy a line of its own beyond the last character.
                    (if (= (window-point window) (point-max))
                        (progn
                          (goto-char (point-min))
                          (vertical-motion (- rows (window-body-height window)) window))
                      (goto-char (window-point window))
                      (vertical-motion (- 1 (window-body-height window)) window))
                    (point))
                (point-min))))))

(defun tt-mirror-native-apply-frame (frame snapshot)
  "Apply validated full SNAPSHOT to dedicated local FRAME.
The previous local window state is saved on first attachment.  Window and
projection-buffer changes are rolled back together if embodiment fails."
  (tt-mirror-model-validate-frame snapshot)
  (unless (frame-live-p frame) (error "tt-mirror: projection frame is dead"))
  (let* ((root (frame-root-window frame))
         (anchor (car (window-list frame 'no-minibuf)))
         (window-checkpoint (window-state-get root t))
         (previous-selected-id
          (frame-parameter frame 'tt-mirror-projection-selected-window-id))
         (previous-selected-buffer
          (cdr (assoc previous-selected-id
                      (frame-parameter frame 'tt-mirror-projection-leaves))))
         (previous-saved (frame-parameter frame 'tt-mirror-saved-window-state))
         (previous-key (frame-parameter frame 'tt-mirror-projection-key))
         (minibuffer-window (minibuffer-window frame))
         (previous-minibuffer-buffer (window-buffer minibuffer-window))
         (hold-mini (eq previous-minibuffer-buffer
                        (car tt-mirror-native--held-projection)))
         (previous-minibuffer-height (window-total-height minibuffer-window))
         (previous-projection-minibuffer
          (frame-parameter frame 'tt-mirror-projection-minibuffer-buffer))
         (minibuffer-checkpoint
          (and (buffer-live-p previous-projection-minibuffer)
               (tt-mirror-native--buffer-checkpoint
                previous-projection-minibuffer)))
         (previous-saved-minibuffer
          (frame-parameter frame 'tt-mirror-saved-minibuffer-buffer))
         (previous-leaves
          (copy-sequence (frame-parameter frame 'tt-mirror-projection-leaves)))
         (hint (seq-some (lambda (payload) (plist-get payload :hint))
                         (plist-get snapshot :windows)))
         (buffer-checkpoints
          (mapcar (lambda (entry)
                    (tt-mirror-native--buffer-checkpoint (cdr entry)))
                  previous-leaves))
         selected-window)
    (condition-case error-data
        (progn
          (tt-mirror-native--apply-default-face
           frame (plist-get snapshot :default-face))
          (when (fboundp 'tt-mirror-native-drafts-reconcile)
            (tt-mirror-native-drafts-reconcile snapshot))
          (delete-other-windows anchor)
          ;; Reserve the minibuffer first. Resizing it after the split would
          ;; take a row from the hint and hide its last entry.
          (when (and hint (not hold-mini))
            (tt-mirror-native--draw-minibuffer frame snapshot))
          (setq root (frame-root-window frame))
          (tt-mirror-native--draw-node frame root snapshot
                                       (plist-get snapshot :tree))
          (let ((selected (plist-get snapshot :selected-window-id)))
            (cond
             (selected
              (setq selected-window
                    (or (seq-find
                         (lambda (window)
                           (equal (window-parameter
                                   window 'tt-mirror-remote-window-id)
                                  selected))
                         (window-list frame 'no-minibuf))
                        (error "tt-mirror: selected projection leaf is absent"))))
             ;; Zone's minibuffer is selected, so no leaf is.  Keep the leaf
             ;; that was selected: left on the first leaf after the redraw,
             ;; the selection hook told Zone to select it, and the rest of a
             ;; C-x b name went into that window's REPL (phone1, 2026-12-20).
             ((and previous-selected-id
                   (plist-get snapshot :minibuffer-selected))
              (setq selected-window
                    (seq-find
                     (lambda (window)
                       (equal (window-parameter
                               window 'tt-mirror-remote-window-id)
                              previous-selected-id))
                     (window-list frame 'no-minibuf))))))
          (when selected-window
            (set-frame-selected-window frame selected-window 'norecord))
          (unless (or hint hold-mini)
            (tt-mirror-native--draw-minibuffer frame snapshot))
          (unless previous-saved
            (set-frame-parameter frame 'tt-mirror-saved-window-state
                                 window-checkpoint))
          (unless previous-saved-minibuffer
            (set-frame-parameter frame 'tt-mirror-saved-minibuffer-buffer
                                 previous-minibuffer-buffer))
          (set-frame-parameter frame 'tt-mirror-projection-key
                               (cons (plist-get snapshot :host-id)
                                     (plist-get snapshot :frame-id)))
          (set-frame-parameter frame 'tt-mirror-projection-selected-window-id
                               (if selected-window
                                   (window-parameter
                                    selected-window 'tt-mirror-remote-window-id)
                                 (plist-get snapshot :selected-window-id)))
          (tt-mirror-native--discard-stale-leaves frame previous-leaves snapshot)
          snapshot)
      (error
       (let ((current-leaves
              (frame-parameter frame 'tt-mirror-projection-leaves)))
         (dolist (entry current-leaves)
           (unless (assoc (car entry) previous-leaves)
             (when (buffer-live-p (cdr entry)) (kill-buffer (cdr entry)))))
         (dolist (checkpoint buffer-checkpoints)
           (tt-mirror-native--restore-buffer checkpoint))
         (set-frame-parameter frame 'tt-mirror-projection-leaves
                              previous-leaves)
         (set-frame-parameter frame 'tt-mirror-projection-key previous-key)
         (set-frame-parameter frame 'tt-mirror-projection-selected-window-id
                              previous-selected-id)
         (set-frame-parameter frame 'tt-mirror-saved-window-state
                              previous-saved)
         (let ((current-minibuffer
                (frame-parameter frame
                                 'tt-mirror-projection-minibuffer-buffer)))
           (when (and (buffer-live-p current-minibuffer)
                      (not (eq current-minibuffer
                               previous-projection-minibuffer)))
             (kill-buffer current-minibuffer)))
         (when minibuffer-checkpoint
           (tt-mirror-native--restore-buffer minibuffer-checkpoint))
         (set-frame-parameter frame 'tt-mirror-projection-minibuffer-buffer
                              previous-projection-minibuffer)
         (set-frame-parameter frame 'tt-mirror-saved-minibuffer-buffer
                              previous-saved-minibuffer)
         (set-window-buffer minibuffer-window previous-minibuffer-buffer)
         (condition-case nil
             (fit-window-to-buffer minibuffer-window
                                   previous-minibuffer-height
                                   previous-minibuffer-height)
           (error nil))
         (let (restored-window)
           (delete-other-windows (car (window-list frame 'no-minibuf)))
           (setq root (frame-root-window frame))
           (window-state-put window-checkpoint root 'safe)
           (dolist (entry previous-leaves)
             (let ((window
                    (seq-find (lambda (candidate)
                                (eq (window-buffer candidate) (cdr entry)))
                              (window-list frame 'no-minibuf))))
               (when window
                 (set-window-parameter window 'tt-mirror-remote-window-id
                                       (car entry)))))
           (when previous-selected-id
             (setq restored-window
                   (seq-find
                    (lambda (candidate)
                      (eq (window-buffer candidate) previous-selected-buffer))
                    (window-list frame 'no-minibuf))))
           (when restored-window
             (set-window-parameter restored-window
                                   'tt-mirror-remote-window-id
                                   previous-selected-id)
             (set-frame-selected-window frame restored-window 'norecord))))
       (signal (car error-data) (cdr error-data))))))

(defun tt-mirror-native-detach-frame (&optional frame)
  "Detach projection FRAME and restore its saved local window state."
  (interactive)
  (let* ((frame (or frame (selected-frame)))
         (saved (frame-parameter frame 'tt-mirror-saved-window-state))
         (leaves (frame-parameter frame 'tt-mirror-projection-leaves))
         (saved-mini
          (frame-parameter frame 'tt-mirror-saved-minibuffer-buffer))
         (projection-mini
          (frame-parameter frame 'tt-mirror-projection-minibuffer-buffer)))
    (when saved
      (with-selected-frame frame
        (window-state-put saved (frame-root-window frame) 'safe)))
    (dolist (entry leaves)
      (when (buffer-live-p (cdr entry)) (kill-buffer (cdr entry))))
    (when (buffer-live-p saved-mini)
      (set-window-buffer (minibuffer-window frame) saved-mini))
    (when (buffer-live-p projection-mini) (kill-buffer projection-mini))
    (set-frame-parameter frame 'tt-mirror-saved-window-state nil)
    (set-frame-parameter frame 'tt-mirror-projection-leaves nil)
    (set-frame-parameter frame 'tt-mirror-projection-key nil)
    (set-frame-parameter frame 'tt-mirror-projection-selected-window-id nil)
    (set-frame-parameter frame 'tt-mirror-projection-minibuffer-buffer nil)
    (set-frame-parameter frame 'tt-mirror-saved-minibuffer-buffer nil)
    (tt-mirror-native--release-mini-window-size)
    frame))

(provide 'tt-mirror-native-frame)

;;; tt-mirror-native-frame.el ends here
