;;; tt-mirror-native-frame.el --- Native frame embodiment for tt-mirror -*- lexical-binding: t -*-

;;; Commentary:
;; D2 embodiment: map one validated remote frame to one ordinary local Emacs
;; frame.  Every remote leaf gets a real local window and a private projection
;; buffer.  Transport and model validation remain in `tt-mirror-model.el'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'tt-mirror-model)

(defvar tt-mirror-native-frame-enabled nil
  "Non-nil permits snapshots to update an explicitly attached local frame.")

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

(defun tt-mirror-native--draw-leaf (frame window snapshot node)
  "Draw leaf NODE from SNAPSHOT in local WINDOW on FRAME."
  (let* ((id (plist-get node :window-id))
         (payload (or (tt-mirror-native--payload snapshot id)
                      (error "tt-mirror: missing payload for %s" id)))
         (buffer (tt-mirror-native--projection-buffer frame snapshot payload)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (mapconcat #'identity (plist-get payload :rows) "\n"))
        (setq-local truncate-lines (plist-get payload :truncate)
                    header-line-format (plist-get payload :header-line)
                    tab-line-format (plist-get payload :tab-line)
                    mode-line-format (and (plist-get payload :mode-line-present)
                                          (plist-get payload :mode-line)))
        (setq buffer-read-only t)))
    (set-window-buffer window buffer)
    (with-current-buffer buffer
      (let ((row (or (plist-get payload :point-row) 0))
            (column (or (plist-get payload :point-col) 0)))
        (goto-char (point-min))
        (forward-line row)
        (move-to-column column)
        (set-window-point window (point))
        (set-window-start window (point-min) t)))
    (set-window-parameter window 'tt-mirror-remote-window-id id)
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
               (next (split-window remaining-window size side)))
          (tt-mirror-native--draw-node frame remaining-window snapshot child)
          (setq remaining-window next
                remaining-span (- remaining-span child-span))))
      (tt-mirror-native--draw-node frame remaining-window snapshot
                                   (car (last children))))))

(defun tt-mirror-native--buffer-checkpoint (buffer)
  "Return the projection state needed to restore BUFFER after an error."
  (with-current-buffer buffer
    (list buffer (buffer-string) buffer-read-only truncate-lines
          header-line-format tab-line-format mode-line-format)))

(defun tt-mirror-native--restore-buffer (checkpoint)
  "Restore one projection buffer from CHECKPOINT."
  (pcase-let ((`(,buffer ,text ,read-only ,truncate ,header ,tab ,mode)
               checkpoint))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert text)
          (setq buffer-read-only read-only
                truncate-lines truncate
                header-line-format header
                tab-line-format tab
                mode-line-format mode))))))

(defun tt-mirror-native--discard-stale-leaves (frame previous-leaves)
  "Remove FRAME projection buffers absent from its new leaf registry.
PREVIOUS-LEAVES is the registry from before the successful update."
  (let ((current (frame-parameter frame 'tt-mirror-projection-leaves)))
    (dolist (entry previous-leaves)
      (unless (assoc (car entry) current)
        (when (buffer-live-p (cdr entry)) (kill-buffer (cdr entry)))))))

(defun tt-mirror-native-apply-frame (frame snapshot)
  "Apply validated full SNAPSHOT to dedicated local FRAME.
The previous local window state is saved on first attachment.  Window and
projection-buffer changes are rolled back together if embodiment fails."
  (tt-mirror-model-validate-frame snapshot)
  (unless (frame-live-p frame) (error "tt-mirror: projection frame is dead"))
  (let* ((root (frame-root-window frame))
         (window-checkpoint (window-state-get root t))
         (previous-selected-id
          (window-parameter (frame-selected-window frame)
                            'tt-mirror-remote-window-id))
         (previous-selected-buffer (window-buffer (frame-selected-window frame)))
         (previous-saved (frame-parameter frame 'tt-mirror-saved-window-state))
         (previous-key (frame-parameter frame 'tt-mirror-projection-key))
         (previous-leaves
          (copy-sequence (frame-parameter frame 'tt-mirror-projection-leaves)))
         (buffer-checkpoints
          (mapcar (lambda (entry)
                    (tt-mirror-native--buffer-checkpoint (cdr entry)))
                  previous-leaves)))
    (condition-case error-data
        (progn
          (with-selected-frame frame
            (delete-other-windows root)
            (tt-mirror-native--draw-node frame root snapshot
                                         (plist-get snapshot :tree))
            (let ((selected (plist-get snapshot :selected-window-id)))
              (when selected
                (select-window
                 (or (seq-find
                      (lambda (window)
                        (equal (window-parameter
                                window 'tt-mirror-remote-window-id)
                               selected))
                      (window-list frame 'no-minibuf))
                     (error "tt-mirror: selected projection leaf is absent"))))))
          (unless previous-saved
            (set-frame-parameter frame 'tt-mirror-saved-window-state
                                 window-checkpoint))
          (set-frame-parameter frame 'tt-mirror-projection-key
                               (cons (plist-get snapshot :host-id)
                                     (plist-get snapshot :frame-id)))
          (tt-mirror-native--discard-stale-leaves frame previous-leaves)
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
         (set-frame-parameter frame 'tt-mirror-saved-window-state
                              previous-saved)
         (with-selected-frame frame
           (delete-other-windows root)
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
             (let ((window
                    (seq-find
                     (lambda (candidate)
                       (eq (window-buffer candidate) previous-selected-buffer))
                     (window-list frame 'no-minibuf))))
               (when window
                 (set-window-parameter window 'tt-mirror-remote-window-id
                                       previous-selected-id)
                 (select-window window))))))
       (signal (car error-data) (cdr error-data))))))

(defun tt-mirror-native-detach-frame (&optional frame)
  "Detach projection FRAME and restore its saved local window state."
  (interactive)
  (let* ((frame (or frame (selected-frame)))
         (saved (frame-parameter frame 'tt-mirror-saved-window-state))
         (leaves (frame-parameter frame 'tt-mirror-projection-leaves)))
    (when saved
      (with-selected-frame frame
        (window-state-put saved (frame-root-window frame) 'safe)))
    (dolist (entry leaves)
      (when (buffer-live-p (cdr entry)) (kill-buffer (cdr entry))))
    (set-frame-parameter frame 'tt-mirror-saved-window-state nil)
    (set-frame-parameter frame 'tt-mirror-projection-leaves nil)
    (set-frame-parameter frame 'tt-mirror-projection-key nil)
    frame))

(provide 'tt-mirror-native-frame)

;;; tt-mirror-native-frame.el ends here
