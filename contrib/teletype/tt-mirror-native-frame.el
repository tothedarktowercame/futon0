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

(defun tt-mirror-native-apply-frame (frame snapshot)
  "Apply validated full SNAPSHOT to dedicated local FRAME.
The previous local window state is saved on first attachment."
  (tt-mirror-model-validate-frame snapshot)
  (unless (frame-live-p frame) (error "tt-mirror: projection frame is dead"))
  (unless (frame-parameter frame 'tt-mirror-saved-window-state)
    (set-frame-parameter frame 'tt-mirror-saved-window-state
                         (window-state-get (frame-root-window frame) t)))
  (set-frame-parameter frame 'tt-mirror-projection-key
                       (cons (plist-get snapshot :host-id)
                             (plist-get snapshot :frame-id)))
  (with-selected-frame frame
    (delete-other-windows (frame-root-window frame))
    (tt-mirror-native--draw-node frame (frame-root-window frame) snapshot
                                 (plist-get snapshot :tree))
    (let ((selected (plist-get snapshot :selected-window-id)))
      (when selected
        (select-window
         (or (seq-find (lambda (window)
                         (equal (window-parameter window
                                                  'tt-mirror-remote-window-id)
                                selected))
                       (window-list frame 'no-minibuf))
             (error "tt-mirror: selected projection leaf is absent"))))))
  snapshot)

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
