;;; tt-mirror-model.el --- Pure host/frame/window projection model -*- lexical-binding: t -*-

;;; Commentary:
;; Surface-independent validation and state application for tt-mirror's D2
;; protocol.  This file knows nothing about Android frames or renderer buffers.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defun tt-mirror-model--tree-leaves (tree)
  "Return the leaf ids in protocol TREE, or signal on a malformed node."
  (pcase (plist-get tree :type)
    ('leaf
     (let ((id (plist-get tree :window-id)))
       (unless (stringp id) (error "tt-mirror: leaf has no window id"))
       (list id)))
    ('split
     (let ((axis (plist-get tree :axis))
           (children (plist-get tree :children)))
       (unless (and (memq axis '(horizontal vertical))
                    (listp children) (> (length children) 1))
         (error "tt-mirror: malformed split node"))
       (apply #'append (mapcar #'tt-mirror-model--tree-leaves children))))
    (_ (error "tt-mirror: unknown window-tree node"))))

(defun tt-mirror-model-validate-frame (snapshot)
  "Validate one full frame SNAPSHOT and return it.
Validation is structural and surface-independent; no state is mutated."
  (let* ((host (plist-get snapshot :host-id))
         (frame (plist-get snapshot :frame-id))
         (tree (plist-get snapshot :tree))
         (windows (plist-get snapshot :windows))
         (selected (plist-get snapshot :selected-window-id))
         (leaf-ids (tt-mirror-model--tree-leaves tree))
         (window-ids (mapcar (lambda (window) (plist-get window :id)) windows)))
    (unless (and (stringp host) (not (string-empty-p host))
                 (stringp frame) (not (string-empty-p frame)))
      (error "tt-mirror: snapshot lacks host/frame identity"))
    (unless (and (listp windows)
                 (cl-every (lambda (window)
                             (and (stringp (plist-get window :id))
                                  (stringp (plist-get window :buffer-id))))
                           windows)
                 (= (length window-ids) (length (delete-dups (copy-sequence window-ids)))))
      (error "tt-mirror: duplicate or malformed window identity"))
    (unless (equal (sort (copy-sequence leaf-ids) #'string<)
                   (sort (copy-sequence window-ids) #'string<))
      (error "tt-mirror: tree leaves and window payloads differ"))
    (unless (or (null selected) (member selected window-ids))
      (error "tt-mirror: selected window is absent"))
    snapshot))

(defun tt-mirror-model-apply-frame (state snapshot)
  "Return a new model STATE with full frame SNAPSHOT applied atomically.
STATE is not mutated.  A validation error leaves the caller's value intact."
  (tt-mirror-model-validate-frame snapshot)
  (let* ((next (copy-tree (or state (list :hosts nil))))
         (host-id (plist-get snapshot :host-id))
         (frame-id (plist-get snapshot :frame-id))
         (hosts (plist-get next :hosts))
         (host (copy-tree (cdr (assoc host-id hosts))))
         (frames (plist-get host :frames)))
    (setq frames (cons (cons frame-id (copy-tree snapshot))
                       (assoc-delete-all frame-id frames)))
    (setq host (plist-put host :frames frames))
    (setq hosts (cons (cons host-id host) (assoc-delete-all host-id hosts)))
    (plist-put next :hosts hosts)))

(defun tt-mirror-model--source-offset (entry position)
  "Return the display character offset for POSITION in one source ENTRY."
  (let ((source (aref entry 0)) (shown 0))
    (catch 'found
      (cl-loop for i from 2 below (length entry)
               for span = (aref entry i)
               for offset = (aref span 0)
               for size = (aref span 1)
               for kind = (aref span 3)
               do (cl-incf source (- offset shown))
               do (when (or (< position source)
                            (and (= position source)
                                 (not (memq kind '(prefix before before-continuation after)))))
                    (throw 'found (+ offset (- position source))))
               do (cl-incf source (aref span 2))
               do (setq shown (+ offset size))
               do (when (< position source) (throw 'found shown))
               ;; An after-string leaves point at its leading edge unless
               ;; the same anchor also has a before-string.
               do (when (and (eq kind 'after) (= position source)
                             (not (and (< (1+ i) (length entry))
                                       (eq (aref (aref entry (1+ i)) 3) 'before))))
                    (throw 'found offset)))
      (+ shown (- position source)))))

(defun tt-mirror-model-source-to-cell (leaf position)
  "Return (ROW COLUMN) for Zone POSITION in LEAF, or nil outside the picture.
Both coordinates are zero-based, excluding the line-number gutter."
  (when (integerp position)
    (let (cell)
      (cl-loop for entry in (plist-get leaf :positions)
               for text in (plist-get leaf :rows)
               for ending in (plist-get leaf :row-ends)
               for row from 0
               for start = (aref entry 0)
               for end = (+ start (aref entry 1))
               when (and (<= start position end)
                         (not (and (= position end) (memq ending '(soft clipped))))
                         (not (and (= position start) (> (length entry) 2)
                                   (eq (aref (aref entry 2) 3) 'after-continuation))))
               do (setq cell (list row (string-width
                                        (substring text 0 (tt-mirror-model--source-offset entry position))))))
      cell)))

(defun tt-mirror-model-cell-to-source (leaf row column &optional direction)
  "Return the nearest source edge to ROW and COLUMN in LEAF.
At a tie, DIRECTION equal to backward chooses the earlier edge.  Otherwise
choose the later one.  A synthetic string maps to its anchor throughout."
  (when (and (natnump row) (natnump column))
    (when-let* ((entry (nth row (plist-get leaf :positions)))
                (text (nth row (plist-get leaf :rows))))
      (let ((source (aref entry 0)) (shown 0) (width 0)
            (ending (nth row (plist-get leaf :row-ends)))
            (end (+ (aref entry 0) (aref entry 1)))
            best distance)
        (cl-labels ((offer (pos offset)
                      (let ((d (abs (- column offset))))
                        (when (and (not (and (eq ending 'clipped) (= pos end)))
                                   (or (not distance) (< d distance)
                                       (and (= d distance) (not (eq direction 'backward)))))
                          (setq best pos distance d))))
                    (plain (stop)
                      (while (< shown stop)
                        (cl-incf width (char-width (aref text shown)))
                        (cl-incf shown)
                        (cl-incf source)
                        (offer source width))))
          (offer source 0)
          (cl-loop for i from 2 below (length entry)
                   for span = (aref entry i)
                   do (plain (aref span 0))
                   do (let ((left width)
                            (right (+ shown (aref span 1))))
                        (cl-incf width (string-width (substring text shown right)))
                        (setq shown right)
                        (cl-incf source (aref span 2))
                        ;; A wrap or affix can move the far edge of a hidden
                        ;; run to a different cell. Keep only the positions
                        ;; sharing this one.
                        (cond ((and (eq (aref span 3) 'hidden)
                                    (or (and (= source end)
                                             (memq ending '(soft clipped)))
                                        (/= shown (tt-mirror-model--source-offset entry source))))
                               (offer (1- source) width))
                              ((or (> (aref span 2) 0) (> column left))
                               (offer source width)))))
          (plain (+ shown (- end source)))
          best)))))

(provide 'tt-mirror-model)

;;; tt-mirror-model.el ends here
