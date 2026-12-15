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

(provide 'tt-mirror-model)

;;; tt-mirror-model.el ends here
