;;; test-preview-target.el --- Voxterm preview targeting  -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'tt-mirror-host)

(declare-function voxterm--target-window "voxterm")

(defun tt-mirror-test--preview-target (visible attached)
  "Return the advised stub's window and the window it should use.
VISIBLE is whether the mirror shows the target buffer.  ATTACHED is t,
`no-frame' or `dead-process'.  Only the desk window and Voxterm are stubbed."
  (save-window-excursion
    (with-temp-buffer
      (let* ((target (current-buffer))
             (different (generate-new-buffer " *tt-preview-other*"))
             (mirror (selected-window))
             (desk 'tt-preview-desk-window)
             (proc (make-pipe-process :name "tt-preview-test" :noquery t))
             (tt-mirror--frame (unless (eq attached 'no-frame) (window-frame mirror)))
             (tt-mirror--phoneclient proc)
             (live-p (symbol-function 'window-live-p))
             (frame-of (symbol-function 'window-frame))
             (buffer-of (symbol-function 'window-buffer))
             (after-load-alist (copy-tree after-load-alist)))
        (unwind-protect
            (progn
              (set-window-buffer mirror (if visible target different))
              (when (eq attached 'dead-process) (delete-process proc))
              (cl-letf (((symbol-function 'voxterm--target-window) (lambda () desk))
                        ((symbol-function 'window-live-p)
                         (lambda (w) (or (eq w desk) (funcall live-p w))))
                        ((symbol-function 'window-frame)
                         (lambda (w) (if (eq w desk) 'tt-preview-desk-frame (funcall frame-of w))))
                        ((symbol-function 'window-buffer)
                         (lambda (&optional w) (if (eq w desk) target (funcall buffer-of w)))))
                ;; Run the production deferred registration on this stub.
                (cl-progv '(features) (list (remq 'voxterm features))
                  (provide 'voxterm)
                  (should (advice-member-p 'tt-mirror--voxterm-prefer-mirror
                                           'voxterm--target-window))
                  (cons (voxterm--target-window)
                        (if (and visible (eq attached t)) mirror desk)))))
          (when (process-live-p proc) (delete-process proc))
          (kill-buffer different))))))

(ert-deftest tt-mirror-preview-prefers-attached-window-on-the-same-buffer ()
  (pcase-let ((`(,actual . ,expected) (tt-mirror-test--preview-target t t)))
    (should (eq actual expected))))

(ert-deftest tt-mirror-preview-does-not-change-buffer ()
  (pcase-let ((`(,actual . ,expected) (tt-mirror-test--preview-target nil t)))
    (should (eq actual expected))))

(ert-deftest tt-mirror-preview-keeps-voxterm-target-when-detached ()
  (dolist (condition '(no-frame dead-process))
    (ert-info ((symbol-name condition))
      (pcase-let ((`(,actual . ,expected) (tt-mirror-test--preview-target t condition)))
        (should (eq actual expected))))))

;;; test-preview-target.el ends here
