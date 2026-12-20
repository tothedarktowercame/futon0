;;; test-line-mode.el --- Host line grant checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'tt-mirror-host)
(require 'futon4a-together)

(defconst tt-line-test-client "11111111111111111111111111111111")
(defconst tt-line-test-viewer "22222222222222222222222222222222")

(ert-deftest tt-line-mode-is-enabled-by-default ()
  (should (default-value 'tt-mirror-line-mode-enabled)))

(defmacro tt-line-test-with-region (&rest body)
  "Run BODY with an agent-style input region displayed in a window."
  (declare (indent 0))
  `(let* ((buffer (generate-new-buffer " *tt-line-test*"))
          (window (selected-window))
          (old-buffer (window-buffer window))
          (tt-mirror-line-mode-enabled t)
          (tt-mirror--keyboard-owner tt-line-test-client)
          (tt-mirror--line-grant nil)
          (tt-mirror--line-ended nil)
          (tt-mirror--window-ids nil)
          (tt-mirror--identity-counter 0))
     (unwind-protect
         (progn
           (set-window-buffer window buffer)
           (with-current-buffer buffer
             (insert "prompt> abc")
             (setq-local agent-chat--input-start (copy-marker 9))
             (goto-char (point-max)))
           (set-window-point window (with-current-buffer buffer (point-max)))
           (let* ((window-id (tt-mirror--protocol-id
                              window 'tt-mirror--window-ids "w"))
                  (region (tt-mirror--window-input-region window))
                  (revision (plist-get region :revision)))
             ,@body))
       (when (fboundp 'tt-mirror--line-end)
         (tt-mirror--line-end 'test-cleanup))
       (set-window-buffer window old-buffer)
       (kill-buffer buffer))))

(ert-deftest tt-line-host-grants-and-applies-id-operation ()
  (tt-line-test-with-region
    (should (tt-mirror--line-begin
             tt-line-test-client
             (list :window window-id :revision revision)))
    (let ((grant-id (plist-get tt-mirror--line-grant :id)))
      (should (tt-mirror--line-apply
               tt-line-test-client
               `(:grant ,grant-id
                 :point 3
                 :op ((op . "insert") (id "phone" 4) (after "host" 2)
                      (text . "X") (attrs (author . "phone"))))))
      (should (equal (with-current-buffer buffer (buffer-string))
                     "prompt> abXc")))))

(ert-deftest tt-line-host-does-not-publish-display-masked-input ()
  (with-temp-buffer
    (insert "secret")
    (add-text-properties (point-min) (point-max) '(display "*"))
    (goto-char (point-max))
    (cl-letf (((symbol-function 'minibufferp) (lambda (&optional _) t))
              ((symbol-function 'minibuffer-prompt-end)
               (lambda () (point-min))))
      (should-not (tt-mirror--input-region)))))

(ert-deftest tt-line-host-prunes-unpublished-protocol-identities ()
  (let* ((frame (selected-frame))
         (window (selected-window))
         (shown (window-buffer window))
         (hidden (generate-new-buffer " *tt-hidden-id*"))
         (tt-mirror--frame-ids `((,frame . "f1")))
         (tt-mirror--window-ids `((,window . "w1") (dead . "w2")))
         (tt-mirror--buffer-ids `((,shown . "b1") (,hidden . "b2"))))
    (unwind-protect
        (progn
          (tt-mirror--prune-protocol-ids frame)
          (should (equal tt-mirror--frame-ids `((,frame . "f1"))))
          (should (equal tt-mirror--window-ids `((,window . "w1"))))
          (should (equal tt-mirror--buffer-ids `((,shown . "b1")))))
      (kill-buffer hidden))))

(ert-deftest tt-line-host-refuses-viewer-and-stale-revision ()
  (tt-line-test-with-region
    (should-not (tt-mirror--line-begin
                 tt-line-test-viewer
                 (list :window window-id :revision revision)))
    (should-not (tt-mirror--line-begin
                 tt-line-test-client
                 (list :window window-id :revision "stale")))
    (should-not tt-mirror--line-grant)))

(ert-deftest tt-line-host-competing-edit-ends-grant ()
  (tt-line-test-with-region
    (tt-mirror--line-begin tt-line-test-client
                           (list :window window-id :revision revision))
    (let ((grant-id (plist-get tt-mirror--line-grant :id)))
      (add-hook 'before-change-functions #'tt-mirror--line-before-change)
      (unwind-protect
          (with-current-buffer buffer
            (goto-char 10)
            (insert "H"))
        (remove-hook 'before-change-functions #'tt-mirror--line-before-change))
      (should-not tt-mirror--line-grant)
      (should (equal (plist-get tt-mirror--line-ended :id) grant-id))
      (should (eq (plist-get tt-mirror--line-ended :reason) 'host-edit)))))

(ert-deftest tt-line-host-change-outside-grant-does-not-end-it ()
  (tt-line-test-with-region
    (tt-mirror--line-begin tt-line-test-client
                           (list :window window-id :revision revision))
    (add-hook 'before-change-functions #'tt-mirror--line-before-change)
    (unwind-protect
        (with-current-buffer buffer
          (goto-char (point-min))
          (insert "outside "))
      (remove-hook 'before-change-functions #'tt-mirror--line-before-change))
    (should tt-mirror--line-grant)))

;;; test-line-mode.el ends here
