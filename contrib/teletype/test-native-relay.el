;;; test-native-relay.el --- Checks for tt-native-relay -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'tt-native-relay)

(ert-deftest tt-native-relay-edit-events ()
  (let (edited)
    (cl-letf (((symbol-function 'tt-native-relay--edit-event)
               (lambda (event) (push event edited))))
      (with-temp-buffer
        (tt-native-relay-mode 1)
        (let ((last-command-event ?a))
          (tt-native-relay-self-insert 2))
        (tt-native-relay-delete-backward 1)
        (tt-native-relay-return)
        (should (equal (nreverse edited) '(97 97 127 return)))))))

(ert-deftest tt-native-relay-falls-back-during-handover ()
  (let (sent)
    (cl-letf (((symbol-function 'tt-mirror--line-edit-event) (lambda (_event) nil))
              ((symbol-function 'tt-mirror-send-event)
               (lambda (event) (push event sent)))
              ((symbol-function 'tt-native-relay--sync-point) #'ignore))
      (tt-native-relay--edit-event 'return)
      (should (equal sent '(return))))))

(ert-deftest tt-native-relay-keeps-draft-local-until-return ()
  (let ((tt-native-relay-idle-handover nil)
        (tt-mirror--line-edit-timer (run-at-time 60 nil #'ignore)))
    (unwind-protect
        (cl-letf (((symbol-function 'tt-mirror--line-edit-event)
                   (lambda (_event) t))
                  ((symbol-function 'tt-native-relay--sync-point) #'ignore))
          (tt-native-relay--edit-event ?H)
          (should-not tt-mirror--line-edit-timer))
      (when (timerp tt-mirror--line-edit-timer)
        (cancel-timer tt-mirror--line-edit-timer)))))

(ert-deftest tt-native-relay-local-edit-does-not-touch-failed-transport ()
  "Insertion and deletion stay local even when every transport send fails."
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-mirror-last-snapshot
         '(:input-region (:kind comint :text "" :point 0 :revision "r"))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (erase-buffer))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-min))
          (cl-letf (((symbol-function 'tt-mirror-send-event)
                     (lambda (&rest _) (error "transport must not be touched")))
                    ((symbol-function 'tt-mirror--send-event-now)
                     (lambda (&rest _) (error "transport must not be touched")))
                    ((symbol-function 'tt-native-relay--sync-point) #'ignore))
            (tt-native-relay--edit-event ?H)
            (should (equal (buffer-string) "H"))
            (tt-native-relay--edit-event (aref (kbd "DEL") 0))
            (should (equal (buffer-string) ""))))
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-matching-host-text-ends-handover-before-ack ()
  (let ((tt-mirror--line-edit
         '(:text "complete" :revision "old" :commit-n 12))
        cancelled)
    (cl-letf (((symbol-function 'tt-mirror--snapshot-input-region)
               (lambda (&optional _snap)
                 '(:text "complete" :revision "new")))
              ((symbol-function 'tt-mirror--cancel-line-edit)
               (lambda () (setq cancelled t tt-mirror--line-edit nil))))
      (tt-mirror--line-edit-reconcile '(:acked 11))
      (should cancelled)
      (should-not tt-mirror--line-edit))))

(ert-deftest tt-native-relay-repaint-replaces-previous-local-text ()
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-mirror-last-snapshot
         '(:input-region (:kind comint :text "" :point 0 :revision "r"))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (erase-buffer))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-min))
          (should (tt-mirror--start-line-edit))
          (tt-mirror--line-edit-apply '(:insert . 97))
          (tt-mirror--line-edit-apply '(:insert . 98))
          (should (equal (buffer-string) "ab"))
          (should (equal (plist-get tt-mirror--line-edit :painted) "ab")))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (tt-mirror--cancel-line-edit))))

(ert-deftest tt-native-relay-script-events ()
  (let (edited)
    (cl-letf (((symbol-function 'tt-native-relay--edit-event)
               (lambda (event) (push event edited))))
      (with-temp-buffer
        (setq tt-native-relay--typing-queue (string-to-list "ab\bc\n")
              tt-native-relay--typing-mode 'relay)
        (while tt-native-relay--typing-queue
          (tt-native-relay--type-next))
        (should (equal (nreverse edited) '(97 98 127 99 return)))))))

(ert-deftest tt-native-relay-script-modes ()
  (let (sent)
    (cl-letf (((symbol-function 'tt-native-relay--connected-p) (lambda () t))
              ((symbol-function 'tt-mirror-send-event)
               (lambda (event) (push event sent))))
      (with-temp-buffer
        (setq tt-native-relay--typing-queue (string-to-list "ab")
              tt-native-relay--typing-mode 'native)
        (while tt-native-relay--typing-queue (tt-native-relay--type-next))
        (should (equal (buffer-string) "ab"))
        (should-not sent))
      (with-temp-buffer
        (setq tt-native-relay--typing-queue (string-to-list "cd")
              tt-native-relay--typing-mode 'mirror)
        (while tt-native-relay--typing-queue (tt-native-relay--type-next))
        (should (equal (buffer-string) ""))
        (should (equal (nreverse sent) '(99 100)))))))

(ert-deftest tt-native-relay-script-keeps-originating-buffer ()
  (let ((target (generate-new-buffer " *tt-native-relay-target*")))
    (unwind-protect
        (progn
          (setq tt-native-relay--typing-buffer target
                tt-native-relay--typing-mode 'native
                tt-native-relay--typing-queue '(97))
          (with-temp-buffer (tt-native-relay--type-next))
          (should (equal (with-current-buffer target (buffer-string)) "a")))
      (kill-buffer target))))

(ert-deftest tt-native-relay-wpm-interval ()
  (let (delay repeat)
    (cl-letf (((symbol-function 'tt-native-relay--connected-p) (lambda () t))
              ((symbol-function 'run-at-time)
               (lambda (time interval _function &rest _args)
                 (setq delay time repeat interval)
                 'fake-timer))
              ((symbol-function 'tt-native-relay-stop-typing) #'ignore))
      (tt-native-relay-type-text "hello" 120 'relay)
      (should (= delay 0))
      (should (= repeat 0.1)))))

(ert-deftest tt-native-relay-global-mode-owns-only-relay-buffer ()
  (unwind-protect
      (let ((base (get-buffer-create tt-native-relay-view-buffer-name)))
          (with-current-buffer base
            (setq tt-mirror--buffer-input-mode t))
          (cl-letf (((symbol-function 'tt-native-relay--connected-p)
                     (lambda () t)))
            (tt-native-relay-global-mode 1)
            (let ((view (get-buffer tt-native-relay-view-buffer-name)))
              (should tt-native-relay-global-mode)
              (should (eq (buffer-base-buffer view) base))
              (should (buffer-local-value 'tt-native-relay-mode view))
              (should-not (buffer-local-value 'tt-mirror--buffer-input-mode view)))
            (with-temp-buffer (should-not tt-native-relay-mode))
            (tt-native-relay-global-mode -1)
            (should (eq (get-buffer tt-native-relay-view-buffer-name) base))
            (should (buffer-local-value 'tt-mirror--buffer-input-mode base))))
    (tt-native-relay-global-mode -1)
    (when-let* ((buffer (get-buffer tt-native-relay-view-buffer-name)))
      (kill-buffer buffer))))

(ert-deftest tt-native-relay-global-mode-rolls-back-without-connection ()
  (cl-letf (((symbol-function 'tt-native-relay--connected-p) (lambda () nil)))
    (should-error (tt-native-relay-global-mode 1) :type 'user-error)
    (should-not tt-native-relay-global-mode)))

(provide 'test-native-relay)
;;; test-native-relay.el ends here
