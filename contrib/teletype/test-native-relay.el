;;; test-native-relay.el --- Checks for tt-native-relay -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'tt-native-relay)

(ert-deftest tt-native-relay-edit-events ()
  (let (sent)
    (cl-letf (((symbol-function 'tt-native-relay--connected-p) (lambda () t))
              ((symbol-function 'tt-mirror-send-event)
               (lambda (event) (push event sent))))
      (with-temp-buffer
        (tt-native-relay-mode 1)
        (let ((last-command-event ?a))
          (tt-native-relay-self-insert 2))
        (tt-native-relay-delete-backward 1)
        (tt-native-relay-return)
        (should (equal (buffer-string) "a\n"))
        (should (equal (nreverse sent) '(97 97 backspace return)))))))

(ert-deftest tt-native-relay-script-events ()
  (let (sent)
    (cl-letf (((symbol-function 'tt-native-relay--connected-p) (lambda () t))
              ((symbol-function 'tt-mirror-send-event)
               (lambda (event) (push event sent))))
      (with-temp-buffer
        (setq tt-native-relay--typing-queue (string-to-list "ab\bc\n")
              tt-native-relay--typing-mode 'relay)
        (while tt-native-relay--typing-queue
          (tt-native-relay--type-next))
        (should (equal (buffer-string) "ac\n"))
        (should (equal (nreverse sent) '(97 98 backspace 99 return)))))))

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
  (let ((tt-native-relay-buffer-name "*tt-native-relay-test-global*"))
    (unwind-protect
        (cl-letf (((symbol-function 'tt-native-relay--connected-p)
                   (lambda () t)))
          (tt-native-relay-global-mode 1)
          (should tt-native-relay-global-mode)
          (should (buffer-local-value 'tt-native-relay-mode
                                      (get-buffer tt-native-relay-buffer-name)))
          (with-temp-buffer (should-not tt-native-relay-mode))
          (tt-native-relay-global-mode -1)
          (should-not
           (buffer-local-value 'tt-native-relay-mode
                               (get-buffer tt-native-relay-buffer-name))))
      (tt-native-relay-global-mode -1)
      (when-let* ((buffer (get-buffer tt-native-relay-buffer-name)))
        (kill-buffer buffer)))))

(ert-deftest tt-native-relay-global-mode-rolls-back-without-connection ()
  (cl-letf (((symbol-function 'tt-native-relay--connected-p) (lambda () nil)))
    (should-error (tt-native-relay-global-mode 1) :type 'user-error)
    (should-not tt-native-relay-global-mode)))

(provide 'test-native-relay)
;;; test-native-relay.el ends here
