;;; test-frame-keys.el --- Local frame shortcut dispatch -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'tt-mirror-terminal)

(ert-deftest tt-mirror-native-binds-both-spellings-of-all-frame-keys ()
  (dotimes (i 9)
    (let* ((n (1+ i))
           (map tt-mirror-native-input-mode-map)
           (meta (kbd (format "C-M-%d" n))))
      (dolist (key (list meta (kbd (format "ESC C-%d" n))))
        (should (eq (lookup-key map key) #'tt-mirror-select-host-frame)))
      (should (= (tt-mirror-frame-key-number (aref meta 0)) n)))))

(ert-deftest tt-mirror-frame-shortcuts-do-not-send-to-an-old-host-or-as-a-viewer ()
  (let* ((proc (make-pipe-process :name "tt-frame-shortcut-test" :noquery t))
         (tt-mirror--connection proc)
         (tt-mirror--input-connection proc)
         (tt-mirror--connected t)
         (tt-mirror--keyboard-role 'keyboard)
         (tt-mirror-last-snapshot '(:frame-id "old-host"))
         sent)
    (unwind-protect
        (cl-letf (((symbol-function 'tt-mirror--send-bytes-now)
                   (lambda (bytes) (push bytes sent) t)))
          (should-error (tt-mirror-select-host-frame 2) :type 'user-error)
          (should-not sent)
          (setq tt-mirror-last-snapshot '(:frame-id "owned" :frame-number 1)
                tt-mirror--keyboard-role 'viewer)
          (should-error (tt-mirror-select-host-frame 2) :type 'user-error)
          (should-not sent)
          (setq tt-mirror--keyboard-role 'keyboard)
          ;; Direct relay callers also must not forward the raw digit.
          (tt-mirror-send-event (aref (kbd "C-M-2") 0))
          (should (equal sent '("\e[9777;2~"))))
      (delete-process proc))))

;;; test-frame-keys.el ends here
