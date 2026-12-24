;;; test-wrap-marks.el --- Host wrap marks and native painting -*- lexical-binding: t; -*-
(require 'ert)
(require 'tt-mirror-host)
(require 'tt-mirror-native-frame)

(ert-deftest tt-mirror-window-reports-only-host-appended-wrap-marks ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let* ((window (selected-window))
             (long (make-string (+ 8 (window-body-width window)) ?a)))
        (setq-local truncate-lines nil word-wrap nil)
        (insert long "\nliteral\\\n" long)
        (set-window-buffer window (current-buffer))
        (set-window-start window (point-min))
        (set-window-point window (point-min))
        (let* ((snapshot (tt-mirror--window window))
               (rows (plist-get snapshot :rows)))
          (should (equal (nth 2 rows) "literal\\"))
          (should (equal (cl-loop for row in rows for index from 0
                                  when (string-suffix-p "\\" row) collect index)
                         '(0 2 3)))
          (should (equal (plist-get snapshot :wrapped-rows) '(0 3))))))))

(ert-deftest tt-mirror-native-hides-only-listed-wrap-marks ()
  (save-window-excursion
    (let* ((frame (selected-frame))
           (window (frame-root-window frame))
           (rows '("wrapped\\\\" "literal\\"))
           (payload (list :id "wrap-test" :rows rows))
           (snapshot (list :host-id "h" :frame-id "f" :windows
                           (list (cons :wrapped-rows (cons '(0) payload)))))
           (node '(:window-id "wrap-test")))
      (unwind-protect
          (progn
            (tt-mirror-native--draw-leaf frame window snapshot node)
            (with-current-buffer (window-buffer window)
              (should (equal (buffer-string) (string-join rows "\n")))
              (goto-char (point-min))
              (end-of-line)
              (should (equal (get-text-property (1- (point)) 'display) ""))
              (should-not (get-text-property (- (point) 2) 'display))
              (should-not (get-text-property (point) 'display))
              (should-not (get-text-property (1- (point-max)) 'display)))
            (should-not (get-text-property (1- (length (car rows))) 'display (car rows)))
            ;; Redrawing the same leaf from an older host removes the paint
            ;; property, not the backslash or any other part of the row.
            (tt-mirror-native--draw-leaf frame window
                                         (plist-put snapshot :windows (list payload)) node)
            (with-current-buffer (window-buffer window)
              (should (equal (buffer-string) (string-join rows "\n")))
              (should-not (text-property-not-all (point-min) (point-max) 'display nil))))
        (let ((buffer (cdr (assoc "wrap-test" (frame-parameter
                                               frame 'tt-mirror-projection-leaves)))))
          (when (buffer-live-p buffer) (kill-buffer buffer))
          (set-frame-parameter frame 'tt-mirror-projection-leaves
                               (assoc-delete-all "wrap-test" (frame-parameter
                                                              frame 'tt-mirror-projection-leaves))))))))

;;; test-wrap-marks.el ends here
