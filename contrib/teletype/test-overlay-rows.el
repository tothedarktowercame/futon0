;;; test-overlay-rows.el --- Overlay strings in window snapshots -*- lexical-binding: t; -*-
(require 'ert)
(require 'tt-mirror-host)

(ert-deftest tt-mirror-overlay-before-string-follows-window-at-point ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (insert "REPL> input")
      (let* ((shown (selected-window))
             (other (split-window-below))
             (pos 7)
             (preview (make-overlay pos pos))
             (foreign (make-overlay pos pos)))
        (dolist (w (list shown other))
          (set-window-buffer w (current-buffer))
          (set-window-start w (point-min))
          (set-window-point w pos))
        (overlay-put preview 'window shown)
        (overlay-put preview 'before-string
                     (propertize "ghost " 'face '(:foreground "#8899aa")))
        (overlay-put foreign 'window other)
        (overlay-put foreign 'before-string "foreign ")
        (let* ((snapshot (tt-mirror-snapshot (selected-frame)))
               (shown-snapshot (car (plist-get snapshot :windows)))
               (other-snapshot (cadr (plist-get snapshot :windows)))
               (row (car (plist-get shown-snapshot :rows))))
          (should (equal row "REPL> ghost input"))
          (should (equal (plist-get (get-text-property 6 'face row) :foreground)
                         "#8899aa"))
          (should (= 12 (plist-get shown-snapshot :point-col)))
          (should (equal (car (plist-get other-snapshot :rows))
                         "REPL> foreign input")))))))

(ert-deftest tt-mirror-overlay-multiline-before-string-keeps-point-after-preview ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (insert "old\nREPL> ")
      (let* ((w (selected-window)) (pos (point-max))
             (ov (make-overlay pos pos)))
        (set-window-buffer w (current-buffer))
        (set-window-start w (point-min))
        (set-window-point w pos)
        (overlay-put ov 'window w)
        (overlay-put ov 'before-string "ghost\nmore\n")
        (let ((snapshot (tt-mirror--window w)))
          (should (equal (plist-get snapshot :rows) '("old" "REPL> ghost" "more" "")))
          (should (equal (plist-get snapshot :point-row) 3))
          (should (equal (plist-get snapshot :point-col) 0)))))))

(ert-deftest tt-mirror-overlay-after-string-is-global-and-keeps-point-before-it ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (insert "abc\n")
      (let* ((shown (selected-window)) (other (split-window-below))
             (ov (make-overlay 2 3))
             (tail (make-overlay (point-max) (point-max))))
        (dolist (w (list shown other))
          (set-window-buffer w (current-buffer))
          (set-window-start w (point-min))
          (set-window-point w 3))
        (overlay-put ov 'face '(:foreground "#445566"))
        (overlay-put ov 'after-string "!\n+")
        (overlay-put tail 'before-string "tail")
        (dolist (w (list shown other))
          (let* ((snapshot (tt-mirror--window w))
                 (rows (plist-get snapshot :rows)))
            (should (equal rows '("ab!" "+c" "tail")))
            (should (equal (plist-get (get-text-property 2 'face (car rows)) :foreground)
                           "#445566"))
            (should (equal (plist-get snapshot :point-row) 0))
            (should (equal (plist-get snapshot :point-col) 2))))))))

;;; test-overlay-rows.el ends here

(ert-deftest tt-mirror-rows-line-numbers-match-absolute-count ()
  ;; Row numbers are counted from the window's first line, not from the top
  ;; of the buffer for every row; the values must be the same.
  (with-temp-buffer
    (dotimes (i 300) (insert (format "line %d\n" (1+ i))))
    (setq-local display-line-numbers t)
    (save-window-excursion
      (switch-to-buffer (current-buffer))
      (goto-char (point-min)) (forward-line 104)
      (set-window-start (selected-window)
                        (save-excursion (goto-char (point-min))
                                        (forward-line 99) (point)))
      (narrow-to-region (save-excursion (goto-char (point-min))
                                        (forward-line 50) (point))
                        (point-max))
      (let* ((result (tt-mirror--rows (selected-window)))
             (numbers (delq nil (copy-sequence (nth 3 result)))))
        (should (equal (car numbers) '(100 . nil)))
        (should (member '(105 . t) numbers))
        (should (equal (mapcar #'car numbers)
                       (number-sequence 100 (+ 99 (length numbers)))))))))

(ert-deftest tt-mirror-line-number-cache-follows-edits ()
  (with-temp-buffer
    (insert "a\nb\nc\n")
    (should (= (tt-mirror--line-number-cached 5) 3))
    (should (= (tt-mirror--line-number-cached 5) 3))
    ;; A line inserted above moves the same position's text down one line.
    (goto-char (point-min)) (insert "x\n")
    (should (= (tt-mirror--line-number-cached 7) 4))
    (should (= (tt-mirror--line-number-cached 3) 2))))
