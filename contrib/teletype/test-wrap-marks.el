;;; test-wrap-marks.el --- Host wrap marks and native painting -*- lexical-binding: t; -*-
(require 'ert)
(require 'disp-table)
(require 'tt-mirror-host)
(require 'tt-mirror-native-frame)
(require 'tt-mirror-terminal)

(ert-deftest tt-mirror-granted-draft-wraps-like-zone ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let* ((frame (selected-frame))
             (window (selected-window))
             (tt-mirror--native-frame frame)
             (tt-mirror--host-id "wrap-host")
             (tt-mirror--window-ids nil)
             (tt-mirror--buffer-ids nil)
             (tt-mirror--frame-ids nil)
             (tt-mirror-native-drafts-enabled nil)
             (tt-mirror--rga-line nil)
             (tt-mirror-last-snapshot nil)
             (prompt "agent> ")
             (draft (concat (make-string (- (window-body-width window) 15) ?a)
                            " sentence continues here"))
             base full)
        (setq-local word-wrap t truncate-lines nil)
        (set-window-buffer window (current-buffer))
        (insert prompt)
        (setq-local agent-chat--input-start (copy-marker (point)))
        (set-window-point window (point))
        (setq base (tt-mirror-snapshot frame))
        (insert draft)
        (set-window-point window (point))
        (setq full (tt-mirror-snapshot frame))
        (unwind-protect
            (let* ((payload (car (plist-get full :windows)))
                   (rows (plist-get payload :rows))
                   (expected (mapcar (lambda (row) (string-remove-suffix "\\" row)) rows)))
              (should (plist-get payload :wrapped-rows))
              (tt-mirror-native-apply-frame frame full)
              (with-current-buffer (window-buffer window)
                (goto-char (point-min))
                (should (equal (get-text-property (1- (line-end-position)) 'display) ""))
                (should (equal (split-string (buffer-string) "\n") rows)))
              (tt-mirror-native-apply-frame frame base)
              (setq tt-mirror-last-snapshot base
                    tt-mirror--rga-line
                    (list :window (plist-get payload :id) :text "" :point 0))
              (tt-mirror--rga-restore t)
              (tt-mirror--rga-paint-change "" draft (length draft) (list 0 0 (length draft)))
              (with-current-buffer (window-buffer window)
                (should (equal (buffer-string) (concat prompt draft)))
                (goto-char (point-min))
                (let (actual)
                  (while (not (eobp))
                    (let ((start (point)))
                      (vertical-motion 1 window)
                      (should (> (point) start))
                      (push (buffer-substring-no-properties start (point)) actual)))
                  (should (equal (nreverse actual) expected)))
                (should (plist-get (car (plist-get base :windows)) :word-wrap))
                (should word-wrap)
                (should (equal (cdr (assq 'continuation fringe-indicator-alist)) '(nil nil)))
                (should (eq (display-table-slot buffer-display-table 'wrap) ?\s))))
          (tt-mirror-native-detach-frame frame))))))

(ert-deftest tt-mirror-granted-draft-wraps-under-the-line-number-gutter ()
  ;; With line numbers on, Zone's continuation rows start after the gutter.
  ;; The grant paints the line locally; its rows must break where Zone's do.
  ;; Batch Emacs does not lay out the line-number gutter, so this runs in a
  ;; real terminal: emacs -nw -Q -L . -l ert -l test-wrap-marks.el.
  (skip-unless (not noninteractive))
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let* ((frame (selected-frame))
             (window (selected-window))
             (tt-mirror--native-frame frame)
             (tt-mirror--host-id "wrap-host")
             (tt-mirror--window-ids nil)
             (tt-mirror--buffer-ids nil)
             (tt-mirror--frame-ids nil)
             (tt-mirror-native-drafts-enabled nil)
             (tt-mirror--rga-line nil)
             (tt-mirror-last-snapshot nil)
             (prompt "agent> ")
             (draft (mapconcat #'identity
                               (make-list (window-body-width window)
                                          "ab")
                               " "))
             base full)
        (setq-local word-wrap t truncate-lines nil)
        (display-line-numbers-mode 1)
        (set-window-buffer window (current-buffer))
        (insert prompt)
        (setq-local agent-chat--input-start (copy-marker (point)))
        (set-window-point window (point))
        (setq base (tt-mirror-snapshot frame))
        (insert draft)
        (set-window-point window (point))
        (setq full (tt-mirror-snapshot frame))
        (unwind-protect
            (let* ((payload (car (plist-get full :windows)))
                   (width (plist-get payload :line-number-width))
                   (rows (mapcar (lambda (row) (string-remove-suffix "\\" row))
                                 (plist-get payload :rows))))
              (should (> width 0))
              (should (> (length rows) 2))
              (tt-mirror-native-apply-frame frame base)
              (setq tt-mirror-last-snapshot base
                    tt-mirror--rga-line
                    (list :window (plist-get payload :id) :text "" :point 0))
              (tt-mirror--rga-restore t)
              (tt-mirror--rga-paint-change "" draft (length draft) (list 0 0 (length draft)))
              (with-current-buffer (window-buffer window)
                (should (equal wrap-prefix (make-string width ?\s)))
                (goto-char (point-min))
                (let (actual)
                  (while (not (eobp))
                    (let ((start (point)))
                      (vertical-motion 1 window)
                      (should (> (point) start))
                      (push (buffer-substring-no-properties start (point)) actual)))
                  (setq actual (nreverse actual))
                  ;; The first row carries the painted gutter; the rest are
                  ;; Zone's continuation rows, text only.
                  (should (equal (substring (car actual) width) (car rows)))
                  (should (equal (cdr actual) (cdr rows))))))
          (tt-mirror-native-detach-frame frame))))))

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
