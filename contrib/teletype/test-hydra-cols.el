;;; test-hydra-cols.el --- Projecting a bottom hint window -*- lexical-binding: t; -*-

(require 'ert)
(require 'tt-mirror-host)
(require 'tt-mirror-native-frame)

(defconst tt-hydra-test-cells
  '(("PERCEIVE" "BELIEVE" "EVALUATE" "SELECT" "ACT" "OTHER")
    ("! ㊩ report-problem" "c 🈯 clarify" "n 🈲 constrain" "p ㊭ propose" "s 🈸 ask-action" "g ㊥ gist")
    ("e 🈖 explain" "f ㊟ qualify" "x 🈕 extend" "i ㊝ prioritize" "u 🈰 continue" ". 🈳 unresolved")
    ("r ㊢ report" "a ㊣ approve" "h ㊫ explore" "j 🈘 redirect" "v ㊬ verify" ", ㊡ subprompt")
    ("" "d 🈚 disagree" "" "z 🈝 defer" "" "")
    ("" "o ㊮ collect" "" "l ㊯ delegate" "" "")
    ("" "t 🈹 retract" "" "w 🈡 withdraw" "" "")))

(defun tt-hydra-test-hint ()
  "Build the same display gutters as the mark menu, without a Hydra dependency."
  (concat "Choose a mark\n\n"
          (mapconcat
           (lambda (cells)
             (let ((offsets '(23 40 58 77 96)))
               (concat (car cells)
                       (mapconcat (lambda (cell)
                                    (concat (propertize " " 'display `(space :align-to ,(pop offsets)))
                                            (propertize cell 'face '(:foreground "#445566"))))
                                  (cdr cells) ""))))
           tt-hydra-test-cells "\n")
          "\n\nq quit"))

(defun tt-hydra-test-snapshots ()
  "Capture an ordinary input window and the same window with a dedicated LV leaf."
  (save-window-excursion
    (delete-other-windows)
    (let ((tt-mirror--host-id "hint-test")
          (tt-mirror--window-ids nil)
          (tt-mirror--buffer-ids nil)
          (tt-mirror--frame-ids nil)
          (tt-mirror--identity-counter 0)
          (frame (selected-frame))
          (input (generate-new-buffer " *hint-input*"))
          (hint (generate-new-buffer " *LV*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) input)
            (with-current-buffer input
              (insert "prompt> draft")
              (setq-local agent-chat--input-start (copy-marker 9)
                          truncate-lines t))
            (set-window-point (selected-window) 14)
            (let* ((plain (tt-mirror-snapshot frame))
                   (lv (split-window (selected-window) -11 'below)))
              (set-window-buffer lv hint)
              (with-current-buffer hint
                (insert (tt-hydra-test-hint))
                (goto-char (point-min))
                (setq-local mode-line-format nil header-line-format nil
                            window-size-fixed t truncate-lines t))
              (set-window-dedicated-p lv t)
              (list plain (tt-mirror-snapshot frame))))
        (kill-buffer hint)
        (kill-buffer input)))))

(defmacro tt-hydra-test-project (&rest body)
  "Apply snapshots to a private projection, measuring a 57-column body."
  (declare (indent 0))
  `(save-window-excursion
     (let* ((frame (selected-frame))
            (snapshots (tt-hydra-test-snapshots))
            (plain (car snapshots))
            (active (cadr snapshots))
            (original-width (symbol-function 'window-body-width)))
       (unwind-protect
           (cl-letf (((symbol-function 'window-body-width)
                      (lambda (&rest args) (min 57 (apply original-width args)))))
             ,@body)
         (tt-mirror-native-detach-frame frame)))))

(ert-deftest tt-hydra-snapshot-includes-every-cell ()
  (let* ((snap (cadr (tt-hydra-test-snapshots)))
         (lv (cadr (plist-get snap :windows)))
         (rows (plist-get (plist-get lv :hint) :rows)))
    (should (equal (plist-get lv :buffer) " *LV*"))
    (should (equal (seq-filter (lambda (row) (> (length row) 1)) rows)
                   tt-hydra-test-cells))
    (should (equal (plist-get (get-text-property 0 'face (cadar (cddr rows)))
                              :foreground)
                   "#445566"))
    (should (plist-get lv :rows))
    (should (plist-get lv :truncate))))

(ert-deftest tt-hydra-phone-shows-every-cell ()
  (tt-hydra-test-project
    (tt-mirror-native-apply-frame frame plain)
    (tt-mirror-native-apply-frame frame active)
    (let* ((case-fold-search nil)
           (input (selected-window))
           (lv (next-window input 'no-minibuf))
           (text (with-current-buffer (window-buffer lv) (buffer-string)))
           (rows (split-string text "\n")))
      (should (equal (window-parameter input 'tt-mirror-remote-window-id)
                     (plist-get active :selected-window-id)))
      (should (>= (window-body-height input) 2))
      (should (<= (length rows) (window-body-height lv)))
      (should (cl-every (lambda (row) (< (string-width row) 57)) rows))
      (dolist (cell (apply #'append tt-hydra-test-cells))
        (unless (string-empty-p cell)
          (should (= (length (split-string text (regexp-quote cell))) 2)))))))

(ert-deftest tt-hydra-ordinary-window-keeps-its-rows-and-truncation ()
  (tt-hydra-test-project
    (tt-mirror-native-apply-frame frame plain)
    (let ((input (window-buffer)))
      (should-not (plist-member (car (plist-get plain :windows)) :hint))
      (should (buffer-local-value 'truncate-lines input))
      (should (equal (with-current-buffer input (buffer-string)) "prompt> draft"))
      (tt-mirror-native-apply-frame frame active)
      (should (eq input (window-buffer)))
      (should (buffer-local-value 'truncate-lines input))
      (should (equal (with-current-buffer input (buffer-string)) "prompt> draft"))
      (should-not (buffer-local-value 'truncate-lines
                                     (window-buffer (next-window nil 'no-minibuf))))
      ;; An older host sends only the drawn rows. Keep its rendering.
      (let* ((lv (cadr (plist-get active :windows)))
             (drawn (string-join (plist-get lv :rows) "\n")))
        (plist-put lv :hint nil)
        (tt-mirror-native-apply-frame frame active)
        (with-current-buffer (window-buffer (next-window nil 'no-minibuf))
          (should truncate-lines)
          (should (equal (buffer-string) drawn)))))))

(ert-deftest tt-hydra-dismissal-restores-the-previous-layout ()
  (tt-hydra-test-project
    (tt-mirror-native-apply-frame frame plain)
    (let ((height (window-body-height)) (input (window-buffer)))
      (tt-mirror-native-apply-frame frame active)
      (let* ((lv (next-window nil 'no-minibuf))
             (hint (window-buffer lv))
             (reflowed (> (window-body-height lv) 11)))
        (tt-mirror-native-apply-frame frame plain)
        (should (one-window-p t))
        (should (eq (window-buffer) input))
        (should (= (window-body-height) height))
        (should-not (buffer-live-p hint))
        (should reflowed)))))
