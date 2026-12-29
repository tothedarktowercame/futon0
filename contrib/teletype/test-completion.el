;;; test-completion.el --- Structured completion checks -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'tt-mirror-host)

(ert-deftest tt-mirror-vertico-completion-record ()
  (if-let* ((dir "/home/joe/.emacs-graph/straight/build/vertico/")
            ((file-directory-p dir)))
      (progn
        (add-to-list 'load-path dir)
        (require 'vertico)
        (with-temp-buffer
          (setq-local vertico--input "desc"
                      vertico--candidates '("describe-one" "describe-two" "other")
                      vertico--index 0 vertico--total 3 vertico--scroll 0
                      vertico--metadata nil)
          (cl-letf (((symbol-function 'minibuffer-window-active-p) (lambda (_) t))
                    ((symbol-function 'window-buffer) (lambda (_) (current-buffer)))
                    ((symbol-function 'window-height) (lambda (_) 1)))
            (let ((first (tt-mirror--completion nil 'mini '("M-x desc" nil))))
              (should (> (plist-get first :total) 1))
              (should (= (plist-get first :index) 0))
              (should (string-match-p "desc"
                                      (plist-get (car (plist-get first :candidates))
                                                 :text)))
              (setq vertico--index 1)
              (should (= (plist-get (tt-mirror--completion
                                     nil 'mini '("M-x desc" nil)) :index) 1))
              (setq vertico--input nil)
              (should-not (tt-mirror--completion nil 'mini '("M-x desc" nil)))))))
    (ert-skip "SKIP: Vertico straight build directory missing")))

(ert-deftest tt-mirror-completion-fallback-rows ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'minibuffer-window-active-p) (lambda (_) t))
              ((symbol-function 'window-buffer) (lambda (_) (current-buffer)))
              ((symbol-function 'window-height) (lambda (_) 3)))
      (should (equal (tt-mirror--completion nil 'mini '("prompt\none\ntwo" nil))
                     '(:ui rows :rows ("one" "two")))))))

;; The host's :minibuffer text includes Vertico's candidate overlay (since
;; futon0 31238265); the native client must not draw the list a second time,
;; and keeps the host's copy because it carries the host's faces.
(ert-deftest tt-mirror-native-completion-drawn-once ()
  (require 'tt-mirror-native-frame)
  (let* ((mini (concat "3/3 Switch to buffer: sc\n"
                       (propertize "scratch" 'face 'font-lock-keyword-face)
                       "  12 Lisp\nscores.org  40 Org"))
         (record (list :ui 'vertico :total 2 :index 0 :start 0
                       :candidates
                       (list (list :text "scratch" :annotation "  12 Lisp")
                             (list :text "scores.org" :annotation "  40 Org"))))
         (count (lambda (needle text)
                  (let ((n 0) (start 0))
                    (while (string-match (regexp-quote needle) text start)
                      (setq n (1+ n) start (match-end 0)))
                    n))))
    (let ((text (tt-mirror-native--completion-text
                 (list :minibuffer mini :completion record) mini)))
      (should (= 1 (funcall count "scratch" text)))
      (should (= 1 (funcall count "scores.org" text)))
      (should (= 3 (length (split-string text "\n"))))
      ;; The host's face on the candidate survives.
      (should (eq (get-text-property (string-search "scratch" text) 'face text)
                  'font-lock-keyword-face)))
    (should (equal (tt-mirror-native--completion-text
                    (list :completion '(:ui rows :rows ("one" "two")))
                    "prompt\none\ntwo")
                   "prompt\none\ntwo"))
    ;; A one-line prompt (a host that sends no overlay rows) gets the record.
    (let ((text (tt-mirror-native--completion-text
                 (list :completion record) "Switch to buffer: sc")))
      (should (= 1 (funcall count "scratch" text)))
      (should (= 3 (length (split-string text "\n")))))))

;; The host maps point past Vertico's candidate rows; the cursor belongs at
;; the end of the input line, and the window must not be scrolled sideways.
(ert-deftest tt-mirror-native-completion-cursor-on-input-line ()
  (require 'tt-mirror-native-frame)
  (let* ((mini (concat "2/2 Switch to buffer: sc\nscratch\n"
                       (make-string 300 ?x)))
         (snapshot (list :host-id "h" :frame-id "f1" :minibuffer mini
                         :minibuffer-active t :minibuffer-selected t
                         :minibuffer-point (length mini)
                         :completion (list :ui 'vertico :total 2 :index 0
                                           :start 0 :candidates nil)))
         (frame (selected-frame))
         (window (minibuffer-window frame)))
    (unwind-protect
        (progn
          (tt-mirror-native--draw-minibuffer frame snapshot)
          (with-current-buffer (window-buffer window)
            (should (= (line-number-at-pos (window-point window)) 1))
            (should (= (window-hscroll window) 0))
            (let ((cursor (seq-find
                           (lambda (ov) (overlay-get ov 'tt-mirror-minibuffer-cursor))
                           (overlays-in (point-min) (point-max)))))
              (should cursor)
              (should (= (line-number-at-pos (overlay-start cursor)) 1)))))
      (tt-mirror-native--release-mini-window-size))))

;; Joe 2026-12-29: a one-line minibuffer is drawn at twice the size; a
;; completion list keeps the frame's size.
(ert-deftest tt-mirror-native-minibuffer-scale ()
  (require 'tt-mirror-native-frame)
  (let ((tt-mirror-native-minibuffer-scale 2.0))
    (should (= (tt-mirror-native--mini-scale "sent 76 words") 2.0))
    (should (= (tt-mirror-native--mini-scale "M-x\none\ntwo") 1.0))
    ;; 13 characters at double width fit 60 columns: one wrapped line, two tall.
    (should (= (tt-mirror-native--mini-rows "sent 76 words" 60 2.0) 2))
    ;; 40 characters need 80 columns of 60: two wrapped lines, four tall.
    (should (= (tt-mirror-native--mini-rows (make-string 40 ?x) 60 2.0) 4))
    (should (= (tt-mirror-native--mini-rows "" 60 2.0) 2))
    ;; 100 characters would need four wrapped lines; two are shown.
    (should (= (tt-mirror-native--mini-rows (make-string 100 ?x) 60 2.0) 4))
    (let ((tt-mirror-native-minibuffer-max-lines 1))
      (should (= (tt-mirror-native--mini-rows (make-string 100 ?x) 60 2.0) 2)))
    (should (= (tt-mirror-native--mini-rows "a\nb\nc" 60 1.0) 3)))
  (let ((tt-mirror-native-minibuffer-scale 1.0))
    (should (= (tt-mirror-native--mini-scale "sent 76 words") 1.0)))
  ;; Drawn: the projection buffer carries the remap for one line only.
  (let* ((tt-mirror-native-minibuffer-scale 2.0)
         (frame (selected-frame))
         (window (minibuffer-window frame))
         (snap (lambda (text) (list :host-id "h" :frame-id "f2" :minibuffer ""
                                    :echo text :minibuffer-active nil))))
    (unwind-protect
        (progn
          (tt-mirror-native--draw-minibuffer frame (funcall snap "sent 76 words"))
          (with-current-buffer (window-buffer window)
            (should (equal face-remapping-alist
                           '((default :height 2.0 :foreground "#2ec4b6"))))
            (should-not truncate-lines))
          (tt-mirror-native--draw-minibuffer frame (funcall snap "one\ntwo"))
          (with-current-buffer (window-buffer window)
            (should-not face-remapping-alist)
            (should truncate-lines)))
      (tt-mirror-native--release-mini-window-size))))

(provide 'test-completion)
;;; test-completion.el ends here
