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
;; futon0 31238265); the native client must not draw the list a second time.
(ert-deftest tt-mirror-native-completion-drawn-once ()
  (require 'tt-mirror-native-frame)
  (let* ((mini "3/3 Switch to buffer: sc\nscratch  12 Lisp\nscores.org  40 Org")
         (vertico (list :minibuffer mini
                        :completion
                        (list :ui 'vertico :total 2 :index 0 :start 0
                              :candidates
                              (list (list :text "scratch" :annotation "  12 Lisp")
                                    (list :text "scores.org" :annotation "  40 Org")))))
         (rows (list :minibuffer "prompt\none\ntwo"
                     :completion '(:ui rows :rows ("one" "two"))))
         (count (lambda (needle text)
                  (let ((n 0) (start 0))
                    (while (string-match (regexp-quote needle) text start)
                      (setq n (1+ n) start (match-end 0)))
                    n))))
    (let ((text (tt-mirror-native--completion-text vertico mini)))
      (should (= 1 (funcall count "scratch" text)))
      (should (= 1 (funcall count "scores.org" text)))
      (should (string-prefix-p "3/3 Switch to buffer: sc\n" text))
      (should (= 3 (length (split-string text "\n")))))
    (should (equal (tt-mirror-native--completion-text rows "prompt\none\ntwo")
                   "prompt\none\ntwo"))
    ;; No record: the host text is drawn unchanged.
    (should (equal (tt-mirror-native--completion-text '(:minibuffer "a\nb") "a\nb")
                   "a\nb"))))

(provide 'test-completion)
;;; test-completion.el ends here
