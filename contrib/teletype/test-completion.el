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

(provide 'test-completion)
;;; test-completion.el ends here
