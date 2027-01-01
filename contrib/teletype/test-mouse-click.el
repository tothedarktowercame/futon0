;;; test-mouse-click.el --- Mouse clicks reach Zone once -*- lexical-binding: t; -*-
(require 'ert)
(require 'tt-mirror-terminal)

;; phone2, 2027-01-01: on an external screen each mouse click arrived as
;; down-mouse-1 then mouse-1, both were sent as a press and release, and Zone
;; saw a double click that selected a word.
(ert-deftest tt-mirror-mouse-click-sends-one-press-and-release ()
  (save-window-excursion
    (let ((buffer (get-buffer-create "*tt-mirror*"))
          sent)
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) buffer)
            (with-current-buffer buffer (erase-buffer) (insert (make-string 400 ?x)))
            (cl-letf (((symbol-function 'tt-mirror--send-bytes-now)
                       (lambda (bytes) (push bytes sent)))
                      ((symbol-function 'posn-col-row) (lambda (_posn) '(4 . 2))))
              (let ((posn (list (selected-window) 1 (cons 0 0) 0)))
                (tt-mirror--mouse-event (list 'down-mouse-1 posn))
                (tt-mirror--mouse-event (list 'mouse-1 posn))))
            (should (= (length sent) 1))
            (let ((edges (window-edges (selected-window))))
              (should (equal (car sent)
                             (format "\e[<0;%d;%dM\e[<0;%d;%dm"
                                     (+ 5 (nth 0 edges)) (+ 3 (nth 1 edges))
                                     (+ 5 (nth 0 edges)) (+ 3 (nth 1 edges)))))))
        (kill-buffer buffer)))))
