;;; test-pinch.el --- Native phone font pinch checks -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'ert)
(require 'tt-mirror-terminal)

(defun tt-mirror-test--pinch-event (ratio diff)
  ;; Emacs 30.2, touch-screen.el:1179,1213–1242; the POSN belongs to
  ;; the selected projection window, and both pan deltas are zero.
  (list 'touchscreen-pinch
        (list (selected-window) nil '(12 . 12) 0 nil nil nil nil nil nil)
        ratio 0 0 diff))

(defmacro tt-mirror-test--with-pinch (&rest body)
  `(let ((height 100) (writes nil) (timers nil)
         (touch-screen-aux-tool nil)
         (tt-mirror--pinch-gesture nil)
         (tt-mirror--pinch-height nil)
         (tt-mirror--pinch-timer nil))
     (cl-letf (((symbol-function 'face-attribute)
                (lambda (face attr &rest _)
                  (should (equal (list face attr) '(default :height)))
                  height))
               ((symbol-function 'set-face-attribute)
                (lambda (face frame attr value)
                  (should (equal (list face frame attr) '(default nil :height)))
                  (push value writes)
                  (setq height value)))
               ((symbol-function 'run-at-time)
                (lambda (delay repeat command &rest args)
                  (should (= delay 0.1))
                  (should-not repeat)
                  (push (cons command args) timers)
                  'pending-timer)))
       ,@body)))

(ert-deftest tt-mirror-pinch-out-and-in-use-gesture-start-height ()
  (tt-mirror-test--with-pinch
   (let ((touch-screen-aux-tool (vector 'out)))
     (tt-mirror-font-pinch (tt-mirror-test--pinch-event 1.15 0.15))
     (tt-mirror-font-pinch (tt-mirror-test--pinch-event 1.25 0.10))
     (should (= height 100))
     (should (= 1 (length timers)))
     (let ((callback (pop timers))) (apply (car callback) (cdr callback)))
     (should (= height 125))
     ;; A later burst in the SAME gesture still uses the starting height.
     (tt-mirror-font-pinch (tt-mirror-test--pinch-event 1.40 0.15))
     (let ((callback (pop timers))) (apply (car callback) (cdr callback)))
     (should (= height 140)))
   (let ((touch-screen-aux-tool (vector 'in)))
     (tt-mirror-font-pinch (tt-mirror-test--pinch-event 0.95 -0.05))
     (tt-mirror-font-pinch (tt-mirror-test--pinch-event 0.80 -0.15)))
   ;; The tool is gone before the timer fires; retain the trailing update.
   (let ((callback (pop timers))) (apply (car callback) (cdr callback)))
   (should (= height 112))
   (should (equal writes '(112 140 125)))
   (should-not timers)))

(ert-deftest tt-mirror-pinch-keeps-floor-and-skips-redundant-face-writes ()
  (tt-mirror-test--with-pinch
   (let ((touch-screen-aux-tool (vector 'in)))
     (tt-mirror-font-pinch (tt-mirror-test--pinch-event 0.50 -0.50))
     (let ((callback (pop timers))) (apply (car callback) (cdr callback)))
     (should (= height 60))
     (tt-mirror-font-pinch (tt-mirror-test--pinch-event 0.20 -0.30))
     (let ((callback (pop timers))) (apply (car callback) (cdr callback)))
     (should (= height 60))
     (should (equal writes '(60)))
     ;; Recover to the original baseline, not to a ratio of the clamped face.
     (tt-mirror-font-pinch (tt-mirror-test--pinch-event 1.0 0.80))
     (let ((callback (pop timers))) (apply (car callback) (cdr callback)))
     (should (= height 100)))))

(ert-deftest tt-mirror-pinch-binding-never-forwards ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (tt-mirror-native-input-mode 1)
      (let ((global (current-global-map)) (forwarded nil))
        (unwind-protect
            (progn
              ;; If the explicit binding is missing, make even a global
              ;; fall-through hit the forwarding tripwire.
              (use-global-map (copy-keymap global))
              (define-key (current-global-map) [touchscreen-pinch] #'tt-mirror-type)
              (tt-mirror-test--with-pinch
               (cl-letf (((symbol-function 'tt-mirror-type)
                          (lambda () (interactive) (push 'type forwarded)
                            (tt-mirror-send-event 'forwarded-pinch)))
                         ((symbol-function 'tt-mirror-send-event)
                          (lambda (_) (push 'send forwarded))))
                 (let* ((event (tt-mirror-test--pinch-event 1.2 0.2))
                        (keys (vector event)))
                   (call-interactively (key-binding keys t) nil keys)
                   (when timers
                     (let ((callback (pop timers))) (apply (car callback) (cdr callback))))
                   (should-not forwarded)
                   (should (= height 120))))))
          (use-global-map global))))))
