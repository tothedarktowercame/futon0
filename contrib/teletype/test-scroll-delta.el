;;; test-scroll-delta.el --- Scroll-aware snapshot wire tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'tt-mirror-terminal)
(declare-function tt-mirror--snapshot-delta "tt-mirror-host" (old new &optional shift-capable))
(declare-function tt-mirror--send "tt-mirror-host" (proc snapshot))
(declare-function tt-mirror--host-line "tt-mirror-host" (proc line))

;; Capture the terminal decoder before loading the host's independent copy.
(defalias 'tt-scroll-test-terminal-apply
  (symbol-function 'tt-mirror--apply-snapshot-delta))
(defalias 'tt-scroll-test-terminal-plist
  (symbol-function 'tt-mirror--apply-plist-delta))
(load (expand-file-name "tt-mirror-host.el" (file-name-directory load-file-name)) nil t)

(defun tt-scroll-test-rows (start)
  (cl-loop for i from start below (+ start 30)
           collect (propertize (format "▸ %03d %s" i (make-string 65 ?x))
                               'face (if (cl-evenp i) 'bold 'italic))))

(defun tt-scroll-test-picture (rows)
  (list :frame-id "f" :windows (list (list :id "w" :rows rows))))

(defun tt-scroll-test-bytes (object)
  (let ((print-escape-newlines t) (print-escape-control-characters t)
        (print-level nil) (print-length nil))
    (1+ (string-bytes (prin1-to-string object)))))

(defun tt-scroll-test-delta (old new shift)
  ;; Call an older encoder as-is for the parent regression run.
  (if (= (cdr (func-arity #'tt-mirror--snapshot-delta)) 2)
      (tt-mirror--snapshot-delta old new)
    (tt-mirror--snapshot-delta old new shift)))

(defun tt-scroll-test-edits (delta)
  (plist-get (cdar (plist-get delta :windows)) :rows))

(defun tt-scroll-test-roundtrip (old new delta)
  (should (equal-including-properties
           (tt-mirror--apply-snapshot-delta old delta) new))
  ;; Load the terminal's patch implementation through the saved function.
  (cl-letf (((symbol-function 'tt-mirror--apply-plist-delta)
             #'tt-scroll-test-terminal-plist))
    (should (equal-including-properties
             (tt-scroll-test-terminal-apply old (read (prin1-to-string delta))) new))))

(ert-deftest tt-scroll-delta-follows-bottom ()
  (let* ((old (tt-scroll-test-picture (tt-scroll-test-rows 0)))
         (new (tt-scroll-test-picture (tt-scroll-test-rows 1)))
         (indexed (tt-scroll-test-delta old new nil))
         (delta (tt-scroll-test-delta old new t))
         (edits (tt-scroll-test-edits delta)))
    (message "One-line scroll delta: %d indexed, %d shifted bytes"
             (tt-scroll-test-bytes indexed) (tt-scroll-test-bytes delta))
    (should (< (tt-scroll-test-bytes delta) 512))
    (should (= (length (plist-get delta :windows)) 1))
    (should (eq (car edits) :shift))
    (should (= (cadr edits) 1))
    (should (<= (length (cddr edits)) 2))
    (tt-scroll-test-roundtrip old new delta)))

(ert-deftest tt-scroll-delta-both-directions-and-edited-face ()
  (let ((old (tt-scroll-test-picture (tt-scroll-test-rows 10))))
    (dolist (shift '(3 -3))
      (let* ((rows (tt-scroll-test-rows (+ 10 shift)))
             (new (tt-scroll-test-picture rows))
             (delta (tt-scroll-test-delta old new t)))
        (should (equal (seq-take (tt-scroll-test-edits delta) 2)
                       (list :shift shift)))
        (should (= (length (cddr (tt-scroll-test-edits delta))) 3))
        (tt-scroll-test-roundtrip old new delta)
        ;; Same text, different wire face in an otherwise retained row.
        (put-text-property 0 1 'face 'underline (nth 14 rows))
        (setq delta (tt-scroll-test-delta old new t))
        (should (assoc 14 (cddr (tt-scroll-test-edits delta))))
        (tt-scroll-test-roundtrip old new delta)))))

(ert-deftest tt-scroll-delta-unrelated-keeps-indexed-encoding ()
  (let* ((old (tt-scroll-test-picture (tt-scroll-test-rows 0)))
         (new (tt-scroll-test-picture (tt-scroll-test-rows 100)))
         (delta (tt-scroll-test-delta old new t)))
    (should (equal-including-properties delta (tt-scroll-test-delta old new nil)))
    (tt-scroll-test-roundtrip old new delta)))

(ert-deftest tt-scroll-delta-whole-rows-when-cheaper ()
  (let* ((old (tt-scroll-test-picture '("a" "b" "c" "d" "e" "f")))
         (rows '("b" "c" "x" "y" "z" "t"))
         (new (tt-scroll-test-picture rows))
         (delta (tt-scroll-test-delta old new t)))
    (should (equal (tt-scroll-test-edits delta) rows))
    (tt-scroll-test-roundtrip old new delta)))

(defun tt-scroll-test-send (proc old new)
  (process-put proc 'tt-mirror-acked-snapshot old)
  (process-put proc 'tt-mirror-acked-snapshot-seq 1)
  (let (wire)
    (cl-letf (((symbol-function 'process-send-string)
               (lambda (_ bytes) (setq wire bytes))))
      (tt-mirror--send proc new))
    wire))

(ert-deftest tt-scroll-delta-capability-and-base ()
  (let* ((proc (make-pipe-process :name "tt-scroll-test" :noquery t))
         (old (tt-scroll-test-picture (tt-scroll-test-rows 0)))
         (new (tt-scroll-test-picture (tt-scroll-test-rows 1))))
    (unwind-protect
        (let ((base-wire (tt-scroll-test-send proc old new)))
          (should-not (string-match-p ":shift" base-wire))
          ;; Hosts must keep legacy encoding until the terminal opts in.
          (should-not (process-get proc 'tt-mirror-row-shift))
          (process-put proc 'tt-mirror-authenticated t)
          (tt-mirror--host-line proc "(:row-shift)")
          (let* ((wire (tt-scroll-test-send proc old new))
                 (delta (read wire))
                 (tt-mirror-last-snapshot old)
                 (tt-mirror--last-snapshot-seq 0)
                 control)
            (should (< (string-bytes wire) (string-bytes base-wire)))
            (should (plist-get delta :delta))
            (should-not (tt-mirror--accept-snapshot-message
                         delta (lambda (s) (setq control s))))
            (should (equal control (format "(:resync %d)\n" (plist-get delta :base))))
            (tt-scroll-test-roundtrip old new delta)))
      (delete-process proc))))

(ert-deftest tt-scroll-delta-stream-wire-measurement ()
  (let ((proc (make-pipe-process :name "tt-scroll-measure" :noquery t))
        (old (tt-scroll-test-picture (tt-scroll-test-rows 0)))
        (indexed 0) (shifted 0))
    (unwind-protect
        (progn
          (dotimes (i 40)
            (let ((new (tt-scroll-test-picture (tt-scroll-test-rows (1+ i)))))
              (process-put proc 'tt-mirror-row-shift nil)
              (cl-incf indexed (string-bytes (tt-scroll-test-send proc old new)))
              (process-put proc 'tt-mirror-row-shift t)
              (cl-incf shifted (string-bytes (tt-scroll-test-send proc old new)))
              (setq old new)))
          (message "40 ticks: %d indexed, %d shifted bytes (%.1f vs %.1f bytes/tick)"
                   indexed shifted (/ indexed 40.0) (/ shifted 40.0))
          (should (< shifted (/ indexed 4))))
      (delete-process proc))))
