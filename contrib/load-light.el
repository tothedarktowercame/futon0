;;; load-light.el --- Mode-line flame when system load exceeds the cores -*- lexical-binding: t; -*-

;;; Commentary:
;; Shows "🔥67/32" at the left end of the mode line while the 1-minute load
;; average is above the number of cores, and nothing otherwise.  Reads `load-average' (no
;; subprocess, no file I/O beyond what Emacs does itself) every
;; `load-light-interval' seconds.  Hover for the 1/5/15-minute averages.
;;
;; Why: on 2026-12-03 Agency stalled at load ~70 on 32 cores and the first
;; sign Joe had was everything feeling slow.

;;; Code:

(defgroup load-light nil
  "Mode-line flame for high system load."
  :group 'convenience)

(defcustom load-light-interval 5
  "Seconds between load checks."
  :type 'number)

(defcustom load-light-threshold nil
  "Show the flame when the 1-minute load exceeds this.
nil means the number of cores, from `num-processors'."
  :type '(choice (const :tag "Number of cores" nil) number))

(defcustom load-light-remote-file "/tmp/load-light-remote"
  "File holding another machine's load, or nil for none.
One line: NAME LOAD1 CORES (for example \"lon 58.07 128\"), rewritten by
some outside job.  While the file is under `load-light-remote-max-age'
seconds old, the mode line shows \"NAME 58/128\" whatever the load is."
  :type '(choice (const nil) file))

(defcustom load-light-remote-max-age 120
  "Seconds after which `load-light-remote-file' is ignored as stale."
  :type 'number)

(defface load-light-remote-face '((t :foreground "steel blue" :weight bold))
  "Face for the other machine's load.")

(defun load-light--remote ()
  "Mode-line text for the other machine's load, or \"\"."
  (condition-case nil
      (let* ((f load-light-remote-file)
             (attrs (and f (file-attributes f))))
        (if (and attrs
                 (< (float-time (time-subtract nil (file-attribute-modification-time attrs)))
                    load-light-remote-max-age))
            (let ((parts (split-string
                          (with-temp-buffer (insert-file-contents f) (buffer-string)))))
              (if (= (length parts) 3)
                  (propertize (format "%s %.0f/%s " (nth 0 parts)
                                      (string-to-number (nth 1 parts)) (nth 2 parts))
                              'face 'load-light-remote-face
                              'help-echo (format "load on %s, from %s" (nth 0 parts) f))
                ""))
          ""))
    (error "")))

(defface load-light-face '((t :foreground "orange red" :weight bold))
  "Face for the load flame.")

(defvar load-light--string ""
  "Current mode-line text; empty when load is below the threshold.")
(put 'load-light--string 'risky-local-variable t)

(defvar load-light--timer nil)

(defun load-light--cores ()
  (or load-light-threshold (num-processors 'all)))

(defun load-light--update ()
  "Recompute `load-light--string' and redisplay the mode line if it changed."
  (let* ((avgs (condition-case nil (load-average t) (error nil)))
         (cores (load-light--cores))
         (remote (load-light--remote))
         (new (concat
               (if (and avgs (or (> (car avgs) cores) (not (string-empty-p remote))))
                   (propertize (format "%s%.0f/%d " (if (> (car avgs) cores) "🔥" "")
                                       (car avgs) cores)
                               'face 'load-light-face
                               'help-echo (apply #'format "load %.1f %.1f %.1f (1/5/15 min) on %d cores"
                                                 (append avgs (list cores))))
                 "")
               remote)))
    (unless (equal new load-light--string)
      (setq load-light--string new)
      (force-mode-line-update t))))

;;;###autoload
(define-minor-mode load-light-mode
  "Show a flame in the mode line while system load exceeds the cores."
  :global t
  (when load-light--timer
    (cancel-timer load-light--timer)
    (setq load-light--timer nil))
  ;; Leftmost in the default mode line, so narrow windows still show it.
  ;; Buffers with their own buffer-local `mode-line-format' do not.
  (setq global-mode-string (delq 'load-light--string global-mode-string))
  (setq-default mode-line-format
                (delq 'load-light--string (default-value 'mode-line-format)))
  (setq load-light--string "")
  (when load-light-mode
    (let ((fmt (default-value 'mode-line-format)))
      (setq-default mode-line-format
                    (if (equal (car-safe fmt) "%e")
                        (cons "%e" (cons 'load-light--string (cdr fmt)))
                      (cons 'load-light--string fmt))))
    (load-light--update)
    (setq load-light--timer
          (run-with-timer load-light-interval load-light-interval
                          #'load-light--update))))

(provide 'load-light)
;;; load-light.el ends here
