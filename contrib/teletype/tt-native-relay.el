;;; tt-native-relay.el --- Phone-local editing relayed to tt-mirror -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;;; Commentary:

;; Experimental native-edit embodiment for tt-mirror.  Android Emacs owns the
;; editable buffer and redisplays commands immediately.  Each supported local
;; command emits the corresponding canonical tt-mirror key event; the existing
;; authenticated, numbered phoneclient input channel remains the transport.
;;
;; This is intentionally narrower than `tt-mirror-line-mode': it is a separate
;; native buffer used to measure whether local ownership removes reconciliation
;; dither.  It does not yet reconcile arbitrary host-side prompt changes.

;;; Code:

(require 'cl-lib)
(require 'tt-mirror-terminal)

(defgroup tt-native-relay nil
  "Edit locally on Android and relay commands through tt-mirror."
  :group 'tt-mirror)

(defcustom tt-native-relay-buffer-name "*tt-native-relay*"
  "Name of the phone-local editing buffer."
  :type 'string)

(defcustom tt-native-relay-words-per-minute 90
  "Default speed for `tt-native-relay-type-text'.
One word is treated as five characters."
  :type 'integer)

(defvar tt-native-relay--typing-timer nil)
(defvar tt-native-relay--typing-queue nil)
(defvar tt-native-relay--typing-mode 'relay)
(defvar tt-native-relay--typing-buffer nil)
(defvar tt-native-relay--event-log nil)

(defun tt-native-relay--buffer ()
  "Return the native relay buffer, creating it when necessary."
  (get-buffer-create tt-native-relay-buffer-name))

(defun tt-native-relay--connected-p ()
  "Return non-nil when tt-mirror's direct input channel can take events."
  (and (bound-and-true-p tt-mirror--connected)
       (process-live-p tt-mirror--connection)
       (process-live-p tt-mirror--input-connection)))

(defun tt-native-relay--send (event)
  "Send canonical tt-mirror EVENT and record its local emission time."
  (unless (tt-native-relay--connected-p)
    (user-error "tt-native-relay: tt-mirror input is not connected"))
  (push (list :time (float-time) :event event)
        tt-native-relay--event-log)
  (tt-mirror-send-event event))

(defun tt-native-relay-self-insert (count)
  "Insert the typed character COUNT times locally and relay each copy."
  (interactive "p")
  (let ((event last-command-event))
    (self-insert-command count)
    (dotimes (_ count) (tt-native-relay--send event))))

(defun tt-native-relay-delete-backward (count)
  "Delete COUNT local characters backward and relay DEL for each one."
  (interactive "p")
  (let ((available (- (point) (point-min))))
    (delete-char (- count))
    (dotimes (_ (min count available))
      (tt-native-relay--send 'backspace))))

(defun tt-native-relay-return ()
  "Insert a local newline and relay RET."
  (interactive)
  (newline)
  (tt-native-relay--send 'return))

(defun tt-native-relay--move-and-send (command event count)
  "Run local COMMAND COUNT times and relay EVENT for each successful move."
  (dotimes (_ count)
    (let ((before (point)))
      (funcall command 1)
      (unless (= before (point)) (tt-native-relay--send event)))))

(defun tt-native-relay-backward-char (count)
  "Move backward COUNT characters locally and on the host."
  (interactive "p")
  (tt-native-relay--move-and-send #'backward-char ?\C-b count))

(defun tt-native-relay-forward-char (count)
  "Move forward COUNT characters locally and on the host."
  (interactive "p")
  (tt-native-relay--move-and-send #'forward-char ?\C-f count))

(defun tt-native-relay-beginning-of-line ()
  "Move to beginning of line locally and on the host."
  (interactive)
  (beginning-of-line)
  (tt-native-relay--send ?\C-a))

(defun tt-native-relay-end-of-line ()
  "Move to end of line locally and on the host."
  (interactive)
  (end-of-line)
  (tt-native-relay--send ?\C-e))

(defvar-keymap tt-native-relay-mode-map
  :doc "Keymap for `tt-native-relay-mode'."
  "<remap> <self-insert-command>" #'tt-native-relay-self-insert
  "DEL" #'tt-native-relay-delete-backward
  "<backspace>" #'tt-native-relay-delete-backward
  "RET" #'tt-native-relay-return
  "C-m" #'tt-native-relay-return
  "C-b" #'tt-native-relay-backward-char
  "<left>" #'tt-native-relay-backward-char
  "C-f" #'tt-native-relay-forward-char
  "<right>" #'tt-native-relay-forward-char
  "C-a" #'tt-native-relay-beginning-of-line
  "C-e" #'tt-native-relay-end-of-line)

;;;###autoload
(define-minor-mode tt-native-relay-mode
  "Edit this phone-local buffer and relay supported commands to tt-mirror."
  :lighter " Native→Zone"
  :keymap tt-native-relay-mode-map
  (setq-local header-line-format
              (and tt-native-relay-mode
                   " NATIVE EDIT RELAY → ZONE (experimental) ")))

(defun tt-native-relay--disable-buffer-mode ()
  "Disable the buffer-local relay embodiment if its buffer exists."
  (when-let* ((buffer (get-buffer tt-native-relay-buffer-name)))
    (with-current-buffer buffer
      (tt-native-relay-mode -1))))

;;;###autoload
(define-minor-mode tt-native-relay-global-mode
  "Manage one phone-local editing embodiment for the tt-mirror connection.

This is the lifecycle controller.  It deliberately does not install relay
bindings in every buffer: `tt-native-relay-mode' owns commands only in
`tt-native-relay-buffer-name'.  Disabling the controller stops automated
typing and returns that buffer to ordinary local Emacs editing."
  :global t
  :group 'tt-native-relay
  (if tt-native-relay-global-mode
      (condition-case err
          (tt-native-relay-open)
        (error
         (setq tt-native-relay-global-mode nil)
         (signal (car err) (cdr err))))
    (tt-native-relay-stop-typing)
    (setq tt-native-relay--typing-queue nil
          tt-native-relay--typing-buffer nil)
    (tt-native-relay--disable-buffer-mode)))

;;;###autoload
(defun tt-native-relay-open ()
  "Open and enable the native edit relay buffer."
  (interactive)
  (unless (tt-native-relay--connected-p)
    (user-error "Start tt-mirror before opening the native relay"))
  (pop-to-buffer (tt-native-relay--buffer))
  (text-mode)
  (tt-native-relay-mode 1))

(defun tt-native-relay-stop-typing ()
  "Stop an automated typing run, preserving unsent text in the queue."
  (interactive)
  (when (timerp tt-native-relay--typing-timer)
    (cancel-timer tt-native-relay--typing-timer))
  (setq tt-native-relay--typing-timer nil))

(defun tt-native-relay--type-next ()
  "Insert and relay the next automated character."
  (condition-case err
      (with-current-buffer (or (and (buffer-live-p tt-native-relay--typing-buffer)
                                    tt-native-relay--typing-buffer)
                               (current-buffer))
        (if (null tt-native-relay--typing-queue)
            (progn
              (tt-native-relay-stop-typing)
              (message "tt-native-relay: automated passage complete"))
          (let* ((char (pop tt-native-relay--typing-queue))
                 (event (pcase char (?\b 'backspace) (?\n 'return) (_ char)))
                 (local (memq tt-native-relay--typing-mode '(native relay)))
                 (remote (memq tt-native-relay--typing-mode '(mirror relay))))
            (when local
              (pcase char
                (?\b (when (> (point) (point-min)) (delete-char -1)))
                (?\n (newline))
                (_ (insert char))))
            (when remote (tt-native-relay--send event)))))
    (error
     (tt-native-relay-stop-typing)
     (message "tt-native-relay: typing stopped: %s"
              (error-message-string err)))))

;;;###autoload
(defun tt-native-relay-type-text (text &optional words-per-minute mode)
  "Type TEXT at WORDS-PER-MINUTE using MODE.
MODE is `native' (local buffer only), `mirror' (current tt-mirror transport
only), or `relay' (local buffer plus transport).  Backspace and newline
characters perform their corresponding editing events."
  (interactive
   (list (read-string "Passage: ")
         (read-number "Words per minute: " tt-native-relay-words-per-minute)
         (intern (completing-read "Mode: " '(native mirror relay) nil t nil nil
                                  "relay"))))
  (setq mode (or mode 'relay))
  (unless (memq mode '(native mirror relay))
    (user-error "Unknown typing mode: %S" mode))
  (when (and (memq mode '(mirror relay))
             (not (tt-native-relay--connected-p)))
    (user-error "tt-native-relay: tt-mirror input is not connected"))
  (let* ((wpm (or words-per-minute tt-native-relay-words-per-minute))
         (interval (/ 60.0 (* wpm 5))))
    (unless (> wpm 0) (user-error "Words per minute must be positive"))
    (tt-native-relay-stop-typing)
    (setq tt-native-relay--typing-queue (string-to-list text)
          tt-native-relay--typing-mode mode
          tt-native-relay--typing-buffer (current-buffer)
          tt-native-relay--event-log nil
          tt-native-relay--typing-timer
          (run-at-time 0 interval #'tt-native-relay--type-next))
    (message "tt-native-relay: %s typing at %d WPM" mode wpm)))

(provide 'tt-native-relay)
;;; tt-native-relay.el ends here
