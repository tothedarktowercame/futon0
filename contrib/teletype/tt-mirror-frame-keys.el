;;; tt-mirror-frame-keys.el --- Ordered frame key encoding -*- lexical-binding: t; -*-

(defun tt-mirror-frame-key-bytes (number)
  "Encode frame NUMBER (1 through 9) as one reserved tty key.
The phone sends these bytes through an ordinary numbered phoneclient KEY.
Only the owned mirror tty installs a decoder for this private CSI."
  (unless (and (integerp number) (<= 1 number 9))
    (error "Invalid tt-mirror frame number: %S" number))
  (encode-coding-string (format "\e[9777;%d~" number) 'us-ascii))

(defun tt-mirror-frame-key-number (event)
  "Return the frame number reserved by a Control-Meta digit EVENT, or nil."
  (when (integerp event)
    (let ((base (event-basic-type event))
          (mods (event-modifiers event)))
      (when (and (integerp base) (<= ?1 base ?9)
                 (= (length mods) 2) (memq 'control mods) (memq 'meta mods))
        (- base ?0)))))

(provide 'tt-mirror-frame-keys)
;;; tt-mirror-frame-keys.el ends here
