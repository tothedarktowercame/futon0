;;; test-theme.el --- Resolved theme and line-number projection tests -*- lexical-binding: t -*-

(require 'ert)
(require 'cl-lib)
(require 'tt-mirror-host)
(require 'tt-mirror-native-frame)

(ert-deftest tt-mirror-host-resolves-face-names-and-default-colours ()
  (let* ((frame (selected-frame))
         (text (propertize "word" 'face 'font-lock-keyword-face))
         (resolved (tt-mirror--faces-only text frame))
         (face (get-text-property 0 'face resolved))
         (default (tt-mirror--resolved-face 'default frame)))
    (should (listp face))
    (should-not (memq 'font-lock-keyword-face (ensure-list face)))
    (should (stringp (plist-get face :foreground)))
    (should (stringp (plist-get default :foreground)))
    (should (stringp (plist-get default :background)))
    (with-temp-buffer
      (insert text)
      (let ((displayed (car (tt-mirror--displayed-region
                             (point-min) (point-max)))))
        (should (listp (get-text-property 0 'face displayed)))
        (should-not (memq 'font-lock-keyword-face
                          (ensure-list (get-text-property 0 'face displayed))))))))

(ert-deftest tt-mirror-native-renders-structured-line-number-gutter ()
  (let* ((frame (selected-frame))
         (snapshot
          '(:host-id "host" :frame-id "frame" :size (40 . 8)
            :tree (:type leaf :window-id "window" :edges (0 0 40 7))
            :selected-window-id "window"
            :windows ((:id "window" :buffer-id "buffer" :buffer "fixture"
                       :edges (0 0 40 7) :selected t :rows ("one" "wrapped")
                       :line-numbers ((7 . t) nil) :line-number-width 4
                       :line-number-face (:foreground "#777777")
                       :line-number-current-face (:foreground "#ffffff")
                       :point-row 0 :point-col 1 :mode-line-present nil))
            :minibuffer "" :minibuffer-active nil :mini-rows 1
            :minibuffer-selected nil :minibuffer-point 0)))
    (tt-mirror-native-apply-frame frame snapshot)
    (let* ((window (frame-root-window frame))
           (buffer (window-buffer window)))
      (should (equal (with-current-buffer buffer
                       (substring-no-properties (buffer-string)))
                     "  7 one\n    wrapped"))
      (should (= (with-current-buffer buffer (current-column)) 5))
      (should (equal (plist-get (get-text-property 0 'face
                                                  (with-current-buffer buffer
                                                    (buffer-string)))
                                :foreground)
                     "#ffffff")))))

(ert-deftest tt-mirror-native-applies-host-default-face-to-frame ()
  (let (calls)
    (cl-letf (((symbol-function 'set-face-attribute)
               (lambda (face frame &rest attributes)
                 (push (list face frame attributes) calls))))
      (tt-mirror-native--apply-default-face
       (selected-frame) '(:foreground "#102030" :background "#405060")))
    (should (member (list 'default (selected-frame)
                          '(:foreground "#102030" :background "#405060"))
                    calls))))

(ert-deftest tt-mirror-native-skips-tty-pseudo-colours ()
  ;; A host with no theme sends "unspecified-fg"/"unspecified-bg"; a
  ;; graphical frame rejects them and every render failed.
  (let (calls)
    (cl-letf (((symbol-function 'set-face-attribute)
               (lambda (face frame &rest attributes)
                 (push (list face frame attributes) calls))))
      (tt-mirror-native--apply-default-face
       (selected-frame) '(:foreground "unspecified-fg" :background "unspecified-bg"
                          :weight normal)))
    (should (equal calls (list (list 'default (selected-frame) '(:weight normal)))))))

(provide 'test-theme)
;;; test-theme.el ends here
