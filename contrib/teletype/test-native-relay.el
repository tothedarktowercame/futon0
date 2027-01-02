;;; test-native-relay.el --- Checks for tt-native-relay -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'tt-native-relay)
(require 'tt-mirror-native-frame)
(declare-function futon4a-together-from-runs "futon4a-together" (runs))

(ert-deftest tt-mirror-native-structured-completion-text ()
  (let* ((completion
          '(:ui vertico :total 5 :index 2 :start 0
            :candidates ((:text "one" :annotation " first" :faces nil)
                         (:text "two" :annotation " second" :faces nil)
                         (:text "three" :annotation " chosen" :faces nil)
                         (:text "four" :annotation nil :faces nil)
                         (:text "five" :annotation nil :faces nil))))
         (text (tt-mirror-native--completion-text
                (list :completion completion) "M-x t")))
    (should (= (cl-count ?\n text) 5))
    (should (string-match-p "three chosen" text))
    (let ((start (string-match "three" text)))
      (should (memq 'highlight (ensure-list (get-text-property start 'face text)))))))

(ert-deftest tt-mirror-native-completion-disappears ()
  (should (equal (tt-mirror-native--completion-text nil "M-x ") "M-x ")))

(ert-deftest tt-mirror-native-minibuffer-cursor-without-completion ()
  (let* ((frame (selected-frame))
         (snapshot '(:host-id "h" :frame-id "f" :minibuffer "M-x desc"
                     :minibuffer-active t :minibuffer-selected t
                     :minibuffer-point 8)))
    (tt-mirror-native--draw-minibuffer frame snapshot)
    (let* ((window (minibuffer-window frame)) (buffer (window-buffer window)))
      (should (= (window-point window) 9))
      (should-not (buffer-local-value 'cursor-type buffer))
      (should (= (length (with-current-buffer buffer
                           (seq-filter
                            (lambda (overlay)
                              (overlay-get overlay 'tt-mirror-minibuffer-cursor))
                            (append (car (overlay-lists))
                                    (cdr (overlay-lists))))))
                 1)))))

(ert-deftest tt-mirror-native-minibuffer-cursor-with-completion ()
  (let* ((frame (selected-frame))
         (snapshot '(:host-id "h" :frame-id "f" :minibuffer "M-x desc"
                     :minibuffer-active t :minibuffer-selected t
                     :minibuffer-point 8
                     :completion (:ui vertico :total 2 :index 0 :start 0
                                  :candidates ((:text "describe-one" :faces nil)
                                               (:text "describe-two" :faces nil))))))
    (tt-mirror-native--draw-minibuffer frame snapshot)
    (let* ((window (minibuffer-window frame)) (buffer (window-buffer window)))
      (should (= (window-point window) 9))
      (should-not (buffer-local-value 'cursor-type buffer))
      (should (= (length (with-current-buffer buffer
                           (overlays-at (window-point window))))
                 1))
      (should (> (window-total-height window) 1)))))

(ert-deftest tt-mirror-native-active-minibuffer-suppresses-main-cursor ()
  (let* ((frame (selected-frame))
         (window (frame-root-window frame))
         (payload '(:id "w" :rows ("body") :selected t :point-row 0
                    :point-col 0 :truncate t))
         (snapshot (list :host-id "h" :frame-id "f"
                         :minibuffer-selected t :windows (list payload))))
    (tt-mirror-native--draw-leaf frame window snapshot '(:window-id "w"))
    (should-not (buffer-local-value 'cursor-type (window-buffer window)))))

(ert-deftest tt-mirror-native-projection-scrolls-one-line-not-recentre ()
  ;; A locally painted line that outgrows its row must scroll the window by
  ;; one line, as the host does, not recentre it (the page jumped on phone2).
  (let* ((frame (selected-frame))
         (window (frame-root-window frame))
         (payload '(:id "w" :rows ("body") :selected t :point-row 0
                    :point-col 0 :truncate nil))
         (snapshot (list :host-id "h" :frame-id "f" :windows (list payload))))
    (tt-mirror-native--draw-leaf frame window snapshot '(:window-id "w"))
    (with-current-buffer (window-buffer window)
      (should (local-variable-p 'scroll-conservatively))
      (should (> scroll-conservatively 100))
      (should (= scroll-margin 0)))))

(ert-deftest tt-mirror-native-font-keys-stay-local ()
  ;; C-M-- and C-M-+ scale the phone's font (as in Termux); C-x C-- and
  ;; C-h C-- are still relayed rather than scaling the font.
  (let ((map tt-mirror-native-input-mode-map))
    (should (eq (lookup-key map (vector (logior ?- ?\C-\0 ?\M-\0)))
                #'tt-mirror-font-smaller))
    (should (eq (lookup-key map (kbd "C-M-="))  #'tt-mirror-font-larger))
    (should (eq (lookup-key map (kbd "C-M-+"))  #'tt-mirror-font-larger))
    ;; These fall through to the prefix maps' [t] default, which sends them.
    (dolist (keys (list (kbd "C-x C--") (kbd "C-h C--")))
      (should-not (memq (lookup-key map keys)
                        '(tt-mirror-font-smaller tt-mirror-font-larger))))))

(ert-deftest tt-mirror-font-scale-is-global ()
  (let ((old (face-attribute 'default :height nil t)))
    (unwind-protect
        (progn
          (set-face-attribute 'default nil :height 100)
          (tt-mirror-font-larger)
          (should (= (face-attribute 'default :height nil t) 110))
          (tt-mirror-font-smaller)
          (should (= (face-attribute 'default :height nil t) 100)))
      (set-face-attribute 'default nil :height (if (integerp old) old 100)))))

(ert-deftest tt-mirror-native-projection-holds-mini-window-size ()
  ;; A local key clears the echo area; with automatic resizing on, that
  ;; shrank the projected Vertico list to one row on every C-n.
  (let ((resize-mini-windows 'grow-only)
        (tt-mirror-native--saved-resize-mini-windows 'unset)
        (frame (selected-frame)))
    (tt-mirror-native--draw-minibuffer
     frame (list :host-id "h" :frame-id "f" :minibuffer "prompt"
                 :minibuffer-active t))
    (should-not resize-mini-windows)
    (tt-mirror-native-detach-frame frame)
    (should (eq resize-mini-windows 'grow-only))
    (should (eq tt-mirror-native--saved-resize-mini-windows 'unset))))

(ert-deftest tt-mirror-local-status-does-not-cover-host-minibuffer ()
  (let ((tt-mirror-last-snapshot '(:minibuffer-active t))
        (tt-mirror--local-status nil)
        shown)
    (cl-letf (((symbol-function 'message)
               (lambda (&rest args) (setq shown args))))
      (tt-mirror--set-local-status "host silent; the picture may be old")
      (should-not shown)
      (should (equal tt-mirror--local-status
                     "host silent; the picture may be old")))))

(ert-deftest tt-native-relay-edit-events ()
  (let (edited)
    (cl-letf (((symbol-function 'tt-native-relay--edit-event)
               (lambda (event) (push event edited))))
      (with-temp-buffer
        (tt-native-relay-mode 1)
        (let ((last-command-event ?a))
          (tt-native-relay-self-insert 2))
        (tt-native-relay-delete-backward 1)
        (tt-native-relay-return)
        (should (equal (nreverse edited) '(97 97 127 return)))))))

(ert-deftest tt-native-relay-falls-back-during-handover ()
  (let (sent)
    (cl-letf (((symbol-function 'tt-mirror--line-edit-event) (lambda (_event) nil))
              ((symbol-function 'tt-mirror-send-event)
               (lambda (event) (push event sent)))
              ((symbol-function 'tt-native-relay--sync-point) #'ignore))
      (tt-native-relay--edit-event 'return)
      (should (equal sent '(return))))))

(ert-deftest tt-native-relay-keeps-draft-local-until-return ()
  (let ((tt-native-relay-idle-handover nil)
        (tt-mirror--line-edit-timer (run-at-time 60 nil #'ignore)))
    (unwind-protect
        (cl-letf (((symbol-function 'tt-native-relay--native-operation)
                   (lambda (_event) t))
                  ((symbol-function 'tt-native-relay--sync-point) #'ignore))
          (tt-native-relay--edit-event ?H)
          (should-not tt-mirror--line-edit-timer))
      (when (timerp tt-mirror--line-edit-timer)
        (cancel-timer tt-mirror--line-edit-timer)))))

(ert-deftest tt-native-relay-local-edit-does-not-touch-failed-transport ()
  "Insertion and deletion stay local even when every transport send fails."
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-mirror-last-snapshot
         '(:input-region (:kind comint :text "" :point 0 :revision "r"))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (erase-buffer))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-min))
          (cl-letf (((symbol-function 'tt-mirror-send-event)
                     (lambda (&rest _) (error "transport must not be touched")))
                    ((symbol-function 'tt-mirror--send-event-now)
                     (lambda (&rest _) (error "transport must not be touched")))
                    ((symbol-function 'tt-native-relay--sync-point) #'ignore))
            (tt-native-relay--edit-event ?H)
            (should (equal (buffer-string) "H"))
            (tt-native-relay--edit-event (aref (kbd "DEL") 0))
            (should (equal (buffer-string) ""))))
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-real-command-loop-keeps-printing-local ()
  "The inherited tt-mirror catch-all cannot bypass native editing."
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-mirror-last-snapshot
         '(:input-region (:kind agent-chat :text "" :point 0 :revision "r"))))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (let ((inhibit-read-only t)) (erase-buffer))
          (setq-local tt-mirror-last-snapshot
                      '(:input-region
                        (:kind agent-chat :text "" :point 0 :revision "r")))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-min))
          (tt-native-relay-mode 1)
          (cl-letf (((symbol-function 'tt-mirror-send-event)
                     (lambda (&rest _) (error "printable key left local path")))
                    ((symbol-function 'tt-native-relay--sync-point) #'ignore))
            (execute-kbd-macro (kbd "a l p h a SPC b e t a"))
            (execute-kbd-macro (kbd "DEL DEL DEL DEL DEL DEL DEL DEL DEL DEL x y"))
            (should (equal (buffer-string) "xy"))
            (should (equal (plist-get tt-mirror--line-edit :text) "xy"))))
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-shift-space-stays-in-the-local-draft ()
  "Replay the S-SPC event that destroyed capture 20261215T113228."
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-mirror-last-snapshot
         '(:input-region
           (:kind agent-chat :text "I" :point 1 :revision "r"))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (erase-buffer) (insert "I"))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-max))
          (cl-letf (((symbol-function 'tt-mirror-send-event)
                     (lambda (&rest _) (error "S-SPC left local path")))
                    ((symbol-function 'tt-native-relay--sync-point) #'ignore))
            (let ((last-command-event 33554464)) ; S-SPC on phone2.
              (tt-native-relay-type 1))
            (should (equal (buffer-string) "I "))
            (should (equal (plist-get tt-mirror--line-edit :text) "I "))))
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-mirror-native-drafts-can-be-disabled-for-zone-authority ()
  "A Zone-authoritative phone never captures a competing native draft."
  (let ((tt-mirror-native-drafts-enabled nil)
        (tt-mirror-native--drafts (make-hash-table :test #'equal))
        (tt-mirror-native--draft-key nil))
    (should-not (tt-mirror-native-draft-event ?x))
    (should (= 0 (hash-table-count tt-mirror-native--drafts)))))

(ert-deftest tt-native-relay-minibuffer-insertion-and-deletion-stay-local ()
  "Host minibuffer text uses the same native draft editor as REPL input."
  (let ((mirror (get-buffer-create "*tt-mirror*"))
        (mini (get-buffer-create " *tt-mirror-mini*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-mirror--cursor-in-mini t)
        (tt-mirror-last-snapshot
         '(:input-region
           (:kind minibuffer :text "" :point 0 :revision "r"))))
    (unwind-protect
        (progn
          (with-current-buffer mirror
            (let ((inhibit-read-only t)) (erase-buffer) (insert "BODY")))
          (with-current-buffer mini
            (let ((inhibit-read-only t)) (erase-buffer) (insert "Prompt: "))
            (setq-local tt-mirror--cursor-ov nil)
            (tt-mirror--cursor-at (point-max)))
          (with-current-buffer mirror
            (cl-letf (((symbol-function 'tt-mirror-send-event)
                       (lambda (&rest _)
                         (error "minibuffer edit left local path")))
                      ((symbol-function 'tt-native-relay--sync-point) #'ignore))
              (tt-native-relay--edit-event ?a)
              (tt-native-relay--edit-event ?b)
              (tt-native-relay--edit-event (aref (kbd "DEL") 0))))
          (should (equal (with-current-buffer mini (buffer-string))
                         "Prompt: a"))
          (should (equal (with-current-buffer mirror (buffer-string)) "BODY"))
          (should (equal (plist-get tt-mirror--line-edit :text) "a")))
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p mini) (kill-buffer mini))
      (when (buffer-live-p mirror) (kill-buffer mirror)))))

(ert-deftest tt-native-relay-long-local-line-keeps-the-window-unscrolled ()
  "Native wrapping overrides terminal truncation after every render."
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-global-mode t))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (setq-local truncate-lines t word-wrap t)
          (set-window-hscroll (selected-window) 68)
          (tt-native-relay--after-render)
          (should-not truncate-lines)
          (should-not word-wrap)
          (should mode-line-format)
          (should (= (window-hscroll (selected-window)) 0)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-selected-painted-modeline-is-hidden-once ()
  "The selected host modeline has one fixed Android embodiment, not two."
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-global-mode t)
        (snapshot '(:windows
                    ((:selected t :edges (0 0 10 3)
                      :mode-line-present t :mode-line "HOST")))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert "one\ntwo\nHOST      \n"))
          (tt-native-relay--hide-painted-selected-mode-line snapshot)
          (should (overlayp tt-native-relay--painted-mode-line-overlay))
          (should (eq (overlay-get
                       tt-native-relay--painted-mode-line-overlay 'invisible)
                      'tt-native-relay-mode-line))
          (should (equal (buffer-string) "one\ntwo\nHOST      \n")))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-punctuation-and-character-deletion-stay-local ()
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-mirror-last-snapshot
         '(:input-region (:kind agent-chat :text "" :point 0 :revision "r"))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (erase-buffer))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-min))
          (tt-native-relay-mode 1)
          (should (eq (lookup-key tt-native-relay-mode-map [backspace])
                      #'tt-native-relay-delete-backward))
          (should (eq (lookup-key tt-native-relay-mode-map
                                  (kbd "M-<backspace>"))
                      #'tt-native-relay-delete-backward-word))
          (cl-letf (((symbol-function 'tt-mirror-send-event)
                     (lambda (&rest _) (error "correction left local path"))))
            (mapc #'tt-native-relay--edit-event (string-to-list "be, "))
            (tt-native-relay-delete-backward 2)
            (mapc #'tt-native-relay--edit-event (string-to-list "!  "))
            (tt-native-relay-delete-backward 5)
            (tt-native-relay--edit-event ?.)
            (should (equal (plist-get tt-mirror--line-edit :text) "."))
            (mapc #'tt-native-relay--edit-event (string-to-list " somewhat"))
            (tt-native-relay-delete-backward 8)
            (should (equal (plist-get tt-mirror--line-edit :text) ". "))))
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-navigation-bindings-install-and-stay-local ()
  "Navigation is native and a hot reload repairs every live binding."
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-mirror-last-snapshot
         '(:input-region (:kind agent-chat :text "" :point 0 :revision "r"))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (erase-buffer))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-min))
          ;; Model the persistent keymap left behind by a previously loaded
          ;; version, then exercise the same installer used by mode activation.
          (keymap-unset tt-native-relay-mode-map "M-b" t)
          (keymap-unset tt-native-relay-mode-map "M-f" t)
          (tt-native-relay--install-bindings)
          (dolist (binding '(("C-a" . tt-native-relay-beginning-of-line)
                             ("C-e" . tt-native-relay-end-of-line)
                             ("M-b" . tt-native-relay-backward-word)
                             ("M-f" . tt-native-relay-forward-word)
                             ("C-d" . tt-native-relay-delete-forward)
                             ("<delete>" . tt-native-relay-delete-forward)
                             ("C-k" . tt-native-relay-kill-line)))
            (should (eq (lookup-key tt-native-relay-mode-map
                                    (kbd (car binding)))
                        (cdr binding))))
          (cl-letf (((symbol-function 'tt-mirror-send-event)
                     (lambda (&rest _) (error "navigation left local path"))))
            (mapc #'tt-native-relay--edit-event (string-to-list "one two"))
            (tt-native-relay-beginning-of-line)
            (tt-native-relay--edit-event ?X)
            (tt-native-relay-end-of-line)
            (tt-native-relay--edit-event ?Y)
            (tt-native-relay-backward-word 1)
            (should (= (plist-get tt-mirror--line-edit :point) 5))
            (tt-native-relay-forward-word 1)
            (should (= (plist-get tt-mirror--line-edit :point) 9))
            (tt-native-relay-beginning-of-line)
            (tt-native-relay-delete-forward 1)
            (should (equal (plist-get tt-mirror--line-edit :text)
                           "one twoY"))
            (tt-native-relay-delete-forward 8)
            (should (equal (plist-get tt-mirror--line-edit :text) ""))
            (mapc #'tt-native-relay--edit-event (string-to-list "XY"))
            (should (equal (plist-get tt-mirror--line-edit :text)
                           "XY"))))
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-long-draft-does-not-repaint-per-character ()
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-mirror-last-snapshot
         '(:input-region (:kind comint :text "" :point 0 :revision "r")))
        (refreshes 0))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (erase-buffer))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-min))
          (cl-letf (((symbol-function 'tt-mirror--line-edit-refresh)
                     (lambda (&rest _) (cl-incf refreshes)))
                    ((symbol-function 'tt-native-relay--sync-point) #'ignore))
            (dotimes (_ 1000) (tt-native-relay--edit-event ?x))
            (dotimes (_ 500)
              (tt-native-relay--edit-event (aref (kbd "DEL") 0)))
            (should (= refreshes 0))
            (should (= (length (buffer-string)) 500))
            (should (equal (plist-get tt-mirror--line-edit :text)
                           (make-string 500 ?x)))
            (should (= (plist-get tt-mirror--line-edit :point) 500))))
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-mirror-retains-numbered-input-until-host-ack ()
  (let ((tt-mirror--sent 0)
        (tt-mirror--rga-command-n nil)
        (tt-mirror--hold 0)
        (tt-mirror--inflight-items nil)
        sent-lines)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'tt-mirror--send-input-line)
               (lambda (line) (push line sent-lines) t))
              ((symbol-function 'tt-mirror--predict) #'ignore))
      (setq tt-mirror--input-connection 'test-process)
      (should (tt-mirror--send-event-now ?H))
      (should (= tt-mirror--sent 1))
      (should (equal (mapcar (lambda (item) (plist-get item :n))
                             tt-mirror--inflight-items)
                     '(1)))
      (should (equal sent-lines '("KEY 1 48\n")))
      (tt-mirror--ack-inflight-items 0)
      (should (= (length tt-mirror--inflight-items) 1))
      (tt-mirror--ack-inflight-items 1)
      (should-not tt-mirror--inflight-items))))

;; The native frame does not go through `tt-mirror-render', which used to be
;; the only place acknowledged input was retired (emulator, 2026-12-20).
(ert-deftest tt-mirror-native-frame-snapshot-retires-acked-input ()
  (let ((tt-mirror-native-frame-enabled t)
        (tt-mirror--native-frame 'test-frame)
        (tt-mirror--queued-events nil)
        (tt-mirror--inflight-items
         (list (list :n 1 :bytes "a") (list :n 2 :bytes "b")
               (list :n 3 :bytes "c")))
        rendered plain)
    (cl-letf (((symbol-function 'frame-live-p) (lambda (_f) t))
              ((symbol-function 'tt-mirror-native-apply-frame)
               (lambda (_f snap) (setq rendered snap)))
              ((symbol-function 'tt-mirror-render)
               (lambda (_snap) (setq plain t))))
      (tt-mirror--render-snapshot '(:acked 2))
      (should rendered)
      (should-not plain)
      (should (equal (mapcar (lambda (i) (plist-get i :n))
                             tt-mirror--inflight-items)
                     '(3)))
      (should (tt-mirror--ordinary-keys-pending-p))
      (tt-mirror--render-snapshot '(:acked 3))
      (should-not (tt-mirror--ordinary-keys-pending-p)))))

(ert-deftest tt-mirror-replays-retained-bytes-with-the-same-number ()
  (let ((tt-mirror--input-connection 'test-process)
        (tt-mirror--inflight-items
         (list (list :n 7 :bytes (encode-coding-string "xy" 'us-ascii))))
        sent-lines)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'tt-mirror--send-input-line)
               (lambda (line) (push line sent-lines) t)))
      (tt-mirror--replay-inflight-items)
      (should (equal sent-lines '("KEY 7 7879\n")))
      (should (= (plist-get (car tt-mirror--inflight-items) :n) 7)))))

(ert-deftest tt-native-relay-return-is-one-atomic-numbered-item ()
  (let ((tt-mirror--line-edit
         '(:base "old" :text "new" :point 3 :commit-n nil))
        (tt-mirror--rga-command-n nil)
        (tt-mirror--line-edit-timer nil)
        (tt-mirror--connected t)
        (tt-mirror--input-connection 'test-process)
        (tt-mirror--sent 0)
        (tt-mirror--hold 0)
        (tt-mirror--inflight-items nil)
        sent-lines)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'tt-mirror--send-input-line)
               (lambda (line) (push line sent-lines) t)))
      (tt-mirror--line-edit-flush t)
      (should (= (length sent-lines) 1))
      (should (= tt-mirror--sent 1))
      (should (= (plist-get tt-mirror--line-edit :commit-n) 1))
      (should (= (length tt-mirror--inflight-items) 1)))))

(ert-deftest tt-native-relay-return-opens-next-local-draft-before-ack ()
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-native-relay--render-barrier nil)
        (tt-mirror--line-edit
         '(:kind comint :revision "r0" :base "" :text "first"
           :painted "first" :host-point 0 :buffer-start 1 :point 5))
        rendered)
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert "first"))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-max))
          (cl-letf (((symbol-function 'tt-mirror--submit-bytes)
                     (lambda (&rest _) 7)))
            (tt-native-relay-return))
          (should (equal (buffer-string) "first\n"))
          (should (= tt-native-relay--render-barrier 7))
          (should (plist-get tt-mirror--line-edit :speculative))
          ;; A stale snapshot cannot replace the locally submitted line.
          (tt-native-relay--render
           (lambda (_snapshot) (setq rendered t))
           '(:acked 6 :input-region
             (:kind comint :text "first" :point 5 :revision "r0")))
          (should-not rendered)
          (tt-native-relay--edit-event ?n)
          (should (equal (buffer-string) "first\nn"))
          ;; Once Zone completed item 7, the next prompt becomes authoritative
          ;; and the current draft is rebased onto it.
          (tt-native-relay--render
           (lambda (_snapshot) (setq rendered t))
           '(:acked 7 :input-region
             (:kind comint :text "" :point 0 :revision "r1")))
          (should rendered)
          (should-not tt-native-relay--render-barrier)
          (should-not (plist-get tt-mirror--line-edit :speculative))
          (should (equal (plist-get tt-mirror--line-edit :text) "n")))
      (setq tt-native-relay--render-barrier nil)
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-deletion-during-handover-does-not-reappear ()
  "A correction after idle flush remains locally authoritative."
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-mirror-line-mode-enabled t)
        (tt-native-relay--render-barrier nil)
        (tt-mirror--line-edit
         '(:kind agent-chat :revision "r0" :base "" :text "alpha beta"
           :painted "alpha beta" :host-point 0 :buffer-start 1 :point 10
           :commit-n 7))
        rendered)
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert "alpha beta"))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-max))
          (cl-letf (((symbol-function 'tt-native-relay--sync-point) #'ignore))
            (tt-native-relay-delete-backward 4))
          (should (= tt-native-relay--render-barrier 7))
          (should (plist-get tt-mirror--line-edit :speculative))
          (should (equal (buffer-string) "alpha "))
          ;; The snapshot that caused the observed reappearance is suppressed.
          (tt-native-relay--render
           (lambda (_snapshot) (setq rendered t))
           '(:acked 6 :input-region
             (:kind agent-chat :text "alpha beta" :point 10 :revision "r0")))
          (should-not rendered)
          (should (equal (buffer-string) "alpha "))
          ;; Once the old revision lands, the correction is rebased, not lost.
          (tt-native-relay--render
           (lambda (_snapshot) (setq rendered t))
           '(:acked 7 :input-region
             (:kind agent-chat :text "alpha beta" :point 10 :revision "r1")))
          (should rendered)
          (should (equal (plist-get tt-mirror--line-edit :text) "alpha ")))
      (setq tt-native-relay--render-barrier nil)
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-transient-missing-region-keeps-draft ()
  "An incomparable streaming snapshot cannot erase local input."
  (let ((tt-mirror--line-edit
         '(:kind agent-chat :revision "r0" :base "" :text "long draft"
           :point 10 :commit-n nil)))
    (cl-letf (((symbol-function 'tt-mirror--snapshot-input-region)
               (lambda (&optional _snapshot) nil)))
      (tt-mirror--line-edit-reconcile '(:seq 2))
      (should (equal (plist-get tt-mirror--line-edit :text) "long draft")))
    (cl-letf (((symbol-function 'tt-mirror--snapshot-input-region)
               (lambda (&optional _snapshot)
                 '(:kind agent-chat :revision "r1" :text "elsewhere"))))
      (tt-mirror--line-edit-reconcile '(:seq 3))
      (should-not tt-mirror--line-edit))))

(ert-deftest tt-native-relay-return-queues-atomically-while-disconnected ()
  (let ((tt-mirror--line-edit
         '(:base "" :text "offline" :point 7 :commit-n nil))
        (tt-mirror--line-edit-timer nil)
        (tt-mirror--want t)
        (tt-mirror--connected nil)
        (tt-mirror--input-connection nil)
        (tt-mirror--queued-events nil)
        (tt-mirror--inflight-items nil)
        (tt-mirror--sent 0)
        (tt-mirror--rga-command-n nil)
        (tt-mirror--hold 0)
        sent-lines)
    (tt-mirror--line-edit-flush t)
    (should (eq (plist-get tt-mirror--line-edit :commit-n) 'queued))
    (should (= (length tt-mirror--queued-events) 1))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'tt-mirror--send-input-line)
               (lambda (line) (push line sent-lines) t)))
      (setq tt-mirror--connected t tt-mirror--input-connection 'test-process)
      (tt-mirror--flush-pending-input)
      (should (= (length sent-lines) 1))
      (should-not tt-mirror--queued-events)
      (should (= (plist-get tt-mirror--line-edit :commit-n) 1))
      (should (= (length tt-mirror--inflight-items) 1)))))

(ert-deftest tt-native-relay-stale-queued-draft-is-not-sent-on-reconnect ()
  "A changed authoritative input turns an offline submission into a conflict."
  (let* ((key (cons "w1" "r1"))
         (draft '(:base "abc" :text "abcd" :point 4 :commit-n queued))
         (tt-mirror-native--drafts (make-hash-table :test #'equal))
         (tt-mirror--queued-events
          (list (list :bytes "stale-draft-bytes" :line-edit key)))
         (tt-mirror--inflight-items nil)
         (tt-mirror--connected t)
         (tt-mirror--connection 'snapshot-process)
         (tt-mirror--input-connection 'input-process)
         sent-lines)
    (puthash key draft tt-mirror-native--drafts)
    (tt-mirror-native-drafts-reconcile
     '(:acked 0 :windows
              ((:id "w1" :input-region
                    (:text "a long desk edit" :revision "r2")))))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'tt-mirror--send-input-line)
               (lambda (line) (push line sent-lines) t)))
      (tt-mirror--flush-pending-input))
    (let ((retained (gethash key tt-mirror-native--drafts)))
      (should-not sent-lines)
      (should (equal (plist-get retained :conflict)
                     "input changed on Zone before queued draft reconnect"))
      (should (equal (plist-get retained :text) "abcd")))))

(ert-deftest tt-native-relay-unchanged-queued-draft-is-sent-once-on-reconnect ()
  "An offline submission is sent once when authoritative input still matches."
  (let* ((key (cons "w1" "r1"))
         (draft '(:base "abc" :text "abcd" :point 4 :commit-n queued))
         (tt-mirror-native--drafts (make-hash-table :test #'equal))
         (tt-mirror--queued-events
          (list (list :bytes "queued-draft-bytes" :line-edit key)))
         (tt-mirror--inflight-items nil)
         (tt-mirror--sent 0)
         (tt-mirror--rga-command-n nil)
         (tt-mirror--hold 0)
         (tt-mirror--connected t)
         (tt-mirror--connection 'snapshot-process)
         (tt-mirror--input-connection 'input-process)
         sent-lines)
    (puthash key draft tt-mirror-native--drafts)
    (tt-mirror-native-drafts-reconcile
     '(:acked 0 :windows
              ((:id "w1" :input-region (:text "abc" :revision "r1")))))
    (cl-letf (((symbol-function 'process-live-p) (lambda (_process) t))
              ((symbol-function 'tt-mirror--send-input-line)
               (lambda (line) (push line sent-lines) t)))
      (tt-mirror--flush-pending-input))
    (should (= (length sent-lines) 1))
    (should-not tt-mirror--queued-events)
    (should (= (plist-get (gethash key tt-mirror-native--drafts) :commit-n)
               1))))

(ert-deftest tt-mirror-host-silence-deadline-resets-on-heartbeat ()
  "Heartbeats postpone reconnect; silence beyond the deadline triggers it."
  (let ((tt-mirror--want t)
        (tt-mirror--connected t)
        (tt-mirror-silence-timeout 4)
        (tt-mirror--last-host-activity 100.0)
        (tt-mirror--partial "")
        restarted)
    (cl-letf (((symbol-function 'tt-mirror--restart-stale-connection)
               (lambda () (setq restarted t)))
              ((symbol-function 'process-send-string) #'ignore)
              ((symbol-function 'float-time) (lambda (&optional _) 104.0)))
      (tt-mirror--check-host-silence 104.0)
      (should-not restarted)
      (tt-mirror--filter 'test-process "(:heartbeat 7)\n")
      (should (= tt-mirror--last-host-activity 104.0))
      (tt-mirror--check-host-silence 108.0)
      (should-not restarted)
      (tt-mirror--check-host-silence 109.0)
      (should restarted))))

(ert-deftest tt-mirror-host-silence-notice-precedes-reconnect ()
  "A busy host is announced as silent before it is treated as lost."
  (let ((tt-mirror--want t)
        (tt-mirror--connected t)
        (tt-mirror-silence-notice 4)
        (tt-mirror-silence-timeout 15)
        (tt-mirror--last-host-activity 100.0)
        (tt-mirror--silence-noticed nil)
        restarted notices)
    (cl-letf (((symbol-function 'tt-mirror--restart-stale-connection)
               (lambda () (setq restarted t)))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) notices))))
      (tt-mirror--check-host-silence 103.0)
      (should-not notices)
      (tt-mirror--check-host-silence 105.0)
      (tt-mirror--check-host-silence 110.0)
      (should (equal notices '("tt-mirror: host silent; the picture may be old")))
      (should-not restarted)
      (setq tt-mirror--last-host-activity 111.0)
      (tt-mirror--check-host-silence 112.0)
      (should-not tt-mirror--local-status)
      (should (equal notices '("tt-mirror: host silent; the picture may be old")))
      (should-not restarted)
      (tt-mirror--check-host-silence 127.0)
      (should restarted))))

(ert-deftest tt-native-relay-queued-return-bars-redraw-through-reconnect ()
  (let ((tt-native-relay--render-barrier 'queued)
        (tt-mirror--inflight-items nil)
        rendered)
    (tt-native-relay--render
     (lambda (_snapshot) (setq rendered t))
     '(:acked 99))
    (should-not rendered)
    (setq tt-mirror--inflight-items
          (list (list :n 12 :bytes "first")
                (list :n 13 :bytes "second")))
    (tt-native-relay--number-queued-barrier)
    (should (= tt-native-relay--render-barrier 13))
    (tt-native-relay--render
     (lambda (_snapshot) (setq rendered t))
     '(:acked 12))
    (should-not rendered)
    (tt-native-relay--render
     (lambda (_snapshot) (setq rendered t))
     '(:acked 13))
    (should rendered)
    (should-not tt-native-relay--render-barrier)))

(ert-deftest tt-native-relay-matching-host-text-ends-handover-before-ack ()
  (let ((tt-mirror--line-edit
         '(:text "complete" :revision "old" :commit-n 12))
        cancelled)
    (cl-letf (((symbol-function 'tt-mirror--snapshot-input-region)
               (lambda (&optional _snap)
                 '(:text "complete" :revision "new")))
              ((symbol-function 'tt-mirror--cancel-line-edit)
               (lambda () (setq cancelled t tt-mirror--line-edit nil))))
      (tt-mirror--line-edit-reconcile '(:acked 11))
      (should cancelled)
      (should-not tt-mirror--line-edit))))

(ert-deftest tt-native-relay-repaint-replaces-previous-local-text ()
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-mirror-last-snapshot
         '(:input-region (:kind comint :text "" :point 0 :revision "r"))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (erase-buffer))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-min))
          (should (tt-mirror--start-line-edit))
          (tt-mirror--line-edit-apply '(:insert . 97))
          (tt-mirror--line-edit-apply '(:insert . 98))
          (should (equal (buffer-string) "ab"))
          (should (equal (plist-get tt-mirror--line-edit :painted) "ab")))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (tt-mirror--cancel-line-edit))))

(ert-deftest tt-native-relay-minibuffer-uses-granted-line-by-default ()
  (let* ((buffer (generate-new-buffer " *tt-line-mini-test*"))
         (window (selected-window))
         (old-buffer (window-buffer window))
         (snapshot '(:minibuffer-selected t :minibuffer-active t
                     :minibuffer-window-id "mw1" :minibuffer-buffer-id "mb1"
                     :input-region (:kind minibuffer :text "abc" :point 3
                                    :revision "r1")))
         (doc (futon4a-together-from-runs
               '(((id . ("host" 1)) (text . "abc")
                  (attrs . ((author . "host"))) (deleted . nil)))))
         (tt-mirror-last-snapshot snapshot)
         (tt-mirror--rga-line
          (list :id "g1" :window "mw1" :doc doc :text "abc"
                :point 3 :undo nil :last-n 0 :buffer-start 5 :painted "abc"))
         (tt-mirror--client-id "phone")
         (tt-mirror--connected t)
         sent)
    (unwind-protect
        (progn
          (set-window-buffer window buffer)
          (with-current-buffer buffer (insert "M-x abc"))
          (set-window-point window 8)
          (should (equal (tt-mirror--rga-request-key snapshot)
                         '("mw1" "mb1" "r1")))
          (cl-letf (((symbol-function 'tt-mirror--rga-projection-window)
                     (lambda (&rest _) window))
                    ((symbol-function 'tt-mirror--send-line-now)
                     (lambda (kind payload)
                       (push (list kind payload) sent)
                       1)))
            (should (tt-mirror--rga-line-event ?d))
            (should (equal (with-current-buffer buffer (buffer-string))
                           "M-x abcd"))
            (should (equal (plist-get tt-mirror--rga-line :text) "abcd"))
            (should (equal (caar sent) "OP"))))
      (set-window-buffer window old-buffer)
      (kill-buffer buffer))))

(ert-deftest tt-native-relay-snapshot-between-keys-preserves-one-draft ()
  (let ((buffer (get-buffer-create "*tt-mirror*"))
        (tt-native-relay-idle-handover nil)
        (tt-native-relay-global-mode t)
        (tt-mirror-line-mode-enabled t)
        (snapshot '(:input-region
                    (:kind comint :text "" :point 0 :revision "r"))))
    (unwind-protect
        (with-current-buffer buffer
          (let ((inhibit-read-only t)) (erase-buffer))
          (setq-local tt-mirror--cursor-ov nil)
          (tt-mirror--cursor-at (point-min))
          (setq tt-mirror-last-snapshot snapshot)
          (mapc #'tt-native-relay--edit-event (string-to-list "abc"))
          (should (equal (buffer-string) "abc"))
          ;; Model the renderer replacing the phone picture with the host's
          ;; still-empty authoritative prompt, then the native relay's
          ;; after-render cursor synchronization.  The generic renderer keeps
          ;; real point at line start to prevent hscroll; the native view moves
          ;; it back to the overlay before another local command can run.
          (let ((inhibit-read-only t)) (erase-buffer))
          (tt-mirror--cursor-at (point-min))
          (tt-mirror--line-edit-refresh snapshot)
          (tt-native-relay--after-render)
          (should (equal (buffer-string) "abc"))
          (tt-native-relay--edit-event ?d)
          (should (equal (buffer-string) "abcd"))
          (should (equal (plist-get tt-mirror--line-edit :text) "abcd")))
      (tt-mirror--cancel-line-edit)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-script-events ()
  (let (edited returned)
    (cl-letf (((symbol-function 'tt-native-relay--edit-event)
               (lambda (event) (push event edited)))
              ((symbol-function 'tt-native-relay-return)
               (lambda () (setq returned t) (push 'return edited))))
      (with-temp-buffer
        (setq tt-native-relay--typing-queue (string-to-list "ab\bc\n")
              tt-native-relay--typing-mode 'relay)
        (while tt-native-relay--typing-queue
          (tt-native-relay--type-next))
        (should returned)
        (should (equal (nreverse edited) '(97 98 127 99 return)))))))

(ert-deftest tt-native-relay-routes-repl-submit-and-keeps-window-carveout ()
  (let (sent)
    (should (eq (lookup-key tt-native-relay-mode-map (kbd "C-c C-c"))
                #'tt-native-relay-send-key-sequence))
    (should (eq (lookup-key tt-native-relay-mode-map (kbd "C-x 1"))
                #'tt-mirror-local-delete-other-windows))
    (cl-letf (((symbol-function 'this-command-keys-vector)
               (lambda () (kbd "C-c C-c")))
              ((symbol-function 'tt-mirror-send-event)
               (lambda (event) (push event sent))))
      (tt-native-relay-send-key-sequence)
      (should (equal (nreverse sent) (append (kbd "C-c C-c") nil))))))

(ert-deftest tt-mirror-c-x-1-collapses-a-host-split-from-a-sole-phone-window ()
  (let (sent)
    (cl-letf (((symbol-function 'window-list) (lambda (&rest _) '(only)))
              ((symbol-function 'tt-mirror-send-event)
               (lambda (event) (push event sent))))
      (tt-mirror-local-delete-other-windows)
      (should (equal (nreverse sent) (append (kbd "C-x 1") nil))))))

(ert-deftest tt-native-relay-command-router-catches-global-bindings ()
  (with-temp-buffer
    (tt-native-relay-mode 1)
    (let ((last-command-event ?x))
      (should
       (eq (car (tt-native-relay--route-command-args
                 (list #'execute-extended-command)))
           #'tt-native-relay-send-key-sequence)))
    (let ((last-command-event ?1))
      (should
       (eq (car (tt-native-relay--route-command-args
                 (list #'tt-mirror-local-delete-other-windows)))
           #'tt-mirror-local-delete-other-windows)))
    (dolist (command '(dramaturge-capture-start dramaturge-capture-stop))
      (let ((last-command-event 'home))
        (should
         (eq (car (tt-native-relay--route-command-args (list command)))
             command))))))

(ert-deftest tt-native-relay-executed-global-command-is-relayed ()
  (let ((buffer (generate-new-buffer "*tt-native-command-test*"))
        (old-buffer (window-buffer))
        sent)
    (unwind-protect
        (progn
          (set-window-buffer nil buffer)
          (with-current-buffer buffer (tt-native-relay-mode 1))
          (advice-add 'command-execute :filter-args
                      #'tt-native-relay--route-command-args)
          (cl-letf (((symbol-function 'tt-mirror-send-event)
                     (lambda (event) (push event sent))))
            ;; This would prompt locally if command-execute were not filtered.
            (execute-kbd-macro (kbd "M-x")))
          (should (equal (nreverse sent) (append (kbd "M-x") nil))))
      (advice-remove 'command-execute #'tt-native-relay--route-command-args)
      (set-window-buffer nil old-buffer)
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest tt-native-relay-script-modes ()
  (let (sent)
    (cl-letf (((symbol-function 'tt-native-relay--connected-p) (lambda () t))
              ((symbol-function 'tt-mirror-send-event)
               (lambda (event) (push event sent))))
      (with-temp-buffer
        (setq tt-native-relay--typing-queue (string-to-list "ab")
              tt-native-relay--typing-mode 'native)
        (while tt-native-relay--typing-queue (tt-native-relay--type-next))
        (should (equal (buffer-string) "ab"))
        (should-not sent))
      (with-temp-buffer
        (setq tt-native-relay--typing-queue (string-to-list "cd")
              tt-native-relay--typing-mode 'mirror)
        (while tt-native-relay--typing-queue (tt-native-relay--type-next))
        (should (equal (buffer-string) ""))
        (should (equal (nreverse sent) '(99 100)))))))

(ert-deftest tt-native-relay-script-keeps-originating-buffer ()
  (let ((target (generate-new-buffer " *tt-native-relay-target*")))
    (unwind-protect
        (progn
          (setq tt-native-relay--typing-buffer target
                tt-native-relay--typing-mode 'native
                tt-native-relay--typing-queue '(97))
          (with-temp-buffer (tt-native-relay--type-next))
          (should (equal (with-current-buffer target (buffer-string)) "a")))
      (kill-buffer target))))

(ert-deftest tt-native-relay-wpm-interval ()
  (let (delay repeat)
    (cl-letf (((symbol-function 'tt-native-relay--connected-p) (lambda () t))
              ((symbol-function 'run-at-time)
               (lambda (time interval _function &rest _args)
                 (setq delay time repeat interval)
                 'fake-timer))
              ((symbol-function 'tt-native-relay-stop-typing) #'ignore))
      (tt-native-relay-type-text "hello" 120 'relay)
      (should (= delay 0))
      (should (= repeat 0.1)))))

(ert-deftest tt-mirror-native-handover-keeps-draft-until-command-ack ()
  (require 'futon4a-together)
  (let* ((frame (selected-frame))
         (tt-mirror--native-frame frame)
         (tt-mirror-native-frame-enabled t)
         (tt-mirror-native-drafts-enabled nil)
         (tt-mirror-line-mode-enabled t)
         (tt-mirror--keyboard-role 'keyboard)
         (tt-mirror--client-id "11111111111111111111111111111111")
         (tt-mirror--input-connection 'fake)
         (tt-mirror--connection 'fake)
         (tt-mirror--connected t)
         (tt-mirror--sent 0) (tt-mirror--hold 0)
         (tt-mirror--inflight-items nil) (tt-mirror--queued-events nil)
         (tt-mirror--rga-line nil) (tt-mirror--rga-line-request nil)
         (tt-mirror--rga-begin-n nil) (tt-mirror--rga-command-n nil)
         (tt-mirror--rga-held nil) (tt-mirror-last-snapshot nil)
         (tt-mirror--requested-window-id "w")
         (tree '(:type split :axis horizontal :edges (0 0 80 24)
                 :children ((:type leaf :edges (0 0 40 24) :window-id "w")
                            (:type leaf :edges (40 0 80 24) :window-id "other"))))
         (key (aref (kbd "M-a") 0)))
    (cl-labels
        ((receive (acked text status)
           (let ((snap (append
                        (list :host-id "h" :frame-id "f" :selected-window-id "w"
                              :tree tree :acked acked :minibuffer "" :mini-rows 1
                              :windows
                              (list (list :id "w" :buffer-id "b" :selected t
                                          :rows (list (concat "> " text))
                                          :point-col (if (= acked 7) 2 (+ 2 (length text)))
                                          :input-region (list :text text :point (length text)
                                                              :revision "r"))
                                    (list :id "other" :buffer-id "b2" :rows (list status))))
                        (if (>= acked 7)
                            '(:line-grant-ended (:id "g" :reason client-ended))
                          '(:line-grant (:id "g" :window "w" :runs nil))))))
             (tt-mirror--render-snapshot snap)
             (setq tt-mirror-last-snapshot snap)
             (tt-mirror--rga-reconcile snap)))
         (shown (id)
           (with-current-buffer (cdr (assoc id (frame-parameter frame 'tt-mirror-projection-leaves)))
             (buffer-string))))
      (unwind-protect
          (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                    ((symbol-function 'tt-mirror--send-input-line) (lambda (_) t)))
            (receive 0 "" "start")
            (dolist (char (string-to-list "abcdef"))
              (should (tt-mirror--rga-line-event char)))
            (should (equal (shown "w") "> abcdef"))
            (should-not (tt-mirror--rga-line-event key))
            (tt-mirror-send-event key)
            (should (= tt-mirror--sent 8))
            (should (equal (plist-get (car (last tt-mirror--inflight-items)) :event) key))
            (receive 3 "abc" "updated")
            (should (equal (shown "w") "> abcdef"))
            (should (= (window-point (selected-window)) 9))
            (should (equal (shown "other") "updated"))
            (should (= (length tt-mirror--inflight-items) 5))
            (receive 7 "abcdef" "end")
            (should (equal (shown "w") "> abcdef"))
            (should (= (window-point (selected-window)) 9))
            (should (= (length tt-mirror--inflight-items) 1))
            (receive 8 "Zone" "done")
            (should (equal (shown "w") "> Zone"))
            (should-not tt-mirror--rga-line)
            (should (equal (mapcar (lambda (item) (plist-get item :line-kind))
                                   tt-mirror--inflight-items)
                           '("BEGIN"))))
        (tt-mirror-native-detach-frame frame)))))

(ert-deftest tt-mirror-rga-line-operation-precedes-ordinary-key ()
  (require 'futon4a-together)
  (let* ((doc (futon4a-together-from-runs
               '(((id . ("host" 1)) (text . "abc")
                  (attrs . ((author . "host"))) (deleted . nil)))))
         (tt-mirror--client-id "11111111111111111111111111111111")
         (tt-mirror--rga-line
          (list :id "grant" :window "w" :doc doc :text "abc" :point 2
                :undo nil :last-n 0))
         (tt-mirror--connected t) (tt-mirror--sent 0) sent painted)
    (cl-letf (((symbol-function 'tt-mirror--send-line-now)
               (lambda (kind payload)
                 (push (list kind payload) sent) (cl-incf tt-mirror--sent)))
              ((symbol-function 'tt-mirror--rga-restore) #'ignore))
      (let ((tt-mirror-line-local-change-hook
             (list (lambda (state)
                     (setq painted (plist-get state :text))
                     (should-not sent)))))
        (tt-mirror--rga-apply-operation '(:insert . ?X)))
      (tt-mirror--rga-finish)
      (push '("KEY" ?!) sent)
      (setq sent (nreverse sent))
      (should (equal painted "abXc"))
      (should (equal (plist-get tt-mirror--rga-line :text) "abXc"))
      (should (equal (mapcar #'car sent) '("OP" "END" "KEY")))
      (should (equal (alist-get 'after
                                (plist-get (cadr (car sent)) :op))
                     '("host" 2))))))

;; phone2, 2027-01-01: C-/ straight after M-DEL did nothing.  The M-DEL ran
;; on Zone, the next grant started with no local undo entries, and the grant
;; swallowed C-/ without sending it anywhere.
(ert-deftest tt-mirror-rga-undo-with-nothing-local-goes-to-zone ()
  (require 'futon4a-together)
  (let* ((doc (futon4a-together-from-runs
               '(((id . ("host" 1)) (text . "abc")
                  (attrs . ((author . "host"))) (deleted . nil)))))
         (tt-mirror-line-mode-enabled t)
         (tt-mirror--rga-command-n nil)
         (tt-mirror--client-id "11111111111111111111111111111111")
         (tt-mirror--rga-line
          (list :id "grant" :window "w" :doc doc :text "abc" :point 3
                :undo nil :last-n 0))
         (tt-mirror--connected t) (tt-mirror--sent 0) sent)
    (cl-letf (((symbol-function 'tt-mirror--send-line-now)
               (lambda (kind payload)
                 (push (list kind payload) sent) (cl-incf tt-mirror--sent)))
              ((symbol-function 'tt-mirror--rga-window-selected-p)
               (lambda (_) t))
              ((symbol-function 'tt-mirror--rga-paint-change) #'ignore)
              ((symbol-function 'tt-mirror--rga-restore) #'ignore))
      ;; Nothing typed in this grant: the key is not the grant's.
      (dolist (key (list ?\C-/ ?\C-_))
        (should-not (tt-mirror--rga-line-event key)))
      (should-not sent)
      (should (equal (plist-get tt-mirror--rga-line :text) "abc"))
      ;; After a local edit the grant owns undo again and reverts the edit.
      (should (tt-mirror--rga-line-event ?d))
      (should (equal (plist-get tt-mirror--rga-line :text) "abcd"))
      (should (tt-mirror--rga-line-event ?\C-/))
      (should (equal (plist-get tt-mirror--rga-line :text) "abc"))
      ;; That used the one entry; the next C-/ belongs to Zone.
      (should-not (tt-mirror--rga-line-event ?\C-/)))))

(ert-deftest tt-mirror-native-draft-undo-with-nothing-local-goes-to-zone ()
  (let* ((tt-mirror-native-drafts-enabled t)
         (tt-mirror--rga-command-n nil)
         (tt-mirror-native--drafts (make-hash-table :test #'equal))
         (tt-mirror-native--draft-key '("w" . "b"))
         applied)
    (puthash tt-mirror-native--draft-key
             (list :text "abc" :point 3 :undo nil) tt-mirror-native--drafts)
    (cl-letf (((symbol-function 'tt-mirror-native--apply-draft-operation)
               (lambda (op) (push op applied) t)))
      (should-not (tt-mirror-native-draft-event ?\C-/))
      (should-not applied)
      (puthash tt-mirror-native--draft-key
               (list :text "abcd" :point 4 :undo '(("abc" . 3)))
               tt-mirror-native--drafts)
      (should (tt-mirror-native-draft-event ?\C-/))
      (should (equal applied '(:undo))))))

(ert-deftest tt-mirror-rga-paint-failure-still-sends-the-operation ()
  ;; Emulator, 2026-12-20: painting raised args-out-of-range after a host
  ;; redraw, the OP was never sent, and Zone refused every later one.
  (require 'futon4a-together)
  (let* ((doc (futon4a-together-from-runs
               '(((id . ("host" 1)) (text . "abc")
                  (attrs . ((author . "host"))) (deleted . nil)))))
         (tt-mirror--client-id "11111111111111111111111111111111")
         (tt-mirror--rga-line
          (list :id "grant" :window "w" :doc doc :text "abc" :point 3
                :undo nil :last-n 0))
         (tt-mirror--connected t) (tt-mirror--sent 0) sent)
    (cl-letf (((symbol-function 'tt-mirror--send-line-now)
               (lambda (kind payload)
                 (push (list kind payload) sent) (cl-incf tt-mirror--sent)))
              ((symbol-function 'tt-mirror--rga-paint-change)
               (lambda (&rest _) (signal 'args-out-of-range '(100 100))))
              ((symbol-function 'tt-mirror--rga-restore) #'ignore))
      (should (tt-mirror--rga-apply-operation '(:insert . ?d)))
      (should (equal (mapcar #'car sent) '("OP")))
      (should (equal (plist-get tt-mirror--rga-line :text) "abcd")))))

(ert-deftest tt-mirror-rga-paint-repaints-whole-when-the-line-moved ()
  ;; The host redraw moved the line; the remembered offset is past the end.
  (let* ((restored nil)
         (buffer (generate-new-buffer " *tt-paint-test*"))
         (tt-mirror--rga-line (list :window "w" :buffer-start 100
                                    :text "abc")))
    (unwind-protect
        (cl-letf (((symbol-function 'tt-mirror--rga-projection-window)
                   (lambda (&rest _) 'win))
                  ((symbol-function 'window-buffer) (lambda (_) buffer))
                  ((symbol-function 'set-window-point) #'ignore)
                  ((symbol-function 'tt-mirror--rga-restore)
                   (lambda (&rest _) (setq restored t))))
          (with-current-buffer buffer (insert "> abc"))
          (tt-mirror--rga-paint-change "abc" "abcd" 4 '(3 3 4))
          (should restored)
          (should (equal (with-current-buffer buffer (buffer-string)) "> abc"))
          ;; In range, but the redraw put other text there.
          (setq restored nil)
          (setq tt-mirror--rga-line (plist-put tt-mirror--rga-line :buffer-start 1))
          (tt-mirror--rga-paint-change "abc" "abcd" 4 '(3 3 4))
          (should restored)
          (should (equal (with-current-buffer buffer (buffer-string)) "> abc"))
          ;; At the right offset it paints in place.
          (setq restored nil)
          (setq tt-mirror--rga-line (plist-put tt-mirror--rga-line :buffer-start 3))
          (tt-mirror--rga-paint-change "abc" "abcd" 4 '(3 3 4))
          (should-not restored)
          (should (equal (with-current-buffer buffer (buffer-string)) "> abcd")))
      (kill-buffer buffer))))

(ert-deftest tt-mirror-rga-lost-grant-releases-keys-and-keeps-text ()
  ;; 2026-12-20, phone1: a grant ended by a host edit kept capturing every
  ;; key, so nothing more reached Zone.
  (require 'futon4a-together)
  (let* ((doc (futon4a-together-from-runs
               '(((id . ("host" 1)) (text . "abc")
                  (attrs . ((author . "host"))) (deleted . nil)))))
         (tt-mirror-line-mode-enabled t)
         (kill-ring nil)
         (tt-mirror-lost-lines-buffer " *tt-lost-test*")
         (tt-mirror--rga-line
          (list :id "grant" :window "w" :doc doc :text "abc" :point 3 :undo nil)))
    (unwind-protect
        (cl-letf (((symbol-function 'tt-mirror--send-line-now)
                   (lambda (&rest _) (ert-fail "lost text was sent"))))
          (tt-mirror--rga-mark-conflict 'host-edit)
          (should-not tt-mirror--rga-line)
          (should (equal (car kill-ring) "abc"))
          (should (string-match-p "host-edit: abc"
                                  (with-current-buffer tt-mirror-lost-lines-buffer
                                    (buffer-string))))
          (should-not (tt-mirror--rga-line-event ?X)))
      (when (get-buffer tt-mirror-lost-lines-buffer)
        (kill-buffer tt-mirror-lost-lines-buffer)))))

(ert-deftest tt-mirror-rga-ending-line-passes-keys-through ()
  ;; C-x ended the grant; the b that follows must reach Zone as a key, or the
  ;; host waits in the C-x prefix (phone1 and emulator, 2026-12-20).
  (let ((tt-mirror-line-mode-enabled t)
        (tt-mirror--rga-line (list :id "grant" :window "w" :text "abc"
                                   :point 3 :ending 7)))
    (cl-letf (((symbol-function 'tt-mirror--rga-apply-operation)
               (lambda (&rest _) (ert-fail "key applied to an ending line"))))
      (should-not (tt-mirror--rga-line-event ?b)))))

(ert-deftest tt-mirror-rga-no-grant-request-while-ordinary-key-in-flight ()
  ;; A key in flight lands after the grant and ends it as a host edit.
  (let ((tt-mirror-line-mode-enabled t) (tt-mirror-native-frame-enabled t)
        (tt-mirror--native-frame (selected-frame))
        (tt-mirror--keyboard-role 'keyboard)
        (tt-mirror--rga-line nil) (tt-mirror--rga-line-request nil)
        (tt-mirror--connected t) (tt-mirror--input-connection 'fake)
        (tt-mirror--queued-events nil)
        (tt-mirror--inflight-items (list (list :n 4 :bytes "i")))
        (requests 0))
    (cl-letf (((symbol-function 'tt-mirror--rga-request-key)
               (lambda (_) (list "w" "b" "rev")))
              ((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'tt-mirror--send-line-now)
               (lambda (&rest _) (cl-incf requests) 9)))
      (tt-mirror--rga-maybe-request nil)
      (should (= requests 0))
      (setq tt-mirror--inflight-items (list (list :n 5 :line-kind "OP")))
      (tt-mirror--rga-maybe-request nil)
      (should (= requests 1)))))

;; ESC DEL is one host word kill, even when the prefix map sees two events.
(ert-deftest tt-mirror-native-esc-del-is-one-host-command ()
  (let ((tt-mirror--rga-line (list :window "w" :id "g"))
        (tt-mirror--rga-held nil)
        (tt-mirror--rga-command-n nil)
        sent)
    (cl-letf (((symbol-function 'tt-mirror-native--ensure-remote-selection) #'ignore)
              ((symbol-function 'this-command-keys-vector) (lambda () [27 127]))
              ((symbol-function 'tt-mirror--rga-window-selected-p) (lambda (_) t))
              ((symbol-function 'tt-mirror--send-line-now)
               (lambda (kind _) (push kind sent) 1))
              ((symbol-function 'tt-mirror-send-event) (lambda (ev) (push ev sent))))
      (tt-mirror-native-type-sequence)
      (should (equal (reverse sent) (list "END" (aref (kbd "M-DEL") 0)))))))

;; C-x b is an ordinary command: end the grant before either key is sent.
(ert-deftest tt-mirror-native-prefix-sequence-ends-grant-then-sends ()
  (let (sent)
    (cl-letf (((symbol-function 'tt-mirror-native--ensure-remote-selection) #'ignore)
              ((symbol-function 'this-command-keys-vector) (lambda () [24 98]))
              ((symbol-function 'tt-mirror--rga-finish)
               (lambda () (push 'end sent)))
              ((symbol-function 'tt-mirror-send-event) (lambda (ev) (push ev sent))))
      (let ((tt-mirror--rga-held nil)) (tt-mirror-native-type-sequence))
      (should (equal (reverse sent) '(end 24 98))))))

;; Keys typed while a BEGIN is unanswered are held, then applied under the
;; grant in order; a key the grant does not take is sent normally.
(ert-deftest tt-mirror-rga-holds-keys-until-grant-then-applies-in-order ()
  (let ((tt-mirror--rga-begin-n 9) (tt-mirror--rga-line nil)
        (tt-mirror--rga-line-request '("w" "b" "rev"))
        (tt-mirror--rga-held nil) applied sent)
    (cl-letf (((symbol-function 'window-parameter) (lambda (&rest _) "w")))
      (should (tt-mirror--rga-hold-event ?a))
      (should (tt-mirror--rga-hold-event ?b))
      (should-not (tt-mirror--rga-hold-event ?\C-m))
      (should-not (tt-mirror--rga-hold-event ?\C-x)))
    (should (equal tt-mirror--rga-held '(?a ?b)))
    (cl-letf (((symbol-function 'tt-mirror--rga-line-event)
               (lambda (ev) (push ev applied) (eq ev ?a)))
              ((symbol-function 'tt-mirror-send-event) (lambda (ev) (push ev sent))))
      (tt-mirror--rga-release-held))
    (should (equal (reverse applied) '(?a ?b)))
    (should (equal sent '(?b)))
    (should-not tt-mirror--rga-held)
    (should-not tt-mirror--rga-begin-n)))

;; Not holding when the selected window is not the requested one.
(ert-deftest tt-mirror-rga-holds-only-in-the-requested-window ()
  (let ((tt-mirror--rga-begin-n 9) (tt-mirror--rga-line nil)
        (tt-mirror--rga-line-request '("w" "b" "rev"))
        (tt-mirror--rga-held nil))
    (cl-letf (((symbol-function 'window-parameter) (lambda (&rest _) "other")))
      (should-not (tt-mirror--rga-hold-event ?a)))))

;; The host read the BEGIN and granted nothing: held keys go out as keys.
;; The host minibuffer is selected through the snapshot, not a window.
(ert-deftest tt-mirror-rga-holds-in-the-host-minibuffer ()
  (let ((tt-mirror--rga-begin-n 9) (tt-mirror--rga-line nil)
        (tt-mirror--rga-line-request '("w33" "b" "rev"))
        (tt-mirror-last-snapshot '(:minibuffer-window-id "w33"
                                   :minibuffer-selected t))
        (tt-mirror--rga-held nil))
    (cl-letf (((symbol-function 'window-parameter) (lambda (&rest _) nil)))
      (should (tt-mirror--rga-hold-event ?a)))))

;; A plain character after C-x is not a meta edit: C-x b sends both keys.
(ert-deftest tt-mirror-native-single-plain-key-is-not-taken-as-meta ()
  (let (sent held)
    (cl-letf (((symbol-function 'tt-mirror-native--ensure-remote-selection) #'ignore)
              ((symbol-function 'this-command-keys-vector) (lambda () [98]))
              ((symbol-function 'tt-mirror--rga-hold-event)
               (lambda (ev) (push ev held) t))
              ((symbol-function 'tt-mirror--rga-line-event) #'ignore)
              ((symbol-function 'tt-mirror-send-event) (lambda (ev) (push ev sent))))
      (let ((tt-mirror--rga-held nil)) (tt-mirror-native-type-sequence))
      (should-not held)
      (should (equal sent '(98))))))

;; Never hold keys for the region shown before an ordinary command.
(ert-deftest tt-mirror-rga-holds-only-after-post-command-begin ()
  (let ((tt-mirror-line-mode-enabled t) (tt-mirror-native-frame-enabled t)
        (tt-mirror--native-frame (selected-frame))
        (tt-mirror--keyboard-role 'keyboard)
        (tt-mirror--rga-line nil) (tt-mirror--rga-line-request nil)
        (tt-mirror--rga-begin-n nil) (tt-mirror--rga-command-n 4)
        (tt-mirror--rga-held nil) (tt-mirror--rga-held-since nil)
        (tt-mirror--connected t) (tt-mirror--input-connection 'fake)
        (tt-mirror--queued-events nil)
        (tt-mirror--inflight-items (list (list :n 4 :bytes "c")))
        (tt-mirror-rga-hold-limit 60)
        (requests 0))
    (cl-letf (((symbol-function 'tt-mirror--rga-request-key)
               (lambda (_) (list "w33" "b" "rev")))
              ((symbol-function 'tt-mirror--rga-window-selected-p)
               (lambda (id) (equal id "w33")))
              ((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'tt-mirror--send-line-now)
               (lambda (&rest _) (cl-incf requests) 9)))
      (tt-mirror--rga-maybe-request nil)
      (should (= requests 0))
      (should-not (tt-mirror--rga-hold-event ?l))
      (setq tt-mirror--inflight-items nil)
      (tt-mirror--rga-reconcile '(:acked 3))
      (should (= requests 0))
      (tt-mirror--rga-reconcile '(:acked 4))
      (should (= requests 1))
      (should (= tt-mirror--rga-begin-n 9))
      (should (tt-mirror--rga-hold-event ?l))
      (should (tt-mirror--rga-hold-event ?a))
      (should (equal tt-mirror--rga-held '(?l ?a))))))

;; With no input region any more, keys held for a cancelled BEGIN go as keys.
(ert-deftest tt-mirror-rga-held-keys-go-out-when-nothing-is-wanted ()
  (let ((tt-mirror-line-mode-enabled t)
        (tt-mirror--rga-line nil) (tt-mirror--rga-line-request nil)
        (tt-mirror--rga-begin-n nil)
        (tt-mirror--rga-held (list ?x)) (tt-mirror--rga-held-since 1.0) sent)
    (cl-letf (((symbol-function 'tt-mirror--rga-request-key) (lambda (_) nil))
              ((symbol-function 'tt-mirror-send-event) (lambda (ev) (push ev sent))))
      (tt-mirror--rga-maybe-request nil)
      (should (equal sent '(?x)))
      (should-not tt-mirror--rga-held))))

;; Held keys are never stuck: after the limit they are sent as keys.
(ert-deftest tt-mirror-rga-held-keys-wait-while-a-begin-is-out ()
  (let ((tt-mirror--rga-line nil) (tt-mirror--rga-begin-n 9)
        (tt-mirror-rga-hold-limit 1.5)
        (tt-mirror--rga-held (list ?x)) sent rearmed)
    (let ((tt-mirror--rga-held-since (- (float-time) 1.6)))
      (cl-letf (((symbol-function 'tt-mirror-send-event) (lambda (ev) (push ev sent)))
                ((symbol-function 'run-at-time) (lambda (&rest _) (setq rearmed t))))
        (tt-mirror--rga-hold-expired tt-mirror--rga-held-since)
        (should-not sent)
        (should rearmed)
        ;; Past three times the limit the keys go out.
        (setq tt-mirror--rga-held-since (- (float-time) 5.0))
        (cl-letf (((symbol-function 'tt-mirror--rga-line-event) #'ignore))
          (tt-mirror--rga-hold-expired tt-mirror--rga-held-since))
        (should (equal sent '(?x)))))))

(ert-deftest tt-mirror-same-size-is-sent-once-per-connection ()
  (let ((tt-mirror--last-sent-size nil) (tt-mirror--input-connection 'c1) lines)
    (cl-letf (((symbol-function 'tt-mirror--send-input-line)
               (lambda (l) (push l lines) t)))
      (should (tt-mirror--send-size-once 76 77))
      (should (tt-mirror--send-size-once 76 77))
      (should (= (length lines) 1))
      (tt-mirror--send-size-once 76 40)
      (should (= (length lines) 2))
      ;; A new connection gets the size again.
      (setq tt-mirror--input-connection 'c2)
      (tt-mirror--send-size-once 76 40)
      (should (= (length lines) 3)))))

(ert-deftest tt-mirror-rga-held-keys-expire ()
  (let ((tt-mirror--rga-line nil) (tt-mirror--rga-begin-n nil)
        (tt-mirror--rga-held (list ?x ?y)) (tt-mirror--rga-held-since 5.0) sent)
    (cl-letf (((symbol-function 'tt-mirror-send-event) (lambda (ev) (push ev sent)))
              ((symbol-function 'tt-mirror--rga-line-event) #'ignore))
      (tt-mirror--rga-hold-expired 4.0)
      (should-not sent)
      (tt-mirror--rga-hold-expired 5.0)
      (should (equal (reverse sent) '(?x ?y))))))

;; Phone1: with Zone's minibuffer selected the snapshot names no selected
;; leaf; the redraw left the first leaf selected and the phone told Zone to
;; select it, so the rest of a C-x b name went into that window's REPL.
(ert-deftest tt-mirror-native-minibuffer-keeps-the-selected-leaf ()
  (let* ((frame (selected-frame))
         (tree '(:type split :axis horizontal :edges (0 0 80 24)
                 :children ((:type leaf :edges (0 0 40 24) :window-id "w1")
                            (:type leaf :edges (40 0 80 24) :window-id "w2"))))
         (windows '((:id "w1" :buffer-id "b1" :rows ("alpha") :mode-line-present nil)
                    (:id "w2" :buffer-id "b2" :rows ("beta") :mode-line-present nil)))
         (base (list :host-id "h" :frame-id "f" :selected-window-id "w2"
                     :tree tree :windows windows :minibuffer "" :mini-rows 1))
         (mini (list :host-id "h" :frame-id "f" :selected-window-id nil
                     :tree tree :windows windows :minibuffer-active t
                     :minibuffer-selected t :minibuffer "Switch to buffer: "
                     :minibuffer-point 18 :mini-rows 1)))
    (unwind-protect
        (progn
          (tt-mirror-native-apply-frame frame base)
          (tt-mirror-native-apply-frame frame mini)
          (should (equal (window-parameter (frame-selected-window frame)
                                           'tt-mirror-remote-window-id)
                         "w2"))
          (tt-mirror-native-apply-frame frame mini)
          (should (equal (window-parameter (frame-selected-window frame)
                                           'tt-mirror-remote-window-id)
                         "w2")))
      (tt-mirror-native-detach-frame frame))))

(ert-deftest tt-mirror-native-no-select-while-host-minibuffer-is-selected ()
  (let* ((frame (selected-frame)) (selects nil)
         (tt-mirror--keyboard-role 'keyboard)
         (tt-mirror--requested-window-id "w2")
         (tt-mirror--connected t) (tt-mirror--input-connection 'fake)
         (tt-mirror-last-snapshot '(:minibuffer-selected t)))
    (cl-letf (((symbol-function 'frame-selected-window) (lambda (&rest _) 'win))
              ((symbol-function 'window-parameter) (lambda (&rest _) "w1"))
              ((symbol-function 'frame-parameter) (lambda (&rest _) '("h" . "f")))
              ((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'tt-mirror--send-selection-now)
               (lambda (id) (push id selects) t)))
      (tt-mirror-native--ensure-remote-selection frame)
      (should-not selects)
      (tt-mirror-native--ensure-remote-selection frame t)
      (should (equal selects '("w1")))
      (setq tt-mirror--requested-window-id "w2" selects nil
            tt-mirror-last-snapshot '(:minibuffer-selected nil))
      (tt-mirror-native--ensure-remote-selection frame)
      (should (equal selects '("w1"))))))

(ert-deftest tt-mirror-rga-refused-begin-sends-held-keys ()
  (let ((tt-mirror--rga-begin-n 9) (tt-mirror--rga-line nil)
        (tt-mirror--rga-line-request '("w" "b" "rev"))
        (tt-mirror--rga-held (list ?a ?b)) sent)
    (cl-letf (((symbol-function 'tt-mirror--rga-restore) #'ignore)
              ((symbol-function 'tt-mirror--rga-maybe-request) #'ignore)
              ((symbol-function 'tt-mirror-send-event) (lambda (ev) (push ev sent))))
      (tt-mirror--rga-reconcile '(:acked 8))
      (should-not sent)
      (tt-mirror--rga-reconcile '(:acked 9))
      (should (equal (reverse sent) '(?a ?b)))
      (should-not tt-mirror--rga-begin-n))))

;; M-DEL typed as one event keeps a one-event key vector.
(ert-deftest tt-mirror-native-single-event-meta-del-is-a-line-edit ()
  (let (line-events sent)
    (cl-letf (((symbol-function 'tt-mirror-native--ensure-remote-selection) #'ignore)
              ((symbol-function 'this-command-keys-vector)
               (lambda () (vector (aref (kbd "M-DEL") 0))))
              ((symbol-function 'tt-mirror--rga-hold-event) #'ignore)
              ((symbol-function 'tt-mirror--rga-line-event)
               (lambda (ev) (push ev line-events) t))
              ((symbol-function 'tt-mirror-send-event) (lambda (ev) (push ev sent))))
      (let ((tt-mirror--rga-held nil)) (tt-mirror-native-type-sequence))
      (should (equal line-events (list (aref (kbd "M-DEL") 0))))
      (should-not sent))))

;; A line edit is consumed whatever the painter returns.
(ert-deftest tt-mirror-rga-line-event-consumes-an-applied-edit ()
  (let ((tt-mirror-line-mode-enabled t)
        (tt-mirror--rga-line (list :window "w" :text "ab"))
        (tt-mirror-last-snapshot nil) applied)
    (cl-letf (((symbol-function 'window-parameter) (lambda (&rest _) "w"))
              ((symbol-function 'tt-mirror--rga-apply-operation)
               (lambda (op) (push op applied) nil)))
      (should (eq t (tt-mirror--rga-line-event (aref (kbd "M-b") 0))))
      (should (equal applied '(:backward-word))))))

;; With the native frame, a RET that ends a grant is not retyped through the
;; prompt-edit path.
(ert-deftest tt-mirror-native-ret-after-grant-skips-prompt-edit ()
  (let ((tt-mirror-line-mode-enabled t) (tt-mirror-native-frame-enabled t)
        (tt-mirror--native-frame 'frame)
        (tt-mirror--rga-line-request nil)
        (tt-mirror--rga-line (list :window "w" :ending 7))
        (tt-mirror--line-edit nil) started)
    (cl-letf (((symbol-function 'frame-live-p) (lambda (_) t))
              ((symbol-function 'tt-mirror--start-line-edit)
               (lambda () (setq started t))))
      (should-not (tt-mirror--line-edit-event ?\C-m))
      (should-not started))))

;; Phone1: keys typed before the first minibuffer snapshot, with no grant and
;; no request, went to the prompt-edit path and were rebuilt on a stale base.
(ert-deftest tt-mirror-native-frame-never-uses-prompt-edit ()
  (let ((tt-mirror-line-mode-enabled t) (tt-mirror-native-frame-enabled t)
        (tt-mirror--native-frame 'frame)
        (tt-mirror--rga-line-request nil) (tt-mirror--rga-line nil)
        (tt-mirror--line-edit nil) started)
    (cl-letf (((symbol-function 'frame-live-p) (lambda (_) t))
              ((symbol-function 'tt-mirror--start-line-edit)
               (lambda () (setq started t))))
      (should-not (tt-mirror--line-edit-event ?c))
      (should-not started))))

(ert-deftest tt-mirror-rga-lost-grant-drops-only-line-replay ()
  (let ((tt-mirror--rga-line (list :id "grant" :text "local"))
        (kill-ring nil)
        (tt-mirror-lost-lines-buffer " *tt-lost-test*")
        (tt-mirror--rga-line-request '("w" "b" 1))
        (tt-mirror--inflight-items
         '((:n 1 :line-kind "OP") (:n 2 :bytes "x")))
        (tt-mirror--queued-events
         '((:line-kind "OP") (:bytes "y")))
        (tt-mirror--connection nil) (tt-mirror--input-connection nil)
        (tt-mirror--want nil))
    (tt-mirror--input-lost)
    (should-not tt-mirror--rga-line-request)
    (should-not tt-mirror--rga-line)
    (should (equal (car kill-ring) "local"))
    (should (equal (mapcar (lambda (item) (plist-get item :n))
                           tt-mirror--inflight-items)
                   '(2)))
    (should (equal tt-mirror--queued-events '((:bytes "y"))))))

(ert-deftest tt-mirror-rga-request-identity-includes-buffer ()
  (let ((first '(:windows ((:id "w" :buffer-id "first" :selected t
                            :input-region (:revision 7)))))
        (second '(:windows ((:id "w" :buffer-id "second" :selected t
                             :input-region (:revision 7))))))
    (should (equal (tt-mirror--rga-request-key first) '("w" "first" 7)))
    (should (equal (tt-mirror--rga-request-key second) '("w" "second" 7)))
    (should-not (equal (tt-mirror--rga-request-key first)
                       (tt-mirror--rga-request-key second)))))

(ert-deftest tt-native-relay-global-mode-owns-only-relay-buffer ()
  (unwind-protect
      (let ((base (get-buffer-create tt-native-relay-view-buffer-name)))
          (with-current-buffer base
            (setq tt-mirror--buffer-input-mode t))
          (cl-letf (((symbol-function 'tt-native-relay--connected-p)
                     (lambda () t)))
            (tt-native-relay-global-mode 1)
            (let ((view (get-buffer tt-native-relay-view-buffer-name)))
              (should tt-native-relay-global-mode)
              (should (eq (buffer-base-buffer view) base))
              (should (buffer-local-value 'tt-native-relay-mode view))
              (should-not (buffer-local-value 'tt-mirror--buffer-input-mode view)))
            (with-temp-buffer (should-not tt-native-relay-mode))
            (tt-native-relay-global-mode -1)
            (should (eq (get-buffer tt-native-relay-view-buffer-name) base))
            (should (buffer-local-value 'tt-mirror--buffer-input-mode base))))
    (tt-native-relay-global-mode -1)
    (when-let* ((buffer (get-buffer tt-native-relay-view-buffer-name)))
      (kill-buffer buffer))))

(ert-deftest tt-native-relay-global-mode-rolls-back-without-connection ()
  (cl-letf (((symbol-function 'tt-native-relay--connected-p) (lambda () nil)))
    (should-error (tt-native-relay-global-mode 1) :type 'user-error)
    (should-not tt-native-relay-global-mode)))

(provide 'test-native-relay)

;; Phone2's keyboard sends `backspace', not DEL (127).  Under a grant it ended
;; the grant and reached Zone as a key; the phone showed the line twice
;; ("I I typed OK", phone2, 2026-12-21).
(ert-deftest tt-mirror-rga-backspace-symbol-is-a-line-edit ()
  (should (eq (tt-mirror--line-edit-operation 'backspace) :delete-backward))
  (should-not (tt-mirror--line-edit-operation 'M-backspace))
  (let ((tt-mirror-line-mode-enabled t)
        (tt-mirror--rga-line (list :id "grant" :window "w" :text "abc" :point 3))
        applied)
    (cl-letf (((symbol-function 'tt-mirror--rga-window-selected-p) (lambda (_) t))
              ((symbol-function 'tt-mirror--rga-apply-operation)
               (lambda (op) (push op applied) t))
              ((symbol-function 'tt-mirror--rga-finish)
               (lambda (&rest _) (push 'end applied))))
      (should (tt-mirror--rga-line-event 'backspace))
      (should (equal applied '(:delete-backward)))
      (should-not (tt-mirror--rga-line-event 'M-backspace))
      (should (equal applied '(end :delete-backward))))))

;; phone2, 2026-12-21: a redraw put the line back at window point minus the
;; host's offset, short by one character per wrapped row ("MyMy one
;; sentence"), and a repaint before any redraw doubled the first letter ("MMy
;; o").  The line is now found by its text.
(defun tt-mirror-test--restore-in (contents wp region state &optional payload after)
  "Restore CONTENTS at window point WP, then run AFTER if supplied."
  (let ((buffer (generate-new-buffer " *tt-restore-test*"))
        (window (selected-window))
        (old (window-buffer (selected-window))))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert contents)
            (setq-local tt-mirror-native--payload payload))
          (set-window-buffer window buffer)
          (set-window-point window wp)
          (let ((tt-mirror--rga-line state)
                (tt-mirror-last-snapshot '(:acked 0)))
            (cl-letf (((symbol-function 'tt-mirror--rga-projection-window)
                       (lambda (&rest _) window))
                      ((symbol-function 'tt-mirror--rga-region)
                       (lambda (&rest _) region)))
              (tt-mirror--rga-restore t)
              (when after (funcall after))
              (list (with-current-buffer buffer (buffer-string))
                    (plist-get tt-mirror--rga-line :buffer-start)))))
      (set-window-buffer window old)
      (kill-buffer buffer))))

(ert-deftest tt-mirror-rga-restore-finds-a-wrapped-line ()
  ;; Zone wrapped "My one sentence" after "one"; the word-wrap dropped the
  ;; space, and the projection joined the rows with a newline.
  (let* ((contents "agent: hi\n> My one\nsentence")
         (result (tt-mirror-test--restore-in
                  contents (1+ (length contents))
                  '(:text "My one sentence" :point 15)
                  (list :id "g" :window "w" :text "My one sentence is"
                        :point 18 :painted "My one sentence is"
                        :buffer-start 99))))
    (should (equal (car result) "agent: hi\n> My one sentence is"))
    (should (= (cadr result) 13))))

(ert-deftest tt-mirror-rga-restore-finds-a-line-wrapped-mid-word ()
  ;; A full row wraps inside a word: one newline, no dropped space.
  (let* ((contents "> My one sen\ntence")
         (result (tt-mirror-test--restore-in
                  contents (1+ (length contents))
                  '(:text "My one sentence" :point 15)
                  (list :id "g" :window "w" :text "My one sentence!"
                        :point 16))))
    (should (equal (car result) "> My one sentence!"))))

(ert-deftest tt-mirror-rga-restore-skips-the-continuation-mark ()
  ;; Zone's tty frame ends each wrapped row with "\\" (phone2, 2026-12-21:
  ;; 271 of 325 repaints of a wrapped line painted nothing, and the line
  ;; lagged by a round trip).
  (let* ((contents "> My one sen\\\ntence\\\nis")
         (result (tt-mirror-test--restore-in
                  contents (1+ (length contents))
                  '(:text "My one sentenceis" :point 17)
                  (list :id "g" :window "w" :text "My one sentenceis!"
                        :point 18))))
    (should (equal (car result) "> My one sentenceis!"))))

(ert-deftest tt-mirror-rga-restore-finds-a-line-with-hidden-stars ()
  ;; An agent-chat REPL hides the stars of *shell*, so Zone's screen row
  ;; reads "go to shell now" while the line is "go to *shell* now" (Joe,
  ;; phone2, 2026-12-21: typing *shell* made line mode glitch).
  (let* ((contents "> go to shell now")
         (result (tt-mirror-test--restore-in
                  contents (1+ (length contents))
                  '(:text "go to *shell* now" :point 17)
                  (list :id "g" :window "w" :text "go to *shell* now!"
                        :point 18))))
    (should (equal (car result) "> go to *shell* now!"))))

(ert-deftest tt-mirror-rga-decorate-matches-agent-chat ()
  (with-temp-buffer
    (insert "> see *shell* and **this** and `code` and 2*3")
    (tt-mirror--rga-decorate 3 (point-max))
    (goto-char (point-min))
    (search-forward "shell")
    (should (eq (get-text-property (1- (point)) 'face) 'italic))
    (should (equal (get-text-property (point) 'display) ""))
    (should (equal (get-text-property (- (point) 6) 'display) ""))
    (search-forward "this")
    (should (eq (get-text-property (1- (point)) 'face) 'bold))
    (search-forward "code")
    (should (get-text-property (1- (point)) 'face))
    (search-forward "2*3")
    (should-not (get-text-property (- (point) 2) 'display))))

(ert-deftest tt-mirror-rga-restore-skips-the-line-number-gutter ()
  (let* ((contents "  1 > My one\n    sentence")
         (result (tt-mirror-test--restore-in
                  contents (1+ (length contents))
                  '(:text "My one sentence" :point 15)
                  (list :id "g" :window "w" :text "My one sentence!"
                        :point 16)
                  '(:line-number-width 4))))
    (should (equal (car result) "  1 > My one sentence!"))))

(ert-deftest tt-mirror-rga-restore-before-a-redraw-keeps-the-painted-line ()
  ;; The buffer still holds this terminal's own "My o"; the snapshot says the
  ;; host has "My ".  Window point minus 3 used to land inside the painted
  ;; text and give "MMy o".
  (let* ((contents "x> My o")
         (result (tt-mirror-test--restore-in
                  contents 8 '(:text "My " :point 3)
                  (list :id "g" :window "w" :text "My o" :point 4
                        :painted "My o" :buffer-start 4))))
    (should (equal (car result) "x> My o"))))

(ert-deftest tt-mirror-rga-restore-paints-nothing-when-the-line-is-absent ()
  (let* ((contents "x> something else")
         (result (tt-mirror-test--restore-in
                  contents (1+ (length contents)) '(:text "My " :point 3)
                  (list :id "g" :window "w" :text "My o" :point 4
                        :painted "My o" :buffer-start 4))))
    (should (equal (car result) "x> something else"))))


;;; test-native-relay.el ends here

(ert-deftest tt-mirror-native-gui-only-keys-go-to-host ()
  ;; On Android C-SPC is event 67108896, not NUL; the map's [t] default lost
  ;; to the global `set-mark-command' and the mark was set on the phone.
  (let ((map tt-mirror-native-input-mode-map))
    (dolist (keys (list (kbd "C-SPC") (kbd "C-/") (kbd "C-1")
                        (kbd "C-<right>") (kbd "M-<left>") (kbd "S-<down>")))
      (should (eq (lookup-key map keys) #'tt-mirror-type)))
    ;; The mirror's own controls are not replaced.
    (should (eq (lookup-key map (kbd "C-M-=")) #'tt-mirror-font-larger))
    (should (equal (tt-mirror-encode (aref (kbd "C-SPC") 0))
                   (unibyte-string 0)))))

(ert-deftest tt-mirror-native-c-c-l-goes-to-host ()
  ;; C-c l is a Zone command; the Android-local prefix is C-c L.
  (let ((map tt-mirror-native-input-mode-map))
    (should (eq (lookup-key map (kbd "C-c l")) #'tt-mirror-native-type-sequence))
    (should (eq (lookup-key map (kbd "C-c L f")) #'tt-mirror-native-local-frame))
    (should (eq (lookup-key map (kbd "C-c L o")) #'other-frame))))

(ert-deftest tt-ring-hands-over-unsent-draft-at-point-before-kill ()
  (let ((tt-mirror--line-edit '(:base "abc" :text "aXbc" :point 2))
        (tt-mirror--line-edit-timer nil)
        (tt-mirror--connection 'test-process)
        (tt-mirror--input-connection 'test-process)
        (tt-mirror--keyboard-role 'keyboard)
        (tt-mirror--connected t)
        (tt-mirror--rga-line nil)
        (tt-mirror--rga-held nil)
        (tt-mirror--rga-command-n nil)
        (tt-mirror-native-drafts-enabled nil)
        (tt-mirror--inflight-items nil)
        (tt-mirror--sent 0)
        (tt-mirror--hold 0)
        (kill-ring '("phone"))
        sent)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'tt-mirror--send-input-line)
               (lambda (line) (push line sent) t))
              ((symbol-function 'tt-mirror--predict) #'ignore)
              ((symbol-function 'tt-native-relay--sync-point) #'ignore))
      (tt-native-relay-kill-line)
      (tt-native-relay--edit-event ?z)
      ;; C-e, three deletes, aXbc, two C-b, then C-k and z. No RET.
      (should (equal (reverse sent)
                     '("KEY 1 057f7f7f615862630202\n" "KEY 2 0b\n" "KEY 3 7a\n")))
      (should (equal kill-ring '("phone"))))))

(ert-deftest tt-ring-commands-have-explicit-host-routing ()
  (dolist (key '("C-k" "C-y" "C-w" "M-d" "M-w" "M-y" "M-DEL" "M-<backspace>"))
    (should (eq (lookup-key tt-mirror-input-mode-map (kbd key)) #'tt-mirror-type))
    (should (memq (lookup-key tt-mirror-native-input-mode-map (kbd key))
                  '(tt-mirror-type tt-mirror-native-type-sequence)))
    (should (memq (lookup-key tt-native-relay-mode-map (kbd key))
                  '(tt-mirror-type tt-native-relay-kill-line tt-native-relay-yank
                    tt-native-relay-delete-backward-word)))))

;; Joe 2027-01-01: C-y and C-M-v run on Zone; the Android clipboard must be
;; typed in from the phone.  Each character takes a typed key's path.
(ert-deftest tt-mirror-native-paste-clipboard-types-each-character ()
  (let (sent)
    (cl-letf (((symbol-function 'gui-get-selection)
               (lambda (&rest _) (propertize "https://zone/é" 'face 'bold)))
              ((symbol-function 'tt-mirror-native--ensure-remote-selection) #'ignore)
              ((symbol-function 'tt-mirror--rga-hold-event) #'ignore)
              ((symbol-function 'tt-mirror--rga-line-event) #'ignore)
              ((symbol-function 'tt-mirror-native-draft-event) #'ignore)
              ((symbol-function 'tt-mirror--position-event) #'ignore)
              ((symbol-function 'tt-mirror--line-edit-event) #'ignore)
              ((symbol-function 'tt-mirror-send-event)
               (lambda (ev) (push ev sent))))
      (let ((tt-mirror--rga-held nil))
        (tt-mirror-native-paste-clipboard))
      (should (equal (concat (nreverse sent)) "https://zone/é"))
      (should (eq (lookup-key tt-mirror-native-input-mode-map (kbd "S-<insert>"))
                  #'tt-mirror-native-paste-clipboard))
      (should (eq (lookup-key tt-mirror-native-local-prefix-map (kbd "y"))
                  #'tt-mirror-native-paste-clipboard)))))

(ert-deftest tt-mirror-rga-restore-preserves-identical-host-faces ()
  (let* ((cue (propertize "take a look" 'face
                          '(:underline (:color "purple" :style wave))))
         (mark (propertize "㊫" 'face '(:foreground "green")))
         (host (concat cue " " mark " now"))
         (plain (substring-no-properties host))
         (result (tt-mirror-test--restore-in
                  (concat "> " host) (+ 3 (length host))
                  (list :text plain :point (length plain))
                  (list :window "w" :text plain :point (length plain)))))
    (should (equal-including-properties (car result) (concat "> " host)))))

(ert-deftest tt-mirror-rga-restore-preserves-prefix-and-suffix-faces ()
  (let* ((cue (propertize "take a look" 'face
                          '(:underline (:color "purple" :style wave))))
         (mark (propertize "㊫" 'face '(:foreground "green")))
         (host (concat cue " " mark " now"))
         (plain (substring-no-properties host)))
    (dolist (expected (list (concat cue " right " mark " now")
                            (concat "please " host)))
      (let* ((draft (substring-no-properties expected))
             (result (tt-mirror-test--restore-in
                      (concat "> " host) (+ 3 (length host))
                      (list :text plain :point (length plain))
                      (list :window "w" :text draft :point (length draft)))))
        (should (equal-including-properties (car result) (concat "> " expected)))))))

(ert-deftest tt-mirror-rga-restore-preserves-faces-across-wrap-and-gutter ()
  (let* ((wave '(:underline (:color "purple" :style wave)))
         (cue (propertize "look here" 'face wave))
         (mark (propertize "㊫" 'face '(:foreground "green")))
         (picture (concat "  1 > " (substring cue 0 7)
                          (propertize "\\\n    " 'face 'shadow)
                          (substring cue 7) " " mark))
         (plain "look here ㊫")
         (result (tt-mirror-test--restore-in
                  picture (1+ (length picture)) (list :text plain :point (length plain))
                  (list :window "w" :text "look here ㊫!" :point 12)
                  '(:line-number-width 4))))
    (should (equal-including-properties (car result)
                                        (concat "  1 > " cue " " mark "!")))))

(ert-deftest tt-mirror-rga-restore-keeps-host-face-with-hidden-markdown ()
  (let* ((bold (propertize "bold" 'face
                           '(bold (:underline (:color "purple" :style wave)))))
         (mark (propertize "㊫" 'face '(:foreground "green")))
         (picture (concat "> see " bold " " mark))
         (base "see **bold** ㊫")
         (result (car (tt-mirror-test--restore-in
                       picture (1+ (length picture))
                       (list :text base :point (length base))
                       (list :window "w" :text (concat base "!") :point (1+ (length base)))))))
    (should (equal result "> see **bold** ㊫!"))
    (dolist (i '(6 7 12 13))
      (should (equal (get-text-property i 'display result) "")))
    (should (equal (get-text-property 8 'face result) (get-text-property 0 'face bold)))
    (should (equal (get-text-property 15 'face result) (get-text-property 0 'face mark)))
    (should-not (get-text-property 16 'face result))))

(ert-deftest tt-mirror-native-restore-draft-preserves-host-faces ()
  (save-window-excursion
    (with-temp-buffer
      (let* ((window (selected-window))
             (face '(:underline (:color "purple" :style wave)))
             (host (propertize "hello" 'face face))
             (payload '(:id "w" :input-region (:text "hello" :point 5)))
             (tt-mirror-native--drafts (make-hash-table :test #'equal)))
        (set-window-buffer window (current-buffer))
        (insert "> " host)
        (set-window-point window (point-max))
        (puthash '("w" . "rev") '(:base "hello" :text "say hello" :point 9)
                 tt-mirror-native--drafts)
        (tt-mirror-native--restore-draft (current-buffer) payload window)
        (should (equal-including-properties (buffer-string) (concat "> say " host)))))))

(ert-deftest tt-mirror-rga-paint-change-keeps-restored-host-faces ()
  (let* ((cue (propertize "bold" 'face
                          '(bold (:underline (:color "purple" :style wave)))))
         (base "**bold**")
         (draft (concat base "!"))
         (result (car (tt-mirror-test--restore-in
                       (concat "> " cue) 7 (list :text base :point (length base))
                       (list :window "w" :text base :point (length base)) nil
                       (lambda ()
                         (tt-mirror--rga-paint-change
                          base draft (length draft)
                          (tt-mirror--rga-common-change base draft)))))))
    (should (equal result "> **bold**!"))
    (should (equal (get-text-property 4 'face result) (get-text-property 0 'face cue)))
    (should (equal (get-text-property 2 'display result) ""))
    (should-not (get-text-property 10 'face result))))
