;;; test-line-mode.el --- Host line grant checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'tt-mirror-host)
(require 'tt-mirror-terminal)
(require 'futon4a-together)

(defconst tt-line-test-client "11111111111111111111111111111111")
(defconst tt-line-test-viewer "22222222222222222222222222222222")

(ert-deftest tt-line-mode-is-enabled-by-default ()
  (should (default-value 'tt-mirror-line-mode-enabled)))

(defmacro tt-line-test-with-region (&rest body)
  "Run BODY with an agent-style input region displayed in a window."
  (declare (indent 0))
  `(let* ((buffer (generate-new-buffer " *tt-line-test*"))
          (window (selected-window))
          (old-buffer (window-buffer window))
          (tt-mirror-line-mode-enabled t)
          (tt-mirror--keyboard-owner tt-line-test-client)
          (tt-mirror--frame (window-frame window))
          (tt-mirror--line-grant nil)
          (tt-mirror--line-ended nil)
          (tt-mirror--window-ids nil)
          (tt-mirror--identity-counter 0))
     (unwind-protect
         (progn
           (set-window-buffer window buffer)
           (with-current-buffer buffer
             (insert "prompt> abc")
             (setq-local agent-chat--input-start (copy-marker 9))
             (goto-char (point-max)))
           (set-window-point window (with-current-buffer buffer (point-max)))
           (let* ((window-id (tt-mirror--protocol-id
                              window 'tt-mirror--window-ids "w"))
                  (region (tt-mirror--window-input-region window))
                  (revision (plist-get region :revision)))
             ,@body))
       (when (fboundp 'tt-mirror--line-end)
         (tt-mirror--line-end 'test-cleanup))
       (set-window-buffer window old-buffer)
       (kill-buffer buffer))))

(ert-deftest tt-line-host-grants-and-applies-id-operation ()
  (tt-line-test-with-region
    (should (tt-mirror--line-begin
             tt-line-test-client
             (list :window window-id :revision revision)))
    (let ((grant-id (plist-get tt-mirror--line-grant :id)))
      (should (tt-mirror--line-apply
               tt-line-test-client
               `(:grant ,grant-id
                 :point 3
                 :op ((op . "insert") (id "phone" 4) (after "host" 2)
                      (text . "X") (attrs (author . "phone"))))))
      (should (equal (with-current-buffer buffer (buffer-string))
                     "prompt> abXc")))))

(ert-deftest tt-line-host-does-not-publish-display-masked-input ()
  (with-temp-buffer
    (insert "secret")
    (add-text-properties (point-min) (point-max) '(display "*"))
    (goto-char (point-max))
    (cl-letf (((symbol-function 'minibufferp) (lambda (&optional _) t))
              ((symbol-function 'minibuffer-prompt-end)
               (lambda () (point-min))))
      (should-not (tt-mirror--input-region)))))

(ert-deftest tt-line-host-prunes-unpublished-protocol-identities ()
  (let* ((frame (selected-frame))
         (window (selected-window))
         (shown (window-buffer window))
         (hidden (generate-new-buffer " *tt-hidden-id*"))
         (tt-mirror--frame-ids `((,frame . "f1")))
         (tt-mirror--window-ids `((,window . "w1") (dead . "w2")))
         (tt-mirror--buffer-ids `((,shown . "b1") (,hidden . "b2"))))
    (unwind-protect
        (progn
          (tt-mirror--prune-protocol-ids frame)
          (should (equal tt-mirror--frame-ids `((,frame . "f1"))))
          (should (equal tt-mirror--window-ids `((,window . "w1"))))
          (should (equal tt-mirror--buffer-ids `((,shown . "b1")))))
      (kill-buffer hidden))))

(ert-deftest tt-line-host-refuses-viewer-and-stale-revision ()
  (tt-line-test-with-region
    (should-not (tt-mirror--line-begin
                 tt-line-test-viewer
                 (list :window window-id :revision revision)))
    (should-not (tt-mirror--line-begin
                 tt-line-test-client
                 (list :window window-id :revision "stale")))
    (should-not tt-mirror--line-grant)))

(ert-deftest tt-line-host-competing-edit-ends-grant ()
  (tt-line-test-with-region
    (tt-mirror--line-begin tt-line-test-client
                           (list :window window-id :revision revision))
    (let ((grant-id (plist-get tt-mirror--line-grant :id)))
      (add-hook 'after-change-functions #'tt-mirror--line-after-change)
      (unwind-protect
          (with-current-buffer buffer
            (goto-char 10)
            (insert "H"))
        (remove-hook 'after-change-functions #'tt-mirror--line-after-change))
      (tt-mirror--line-reconcile)
      (should-not tt-mirror--line-grant)
      (should (equal (plist-get tt-mirror--line-ended :id) grant-id))
      (should (eq (plist-get tt-mirror--line-ended :reason) 'host-edit)))))

(ert-deftest tt-line-host-client-end-wins-over-pending-check ()
  "A client's END on a live grant ends it as `client-ended' even when a
change to the buffer is still waiting to be checked (Joe, 2027-01-02: RET
in an agent REPL put the sent line on the kill ring)."
  (tt-line-test-with-region
    (tt-mirror--line-begin tt-line-test-client
                           (list :window window-id :revision revision))
    (let ((grant-id (plist-get tt-mirror--line-grant :id)))
      (add-hook 'after-change-functions #'tt-mirror--line-after-change)
      (unwind-protect
          (with-current-buffer buffer
            (goto-char 10)
            (insert "H"))
        (remove-hook 'after-change-functions #'tt-mirror--line-after-change))
      (should tt-mirror--line-dirty)
      ;; Another client's END, or a stale grant id, is still refused.
      (should-not (tt-mirror--line-client-end tt-line-test-viewer
                                              (list :grant grant-id)))
      (should-not (tt-mirror--line-client-end tt-line-test-client
                                              (list :grant "stale")))
      (should tt-mirror--line-grant)
      (should (tt-mirror--line-client-end tt-line-test-client
                                          (list :grant grant-id)))
      (should-not tt-mirror--line-grant)
      (should (eq (plist-get tt-mirror--line-ended :reason) 'client-ended)))))

(ert-deftest tt-line-host-change-outside-grant-does-not-end-it ()
  (tt-line-test-with-region
    (tt-mirror--line-begin tt-line-test-client
                           (list :window window-id :revision revision))
    (add-hook 'after-change-functions #'tt-mirror--line-after-change)
    (unwind-protect
        (with-current-buffer buffer
          (goto-char (point-min))
          (insert "outside "))
      (remove-hook 'after-change-functions #'tt-mirror--line-after-change))
    (tt-mirror--line-reconcile)
    (should tt-mirror--line-grant)))

(defun tt-line-test-insert-x-after-b (grant-id)
  "Apply the phone's insertion of X after host character 2 (\"b\")."
  (tt-mirror--line-apply
   tt-line-test-client
   `(:grant ,grant-id :point 3
     :op ((op . "insert") (id "phone" 4) (after "host" 2)
          (text . "X") (attrs (author . "phone"))))))

(defmacro tt-line-test-host-change (&rest body)
  "Run BODY in the test buffer as an unowned host change, then reconcile."
  (declare (indent 0))
  `(progn
     (add-hook 'after-change-functions #'tt-mirror--line-after-change)
     (unwind-protect (with-current-buffer buffer ,@body)
       (remove-hook 'after-change-functions #'tt-mirror--line-after-change))
     (tt-mirror--line-reconcile)))

(ert-deftest tt-line-host-agent-output-above-prompt-keeps-grant ()
  ;; 2026-12-20, phone1: agent output arriving in a REPL ended every grant.
  (tt-line-test-with-region
    (tt-mirror--line-begin tt-line-test-client
                           (list :window window-id :revision revision))
    (let ((grant-id (plist-get tt-mirror--line-grant :id)))
      (tt-line-test-host-change
        (goto-char (point-min))
        (insert "reply from agent\n")
        (set-marker agent-chat--input-start (+ 9 17)))
      (should (equal (plist-get tt-mirror--line-grant :id) grant-id))
      (should (tt-line-test-insert-x-after-b grant-id))
      (should (equal (with-current-buffer buffer (buffer-string))
                     "reply from agent\nprompt> abXc")))))

(ert-deftest tt-line-host-prompt-redraw-with-same-input-keeps-grant ()
  ;; agent-chat's prompt repair deletes prompt+input and reinserts both.
  (tt-line-test-with-region
    (tt-mirror--line-begin tt-line-test-client
                           (list :window window-id :revision revision))
    (let ((grant-id (plist-get tt-mirror--line-grant :id)))
      (tt-line-test-host-change
        (delete-region 1 (point-max))
        (insert "status line\nprompt> ")
        (set-marker agent-chat--input-start (point))
        (insert "abc"))
      (should (equal (plist-get tt-mirror--line-grant :id) grant-id))
      (should (tt-line-test-insert-x-after-b grant-id))
      (should (equal (with-current-buffer buffer (buffer-string))
                     "status line\nprompt> abXc")))))

(ert-deftest tt-line-host-property-repair-keeps-grant ()
  (tt-line-test-with-region
    (tt-mirror--line-begin tt-line-test-client
                           (list :window window-id :revision revision))
    (tt-line-test-host-change
      (put-text-property 9 (point-max) 'face 'bold))
    (should tt-mirror--line-grant)))

(ert-deftest tt-line-host-input-text-change-ends-grant ()
  ;; The bad case the reconcile exists for: the host edits the input itself.
  (tt-line-test-with-region
    (tt-mirror--line-begin tt-line-test-client
                           (list :window window-id :revision revision))
    (tt-line-test-host-change
      (goto-char (point-max))
      (insert "Z"))
    (should-not tt-mirror--line-grant)
    (should (eq (plist-get tt-mirror--line-ended :reason) 'host-edit))))

;;; test-line-mode.el ends here

(ert-deftest tt-mirror-host-tick-reads-acks-written-after-the-command ()
  ;; phoneclient can publish key N after post-command-hook read the file;
  ;; with no further command the tick must still pick the number up.
  (let* ((file (make-temp-file "tt-acks"))
         (id (make-string 32 ?a))
         (proc (make-pipe-process :name "tt-ack-test" :noquery t))
         (tt-mirror--phoneclient-acks-file file)
         (tt-mirror--clients (list proc))
         (tt-mirror--ack-refresh-pending nil))
    (unwind-protect
        (progn
          (process-put proc 'tt-mirror-client-id id)
          (process-put proc 'tt-mirror-key-acked 4)
          (write-region (format "%s 5\n" id) nil file nil 'silent)
          (cl-letf (((symbol-function 'tt-mirror--capture-shown-frame)
                     (lambda () nil))
                    ((symbol-function 'tt-mirror--slot-free-p)
                     (lambda (&rest _) nil))
                    ((symbol-function 'input-pending-p) (lambda (&rest _) nil)))
            (process-put proc 'tt-mirror-outstanding nil)
            (tt-mirror--tick-1))
          (should (= (process-get proc 'tt-mirror-key-acked) 5))
          ;; While input is still pending the number is not taken.
          (write-region (format "%s 6\n" id) nil file nil 'silent)
          (cl-letf (((symbol-function 'tt-mirror--capture-shown-frame)
                     (lambda () nil))
                    ((symbol-function 'tt-mirror--slot-free-p)
                     (lambda (&rest _) nil))
                    ((symbol-function 'input-pending-p) (lambda (&rest _) t)))
            (tt-mirror--tick-1))
          (should (= (process-get proc 'tt-mirror-key-acked) 5)))
      (delete-process proc)
      (delete-file file))))

(defun tt-line-test-reconnect (delivered &optional change)
  "Deliver DELIVERED of three edits, then reconnect the two ends in memory."
  (tt-line-test-with-region
    (save-window-excursion
      (let* ((display (split-window window))
             (projection (generate-new-buffer " *tt-line-projection*"))
             (proc (make-pipe-process :name "tt-line-test" :noquery t))
             (tt-mirror--input-connection proc)
             (tt-mirror--connection nil)
             (tt-mirror--client-id tt-line-test-client)
             (tt-mirror--want t)
             (tt-mirror--connected t)
             (tt-mirror--keyboard-role 'keyboard)
             (tt-mirror-native-frame-enabled t)
             (tt-mirror--native-frame (selected-frame))
             (tt-mirror--sent 0)
             (tt-mirror--inflight-items nil)
             (tt-mirror--queued-events nil)
             (tt-mirror-last-snapshot nil)
             (tt-mirror--hold nil)
             (tt-mirror--rga-line nil)
             (tt-mirror--rga-line-request nil)
             (tt-mirror--rga-begin-n nil)
             (tt-mirror--rga-held nil)
             (tt-mirror-lost-lines-buffer " *tt-line-reconnect-lost*")
             (kill-ring nil)
             (buffer-id "b1")
             (acked 0)
             sent)
        (unwind-protect
            (progn
              (set-window-buffer display projection)
              (process-put proc 'tt-mirror-client-id tt-line-test-client)
              (cl-letf (((symbol-function 'tt-mirror--rga-projection-window)
                         (lambda (&rest _) display))
                        ((symbol-function 'tt-mirror--rga-window-selected-p)
                         (lambda (_) t))
                        ((symbol-function 'tt-mirror--schedule-retry) #'ignore)
                        ((symbol-function 'tt-mirror--send-input-line)
                         (lambda (line) (push line sent) t)))
                (cl-labels
                    ((snapshot ()
                       (let ((input (tt-mirror--window-input-region window)))
                         (process-put proc 'tt-mirror-key-acked acked)
                         (setq tt-mirror-last-snapshot
                               (tt-mirror--client-snapshot
                                proc (list :windows
                                           (list (list :id window-id :selected t
                                                       :buffer-id buffer-id
                                                       :input-region input)))))
                         (with-current-buffer projection
                           (erase-buffer)
                           (insert "prompt> " (plist-get input :text)))
                         (set-window-point display (+ 9 (plist-get input :point)))
                         (tt-mirror--ack-inflight-items acked)
                         (tt-mirror--rga-reconcile tt-mirror-last-snapshot)))
                     (deliver ()
                       (let* ((item (car tt-mirror--inflight-items))
                              (payload (plist-get item :line-payload)))
                         (should (pcase (plist-get item :line-kind)
                                   ("BEGIN" (tt-mirror--line-begin tt-line-test-client payload))
                                   ("OP" (tt-mirror--line-apply tt-line-test-client payload))))
                         (setq acked (plist-get item :n))
                         (tt-mirror--ack-inflight-items acked))))
                  (with-current-buffer buffer (delete-region 9 (point-max)))
                  (snapshot)
                  (deliver)
                  (snapshot)
                  (let ((old-id (plist-get tt-mirror--rga-line :id))
                        (target (if (eq change 'typing) "abcd" "abc")))
                    (dolist (char (string-to-list "abc"))
                      (should (tt-mirror--rga-line-event char)))
                    ;; Apply a prefix without delivering any acknowledgement
                    ;; to the phone.  The old operations are still in flight.
                    (dolist (item (seq-take tt-mirror--inflight-items delivered))
                      (should (tt-mirror--line-apply
                               tt-line-test-client (plist-get item :line-payload))))
                    (tt-mirror--line-end 'owner-disconnected)
                    (pcase change
                      ('edit (with-current-buffer buffer
                               (goto-char (point-max))
                               (insert "b")))
                      ('buffer (setq buffer-id "b2")))
                    (cond
                     ((= delivered 0) (tt-mirror--input-lost))
                     ((eq change 'close)
                      (setq tt-mirror--connected nil)
                      (tt-mirror--close-input)
                      (setq proc (make-pipe-process :name "tt-line-test" :noquery t))
                      (process-put proc 'tt-mirror-client-id tt-line-test-client))
                     (t (setq tt-mirror--connected nil)))
                    (setq sent nil tt-mirror--input-connection proc)
                    (snapshot)
                    (setq tt-mirror--connected t)
                    (tt-mirror--flush-pending-input)
                    (when (eq change 'race)
                      (should (= (length sent) 1))
                      (let ((item (car tt-mirror--inflight-items)))
                        (should (equal (plist-get item :line-kind) "BEGIN"))
                        (with-current-buffer buffer (goto-char (point-max)) (insert "b"))
                        (should-not (tt-mirror--line-begin
                                     tt-line-test-client (plist-get item :line-payload)))
                        (setq acked (plist-get item :n))
                        (snapshot)
                        (should (= (length sent) 1))))
                    (when (memq change '(edit buffer race rebinding))
                      (when (eq change 'rebinding)
                        (deliver)
                        (setq buffer-id "b2")
                        (snapshot))
                      (should (= (length sent) (if (memq change '(race rebinding)) 1 0)))
                      (should-not tt-mirror--rga-line)
                      (should-not tt-mirror--inflight-items)
                      (should (equal (car kill-ring) "abc"))
                      (should (with-current-buffer tt-mirror-lost-lines-buffer
                                (string-match-p "abc" (buffer-string)))))
                    (unless (memq change '(edit buffer race rebinding))
                      (should (equal (mapcar (lambda (item) (plist-get item :line-kind))
                                             tt-mirror--inflight-items)
                                     '("BEGIN")))
                      (when (eq change 'typing)
                        (should (tt-mirror--rga-line-event ?d))
                        (should (= (length sent) 1)))
                      (deliver)
                      (snapshot)
                      (should-not (equal old-id (plist-get tt-mirror--rga-line :id)))
                      (should (equal (plist-get tt-mirror--rga-line :id)
                                     (plist-get tt-mirror--line-grant :id)))
                      (should (equal (with-current-buffer projection (buffer-string))
                                     (concat "prompt> " target)))
                      (should (= (length sent) (if (= delivered 3) 1 2)))
                      (when (< delivered 3)
                        (let* ((payload (plist-get (car tt-mirror--inflight-items)
                                                   :line-payload))
                               (op (plist-get payload :op)))
                          (should (equal (alist-get 'text op)
                                         (substring target delivered))))
                        (deliver))
                      (snapshot)
                      (should (equal (plist-get (tt-mirror--window-input-region window)
                                                :text) target))
                      (should-not kill-ring)
                      ;; A further edit uses the fresh grant's character ids.
                      (should (tt-mirror--rga-line-event ?e))
                      (deliver)
                      (should (equal (plist-get (tt-mirror--window-input-region window)
                                                :text) (concat target "e"))))
                    ;; No END, KEY, or submit, even on conflict.
                    (dolist (line sent)
                      (should (string-match-p "\\`LINE [0-9]+ \\(BEGIN\\|OP\\) " line)))))))
          (delete-process proc)
          (kill-buffer projection)
          (when (get-buffer tt-mirror-lost-lines-buffer)
            (kill-buffer tt-mirror-lost-lines-buffer)))))))

(ert-deftest tt-line-reconnect-none () (tt-line-test-reconnect 0))
(ert-deftest tt-line-reconnect-prefix () (tt-line-test-reconnect 1))
(ert-deftest tt-line-reconnect-all () (tt-line-test-reconnect 3))
(ert-deftest tt-line-reconnect-host-edit () (tt-line-test-reconnect 1 'edit))
(ert-deftest tt-line-reconnect-buffer-change () (tt-line-test-reconnect 1 'buffer))
(ert-deftest tt-line-reconnect-edit-after-begin () (tt-line-test-reconnect 1 'race))
(ert-deftest tt-line-reconnect-paired-close () (tt-line-test-reconnect 1 'close))
(ert-deftest tt-line-reconnect-typing-during-begin () (tt-line-test-reconnect 1 'typing))
(ert-deftest tt-line-reconnect-buffer-after-begin () (tt-line-test-reconnect 1 'rebinding))

(defun tt-mini-test-route (keys timing)
  "Drive KEYS through both ends, varying the snapshot TIMING."
  (tt-line-test-with-region
   (let* ((proc (make-pipe-process :name "tt-mini-test" :noquery t))
          (tt-mirror--connection proc)
          (tt-mirror--input-connection proc)
          (tt-mirror--client-id tt-line-test-client)
          (tt-mirror--connected t)
          (tt-mirror--keyboard-role 'keyboard)
          (tt-mirror-native-frame-enabled t)
          (tt-mirror--native-frame (selected-frame))
          (tt-mirror--sent 0)
          (tt-mirror--hold 0)
          (tt-mirror--inflight-items nil)
          (tt-mirror--queued-events nil)
          (tt-mirror--rga-line nil)
          (tt-mirror--rga-begin-n nil)
          (tt-mirror--rga-command-n nil)
          (tt-mirror--rga-line-request nil)
          (tt-mirror--rga-held nil)
          (tt-mirror--rga-held-since nil)
          (tt-mirror-last-snapshot nil)
          (tt-mirror--buffer-ids nil)
          (tt-mirror--frame-ids nil)
          (tt-mirror--line-dirty nil)
          (tt-mirror--want t)
          (tt-mirror-native-drafts-enabled nil)
          (tt-mirror-lost-lines-buffer " *tt-mini-lost*")
          (kill-ring nil)
          (acked 0) pending trace)
     (unwind-protect
         (cl-letf (((symbol-function 'tt-mirror--send-input-line)
                    (lambda (_line)
                      (let ((item (car (last tt-mirror--inflight-items))))
                        (push (or (plist-get item :line-kind)
                                  (plist-get item :bytes)) trace)
                        (push item pending))
                      t))
                   ((symbol-function 'tt-mirror--predict) #'ignore)
                   ((symbol-function 'tt-mirror--rga-projection-window) #'ignore)
                   ((symbol-function 'tt-mirror-native--ensure-remote-selection) #'ignore)
                   ((symbol-function 'tt-mirror--rga-window-selected-p)
                    (lambda (id) (equal (car (tt-mirror--rga-request-key
                                              tt-mirror-last-snapshot)) id))))
                  (process-put proc 'tt-mirror-client-id tt-line-test-client)
                  (cl-labels
                   ((snapshot (&optional picture)
                      (process-put proc 'tt-mirror-key-acked acked)
                      (setq tt-mirror-last-snapshot
                            (tt-mirror--client-snapshot
                             proc (or picture (tt-mirror-snapshot tt-mirror--frame))))
                      (tt-mirror--ack-inflight-items acked)
                      (tt-mirror--rga-reconcile tt-mirror-last-snapshot))
                    (deliver ()
                      (let ((items (nreverse pending)))
                        (setq pending nil)
                        (dolist (item items)
                          (let ((payload (plist-get item :line-payload)))
                            (pcase (plist-get item :line-kind)
                              ("BEGIN" (tt-mirror--line-begin tt-line-test-client payload))
                              ("END" (tt-mirror--line-end 'client-ended))
                              ("OP" (tt-mirror--line-apply tt-line-test-client payload))
                              (_ (let ((last-command-event (plist-get item :event)))
                                   (self-insert-command 1))))
                            (setq acked (plist-get item :n))))))
                    (type-abc ()
                      (dolist (last-command-event '(?a ?b ?c)) (tt-mirror-type))))
                   (let ((repl (tt-mirror-snapshot tt-mirror--frame)))
                     (unless (eq timing 'no-grant)
                       (snapshot repl)
                       (deliver)
                       (unless (eq timing 'late-grant)
                         (snapshot repl)
                         (should tt-mirror--rga-line)))
                     (when (eq timing 'plain)
                       (save-window-excursion
                         (let* ((other (split-window window))
                                (id (tt-mirror--protocol-id other 'tt-mirror--window-ids "w")))
                           (set-window-point other (with-current-buffer buffer (point-max)))
                           (should-not (tt-mirror--line-begin tt-line-test-client
                                                              (list :window id :revision revision)))))
                       (type-abc)
                       (should (equal (reverse trace) '("BEGIN" "OP" "OP" "OP")))
                       (deliver)
                       (should (equal (with-current-buffer buffer (buffer-string)) "prompt> abcabc")))
                     (when keys
                       (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () keys)))
                                (tt-mirror-native-type-sequence))
                       (let* ((items (nreverse pending))
                              (line (plist-get (car items) :line-kind))
                              (command (mapconcat (lambda (item) (plist-get item :bytes))
                                                  items "")))
                         (setq pending nil)
                         (when line
                           (should (equal line "END"))
                           (tt-mirror--line-end 'client-ended)
                           (setq acked (plist-get (car items) :n)))
                         (should (equal command (mapconcat #'tt-mirror-encode keys "")))
                         (when (memq timing '(late-grant no-grant))
                           ;; A picture taken before the command must not take the
                           ;; next keys, even when it carries an earlier grant.
                           (snapshot repl))
                         (minibuffer-with-setup-hook
                             (lambda ()
                               (should (minibufferp))
                               (when (eq timing 'selected)
                                 (setq acked tt-mirror--sent)
                                 (snapshot)
                                 (deliver)
                                 (snapshot)
                                 (should (equal (plist-get tt-mirror--rga-line :window)
                                                (plist-get tt-mirror-last-snapshot
                                                           :minibuffer-window-id)))
                                 (should-not (tt-mirror--line-begin
                                              tt-line-test-client
                                              (list :window window-id :revision revision))))
                               (type-abc)
                               (should (equal (seq-take trace 3)
                                              (if (eq timing 'selected)
                                                  '("OP" "OP" "OP")
                                                '("c" "b" "a"))))
                               (deliver)
                               (should (equal (minibuffer-contents-no-properties) "abc"))
                               (should (equal (with-current-buffer buffer (buffer-string))
                                              "prompt> abc"))
                               (snapshot)
                               (deliver)
                               (snapshot)
                               (should (equal (plist-get tt-mirror--rga-line :window)
                                              (plist-get tt-mirror-last-snapshot
                                                         :minibuffer-window-id)))
                               (should (equal (plist-get tt-mirror--rga-line :text) "abc"))
                               (throw 'done t))
                           (catch 'done (execute-kbd-macro command))))))))
       (delete-process proc)
       (when (get-buffer tt-mirror-lost-lines-buffer)
         (kill-buffer tt-mirror-lost-lines-buffer))))))

(ert-deftest tt-mini-test-help-delayed ()
  (tt-mini-test-route (kbd "C-h f") 'delayed))

(ert-deftest tt-mini-test-m-x-late-grant ()
  (tt-mini-test-route (kbd "M-x") 'late-grant))

(ert-deftest tt-mini-test-m-x-pending-keys ()
  (tt-mini-test-route (kbd "M-x") 'no-grant))

(ert-deftest tt-mini-test-ordinary-key-preserves-held-order ()
  ;; A raw key or selection can bypass the interactive typing entry point.
  (let ((tt-mirror--sent 1)
        (tt-mirror--hold 0)
        (tt-mirror--input-connection 'test)
        (tt-mirror--connected t)
        (tt-mirror--inflight-items nil)
        (tt-mirror--rga-line nil)
        (tt-mirror--rga-command-n nil)
        (tt-mirror--rga-begin-n 1)
        (tt-mirror--rga-held '(?a ?b))
        (tt-mirror--rga-held-since nil)
        (tt-mirror--keyboard-role 'keyboard)
        (tt-mirror--connection 'test)
        sent)
    (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'tt-mirror--predict) #'ignore)
              ((symbol-function 'tt-mirror--send-input-line)
               (lambda (line) (push line sent) t)))
      (tt-mirror--send-bytes-now "c")
      (should (equal (reverse sent) '("KEY 2 61\n" "KEY 3 62\n" "KEY 4 63\n")))
      (should-not tt-mirror--rga-held)
      (should-not tt-mirror--rga-begin-n))))

(ert-deftest tt-mini-test-selected-grant ()
  (tt-mini-test-route (kbd "M-x") 'selected))

(ert-deftest tt-mini-test-host-refuses-off-target-op ()
  (tt-line-test-with-region
   (let ((grant (tt-mirror--line-begin tt-line-test-client
                                       (list :window window-id :revision revision))))
     (minibuffer-with-setup-hook
         (lambda ()
           (should (minibufferp))
           (should-not (tt-line-test-insert-x-after-b grant))
           (should (equal (with-current-buffer buffer (buffer-string)) "prompt> abc"))
           (throw 'done t))
       (catch 'done (execute-kbd-macro (kbd "C-h f")))))))

(ert-deftest tt-mini-test-plain-repl-typing ()
  (tt-mini-test-route nil 'plain))

(ert-deftest tt-mini-test-cached-picture-cannot-advance-ack ()
  (let* ((proc (make-pipe-process :name "tt-mini-cache" :noquery t))
         (tt-mirror--frame (selected-frame))
         (tt-mirror--frame-ids (list (cons tt-mirror--frame "f")))
         (tt-mirror--last '(:frame-id "f"))
         (tt-mirror--line-grant nil)
         offered)
    (unwind-protect
        (cl-letf (((symbol-function 'tt-mirror--offer)
                   (lambda (&rest _) (setq offered t))))
          (process-put proc 'tt-mirror-acked-snapshot '(:acked 2))
          (process-put proc 'tt-mirror-key-acked 3)
          (tt-mirror--offer-cached-frame proc)
          (should-not offered))
      (delete-process proc))))

(defun tt-ring-run (keys &optional at-start recovering)
  "Send KEYS from a granted input, keeping the host and phone rings separate."
  (tt-line-test-with-region
    (let* ((proc (make-pipe-process :name "tt-ring-test" :noquery t))
           (tt-mirror--connection proc)
           (tt-mirror--input-connection proc)
           (tt-mirror--client-id tt-line-test-client)
           (tt-mirror--keyboard-role 'keyboard)
           (tt-mirror--connected t)
           (tt-mirror--want t)
           (tt-mirror-native-frame-enabled t)
           (tt-mirror--native-frame (selected-frame))
           (tt-mirror-native-drafts-enabled nil)
           (tt-mirror--inflight-items nil)
           (tt-mirror--queued-events nil)
           (tt-mirror--sent 0)
           (tt-mirror--hold 0)
           (tt-mirror--rga-line nil)
           (tt-mirror--rga-line-request nil)
           (tt-mirror--rga-begin-n nil)
           (tt-mirror--rga-command-n nil)
           (tt-mirror--rga-held nil)
           (tt-mirror--line-edit nil)
           (tt-mirror-last-snapshot nil)
           (kill-ring '("phone"))
           (kill-ring-yank-pointer kill-ring)
           (interprogram-paste-function nil)
           (interprogram-cut-function nil)
           (ordinary (generate-new-buffer " *tt-ring-ordinary*"))
           trace pending host-ring host-text other-text)
      (unwind-protect
          (progn
            ;; Establish the previous host kill before taking the grant.
            (let ((kill-ring '("older")) (kill-ring-yank-pointer nil))
              (set-window-buffer window ordinary)
              (with-current-buffer ordinary
                (insert "Zone")
                (goto-char (point-min))
                (execute-kbd-macro (kbd "C-k C-a")))
              (setq host-ring kill-ring))
            (set-window-buffer window buffer)
            (set-window-point window (with-current-buffer buffer (point-max)))
            (when at-start (set-window-point window 9))
            (cl-letf (((symbol-function 'tt-mirror--rga-window-selected-p)
                       (lambda (id) (equal id window-id)))
                      ((symbol-function 'tt-mirror-native--ensure-remote-selection) #'ignore)
                      ((symbol-function 'tt-mirror--rga-projection-window) #'ignore)
                      ((symbol-function 'tt-mirror--predict) #'ignore)
                      ((symbol-function 'tt-mirror--send-input-line)
                       (lambda (line)
                         (push line trace)
                         (push (car (last tt-mirror--inflight-items)) pending)
                         t)))
              (should (tt-mirror--line-begin tt-line-test-client
                                             (list :window window-id :revision revision)))
              (setq tt-mirror-last-snapshot
                    (list :windows
                          (list (list :selected t :id window-id :buffer-id "b"
                                      :input-region (tt-mirror--window-input-region window)))
                          :line-grant (tt-mirror--line-wire-grant tt-line-test-client)))
              (tt-mirror--rga-reconcile tt-mirror-last-snapshot)
              (when recovering
                ;; The host has the whole line and the fresh grant is in
                ;; flight. Delay delivery of its snapshot until after KEYS.
                (tt-mirror--line-end 'owner-disconnected)
                (setq tt-mirror--rga-line-request
                      (tt-mirror--rga-request-key tt-mirror-last-snapshot)
                      tt-mirror--rga-begin-n 1
                      tt-mirror--rga-line
                      (plist-put tt-mirror--rga-line :recovering
                                 tt-mirror--rga-line-request))
                (should (tt-mirror--line-begin tt-line-test-client
                                               (list :window window-id :revision revision))))
              (dolist (key keys)
                (if (sequencep key)
                    (cl-letf (((symbol-function 'this-command-keys-vector)
                               (lambda () (vconcat key))))
                      (tt-mirror-native-type-sequence))
                  (let ((last-command-event key)) (tt-mirror-type))))
              (when recovering
                (should-not trace)
                (setq tt-mirror-last-snapshot
                      (plist-put tt-mirror-last-snapshot :line-grant
                                 (tt-mirror--line-wire-grant tt-line-test-client)))
                (tt-mirror--rga-reconcile tt-mirror-last-snapshot)))
            (let ((kill-ring host-ring) (kill-ring-yank-pointer host-ring))
              (with-current-buffer buffer
                (goto-char (if at-start 9 (point-max)))
                (let ((bytes ""))
                  (dolist (item (reverse pending))
                    (let ((payload (plist-get item :line-payload)))
                      (pcase (plist-get item :line-kind)
                        ("OP" (should (tt-mirror--line-apply tt-line-test-client payload)))
                        ("END" (should (tt-mirror--line-end 'client-ended)))
                        (_ (setq bytes (concat bytes (plist-get item :bytes)))))))
                  (goto-char (window-point window))
                  (unless (string-empty-p bytes)
                    (execute-kbd-macro bytes)))
                (setq host-text (buffer-substring-no-properties 9 (point-max))))
              (set-window-buffer window ordinary)
              (with-current-buffer ordinary
                (goto-char (point-max))
                (execute-kbd-macro (kbd "C-y"))
                (setq other-text (buffer-string))))
            (list :text host-text :other other-text :phone kill-ring
                  :wire (mapcar (lambda (line) (nth 2 (split-string line)))
                                (reverse trace))))
        (delete-process proc)
        (kill-buffer ordinary)))))

(ert-deftest tt-ring-yank-uses-ordinary-host-kill ()
  (let ((result (tt-ring-run '(?\C-y))))
    (should (equal (plist-get result :text) "abcZone"))
    (should (equal (plist-get result :wire) '("END" "19")))
    (should (equal (plist-get result :phone) '("phone")))))

(ert-deftest tt-ring-kill-is-available-in-another-buffer ()
  (let ((result (tt-ring-run '(?\C-k) t)))
    (should (equal (plist-get result :text) ""))
    (should (equal (plist-get result :other) "abc"))
    (should (equal (plist-get result :wire) '("END" "0b")))
    (should (equal (plist-get result :phone) '("phone")))))

(ert-deftest tt-ring-yank-pop-cycles-host-ring ()
  (let ((result (tt-ring-run (list ?\C-y (kbd "M-y")))))
    (should (equal (plist-get result :text) "abcolder"))
    (should (equal (plist-get result :wire) '("END" "19" "1b79")))
    (should (equal (plist-get result :phone) '("phone")))))

(ert-deftest tt-ring-typing-keeps-ops-before-word-kill ()
  (let ((result (tt-ring-run (list ?x ?y (kbd "M-DEL")))))
    (should (equal (plist-get result :wire) '("OP" "OP" "END" "1b7f")))
    (should (equal (plist-get result :other) "abcxy"))
    (should (equal (plist-get result :phone) '("phone")))))

(ert-deftest tt-ring-rapid-typing-around-kill-and-yank ()
  (let ((result (tt-ring-run '(?x ?\C-k ?y ?\C-y ?z) t)))
    (should (equal (plist-get result :wire) '("OP" "END" "0b" "79" "19" "7a")))
    (should (equal (plist-get result :text) "xyabcz"))
    (should (equal (plist-get result :other) "abc"))
    (should (equal (plist-get result :phone) '("phone")))))

(ert-deftest tt-ring-yank-and-typing-wait-for-recovered-grant ()
  (let ((result (tt-ring-run '(?\C-y ?z) nil t)))
    (should (equal (plist-get result :wire) '("END" "19" "7a")))
    (should (equal (plist-get result :text) "abcZonez"))
    (should (equal (plist-get result :phone) '("phone")))))

(defun tt-transient-test-route (heads &optional keep tap)
  "Drive a host transient map and HEADS through the numbered mirror input."
  (tt-line-test-with-region
    (let* ((proc (make-pipe-process :name "tt-transient-test" :noquery t))
           (tt-mirror--connection proc)
           (tt-mirror--input-connection proc)
           (tt-mirror--client-id tt-line-test-client)
           (tt-mirror--connected t)
           (tt-mirror--keyboard-role 'keyboard)
           (tt-mirror-native-frame-enabled t)
           (tt-mirror--native-frame (selected-frame))
           (tt-mirror-native-drafts-enabled nil)
           (tt-mirror--sent 0)
           (tt-mirror--hold 0)
           (tt-mirror--inflight-items nil)
           (tt-mirror--queued-events nil)
           (tt-mirror--rga-line nil)
           (tt-mirror--rga-begin-n nil)
           (tt-mirror--rga-command-n nil)
           (tt-mirror--rga-line-request nil)
           (tt-mirror--rga-held nil)
           (tt-mirror--requested-window-id window-id)
           (tt-mirror-last-snapshot nil)
           (tt-mirror--buffer-ids nil)
           (tt-mirror--frame-ids nil)
           (tt-mirror--line-dirty nil)
           (tt-mirror--want t)
           (pre-command-hook nil)
           (tt-mirror--predictions nil)
           (overriding-terminal-local-map nil)
           (tt-mirror--host-id "tt-transient-host")
           (tt-mirror--clients nil)
           (tt-mirror--tick-soon nil)
           (old-projection (frame-parameter nil 'tt-mirror-projection-key))
           (old-id (window-parameter window 'tt-mirror-remote-window-id))
           (map (make-sparse-keymap))
           (acked 0) pending trace active grant-text before-typing exits)
      (unwind-protect
          (with-current-buffer buffer
            (use-local-map (make-sparse-keymap))
            (define-key map "n" (lambda () (interactive) (insert "㊟")))
            (define-key map "m" (lambda () (interactive) (insert "㊥")))
            (local-set-key (kbd "C-c ;")
                           (lambda () (interactive)
                             (set-transient-map map keep
                                                (lambda () (push this-command exits)))))
            (set-window-parameter window 'tt-mirror-remote-window-id window-id)
            (set-frame-parameter nil 'tt-mirror-projection-key 'test)
            (process-put proc 'tt-mirror-client-id tt-line-test-client)
            (cl-letf (((symbol-function 'tt-mirror--send-input-line)
                       (lambda (line)
                         (push line trace)
                         (push (cons line (car (last tt-mirror--inflight-items))) pending)
                         t))
                      ((symbol-function 'tt-mirror--predict) #'ignore)
                      ((symbol-function 'tt-mirror--rga-projection-window) #'ignore)
                      ((symbol-function 'process-send-string) #'ignore))
              (cl-labels
                  ((snapshot ()
                     (process-put proc 'tt-mirror-key-acked acked)
                     (setq tt-mirror-last-snapshot
                           (tt-mirror--client-snapshot
                            proc (tt-mirror-snapshot tt-mirror--frame)))
                     (tt-mirror--ack-inflight-items acked)
                     (tt-mirror--rga-reconcile tt-mirror-last-snapshot)
                     (when tt-mirror--rga-line
                       (setq grant-text (plist-get tt-mirror--rga-line :text))))
                   (deliver ()
                     (let ((items (nreverse pending)) (keys ""))
                       (setq pending nil)
                       (dolist (item items)
                         (let* ((line (car item)) (parts (split-string line)))
                           (setq acked (string-to-number (nth 1 parts)))
                           (if (equal (car parts) "KEY")
                               (setq keys (concat keys (plist-get (cdr item) :bytes)))
                             (tt-mirror--phoneclient-control-filter
                              proc (concat (car parts) " " tt-line-test-client
                                           " " (substring line (1+ (length (car parts)))))))))
                       (unless (string-empty-p keys)
                         (execute-kbd-macro keys))))
                   (type-key (key)
                     (let ((last-command-event key)) (tt-mirror-type))))
                (snapshot)
                (deliver)
                (snapshot)
                (should tt-mirror--rga-line)
                (when heads
                  (cl-letf (((symbol-function 'this-command-keys-vector)
                             (lambda () (kbd "C-c ;"))))
                    (tt-mirror-native-type-sequence))
                  (deliver)
                  (snapshot)
                  (setq active (plist-get tt-mirror-last-snapshot :command-input))
                  (when tap
                    (setq tt-mirror--requested-window-id nil)
                    (tt-mirror-native--ensure-remote-selection nil t))
                  (dolist (head (string-to-list heads))
                    (type-key head)
                    (deliver)
                    (snapshot)
                    (deliver)
                    (snapshot)))
                (setq before-typing grant-text)
                (unless keep
                  (type-key ?x)
                  (deliver)
                  (snapshot))
                (list :wire (mapcar (lambda (line) (nth 2 (split-string line)))
                                    (reverse trace))
                      :active active :still-active (and overriding-terminal-local-map t)
                      :exits exits :text (buffer-string) :grant grant-text
                      :before-typing before-typing :snapshot tt-mirror-last-snapshot))))
        (set-frame-parameter nil 'tt-mirror-projection-key old-projection)
        (set-window-parameter window 'tt-mirror-remote-window-id old-id)
        (when (timerp tt-mirror--tick-soon) (cancel-timer tt-mirror--tick-soon))
        (delete-process proc)))))

(ert-deftest tt-transient-head-reaches-host ()
  (let ((result (tt-transient-test-route "n" t)))
    (should (equal (plist-get result :text) "prompt> abc㊟"))
    (should (plist-get result :active))
    (should (plist-get result :still-active))
    (should-not (plist-get result :exits))
    (save-window-excursion
      (let ((frame (selected-frame)))
        (unwind-protect
            (progn
              (tt-mirror-native-apply-frame frame (plist-get result :snapshot))
              (should (equal (buffer-string) "prompt> abc㊟")))
          (tt-mirror-native-detach-frame frame))))))

(ert-deftest tt-transient-no-line-or-selection-traffic ()
  (let ((result (tt-transient-test-route "n" t t)))
    (should (equal (plist-get result :wire) '("BEGIN" "END" "03" "3b" "6e")))))

(ert-deftest tt-transient-next-grant-includes-mark ()
  (let ((result (tt-transient-test-route "n")))
    (should (equal (plist-get result :wire)
                   '("BEGIN" "END" "03" "3b" "6e" "BEGIN" "OP")))
    (should (equal (plist-get result :before-typing) "abc㊟"))
    (should (equal (plist-get result :grant) "abc㊟x"))
    (should (equal (plist-get result :text) "prompt> abc㊟x"))
    (should (= (length (plist-get result :exits)) 1))))

(ert-deftest tt-transient-two-persistent-heads ()
  (let ((result (tt-transient-test-route "nm" t)))
    (should (equal (plist-get result :text) "prompt> abc㊟㊥"))
    (should (equal (plist-get result :wire) '("BEGIN" "END" "03" "3b" "6e" "6d")))
    (should (plist-get result :still-active))))

(ert-deftest tt-transient-plain-input-still-uses-ops ()
  (let ((result (tt-transient-test-route nil)))
    (should (eq (plist-get result :active) nil))
    (should (equal (plist-get result :wire) '("BEGIN" "OP")))
    (should (equal (plist-get result :text) "prompt> abcx")))
  ;; The same input with a map must take the other path.
  (should (equal (plist-get (tt-transient-test-route "n" t) :text)
                 "prompt> abc㊟")))

(ert-deftest tt-transient-host-refuses-racing-controls ()
  (tt-line-test-with-region
    (let ((payload (list :window window-id :revision revision))
          (overriding-terminal-local-map nil)
          (pre-command-hook nil))
      (let ((id (tt-mirror--line-begin tt-line-test-client payload))
            (exit (set-transient-map (make-sparse-keymap) t)))
        (unwind-protect
            (progn
              (should-not (tt-line-test-insert-x-after-b id))
              (should-not (tt-mirror--line-begin tt-line-test-client payload))
              (should-not (tt-mirror--select-projection-window window-id))
              (should overriding-terminal-local-map)
              (should (equal (with-current-buffer buffer (buffer-string)) "prompt> abc")))
          (funcall exit))))))

(ert-deftest tt-transient-command-input-guards ()
  (tt-line-test-with-region
    (with-current-buffer buffer
      (let ((prefix-arg '(4)))
        (should (plist-get (tt-mirror-snapshot tt-mirror--frame) :command-input)))
      (let ((isearch-mode t))
        (should (plist-get (tt-mirror-snapshot tt-mirror--frame) :command-input)))
      (let ((overriding-local-map (make-sparse-keymap)))
        (should (plist-get (tt-mirror-snapshot tt-mirror--frame) :command-input)))
      (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () (kbd "C-x 8"))))
        (should (plist-get (tt-mirror-snapshot tt-mirror--frame) :command-input)))
      (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () (kbd "C-c ;"))))
        (should-not (plist-get (tt-mirror-snapshot tt-mirror--frame) :command-input))))))

(ert-deftest tt-transient-late-grant-cannot-take-held-heads ()
  (tt-line-test-with-region
    (let* ((tt-mirror--connection 'test)
           (tt-mirror--input-connection 'test)
           (tt-mirror--connected t)
           (tt-mirror--keyboard-role 'keyboard)
           (tt-mirror--sent 1)
           (tt-mirror--hold 0)
           (tt-mirror--inflight-items nil)
           (tt-mirror--rga-line nil)
           (tt-mirror--rga-command-n nil)
           (tt-mirror--rga-begin-n 1)
           (tt-mirror--rga-held '(?n ?m))
           (tt-mirror--rga-held-since nil)
           (tt-mirror--rga-line-request (list window-id "b" revision))
           (tt-mirror-last-snapshot
            (list :acked 1 :command-input t
                  :windows (list (list :selected t :id window-id :buffer-id "b"
                                       :input-region region))
                  :line-grant (list :id "old" :window window-id
                                    :runs (futon4a-together-runs
                                           (tt-mirror--line-seed-document "abc")))))
           sent)
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'tt-mirror--predict) #'ignore)
                ((symbol-function 'tt-mirror--send-input-line)
                 (lambda (line) (push line sent) t)))
        (tt-mirror--rga-reconcile tt-mirror-last-snapshot)
        (should-not tt-mirror--rga-line)
        (should-not tt-mirror--rga-held)
        (should-not (tt-mirror--line-edit-operation ?n))
        (should (equal (reverse sent) '("KEY 2 6e\n" "KEY 3 6d\n")))))))

;; Joe 2027-01-01: Vertico did not filter until TAB.  A grant edits the
;; minibuffer from a process filter, where no command runs, so the
;; minibuffer's own post-command-hook must be run by the host.
(ert-deftest tt-line-host-minibuffer-edit-runs-local-post-command-hook ()
  (let* ((tt-mirror-line-mode-enabled t)
         (tt-mirror--keyboard-owner tt-line-test-client)
         (tt-mirror--frame (selected-frame))
         (tt-mirror--line-grant nil)
         (tt-mirror--line-ended nil)
         (tt-mirror--window-ids nil)
         (tt-mirror--identity-counter 0)
         seen global-ran)
    (unwind-protect
        (minibuffer-with-setup-hook
            (lambda ()
              (add-hook 'post-command-hook
                        (lambda () (push (minibuffer-contents-no-properties) seen))
                        nil t)
              (let* ((global (lambda () (setq global-ran t)))
                     (window (minibuffer-window))
                     (window-id (tt-mirror--protocol-id window 'tt-mirror--window-ids "w"))
                     (region (tt-mirror--window-input-region window))
                     (id (tt-mirror--line-begin
                          tt-line-test-client
                          (list :window window-id :revision (plist-get region :revision)))))
                (add-hook 'post-command-hook global)
                (unwind-protect
                    (progn
                      (should id)
                      (setq seen nil)
                      (should (tt-mirror--line-apply
                               tt-line-test-client
                               `(:grant ,id :point 1
                                 :op ((op . "insert") (id "phone" 1) (after)
                                      (text . "e") (attrs (author . "phone"))))))
                      (should (equal (minibuffer-contents-no-properties) "e"))
                      (should (equal seen '("e")))
                      ;; A point-only update is not an edit.
                      (should (tt-mirror--line-apply tt-line-test-client
                                                     `(:grant ,id :point 0)))
                      (should (equal seen '("e")))
                      (should-not global-ran))
                  (remove-hook 'post-command-hook global)))
              (throw 'done t))
          (catch 'done (execute-kbd-macro (kbd "M-x"))))
      (tt-mirror--line-end 'test-cleanup))))

(defun tt-line-test-lease (case)
  "Exercise a snapshot disconnect and reconnect for CASE with ordered input."
  (tt-line-test-with-region
    (let* ((old (make-pipe-process :name "tt-lease-old" :noquery t))
           (new (make-pipe-process :name "tt-lease-new" :noquery t))
           (tt-mirror--clients (list old))
           (tt-mirror--connection old)
           (tt-mirror--input-connection old)
           (tt-mirror--reconnect-timer nil)
           (tt-mirror--resume-line-grant nil)
           (tt-mirror--input-host-id nil)
           (tt-mirror--host-id "lease-host")
           (tt-mirror--token "lease-test-token")
           (tt-mirror--want t)
           (tt-mirror--connected t)
           (tt-mirror--client-id tt-line-test-client)
           (tt-mirror--keyboard-role 'keyboard)
           (tt-mirror-last-snapshot nil)
           (tt-mirror--rga-line nil)
           (tt-mirror--rga-line-request nil)
           (tt-mirror--rga-begin-n nil)
           (tt-mirror--rga-command-n nil)
           (tt-mirror--rga-held nil)
           (tt-mirror--inflight-items nil)
           (tt-mirror--queued-events nil)
           (tt-mirror--line-dirty nil)
           (tt-mirror--sent 0)
           (tt-mirror-lost-lines-buffer " *tt-lease-lost*")
           (kill-ring nil)
           (watermark 0)
           (submissions 0)
           (applied 0)
           sent)
      (unwind-protect
          (cl-letf (((symbol-function 'tt-mirror--rga-restore) #'ignore)
                    ((symbol-function 'tt-mirror--rga-paint-change) #'ignore)
                    ((symbol-function 'tt-mirror--rga-window-selected-p) (lambda (_) t))
                    ((symbol-function 'tt-mirror--schedule-retry) #'ignore)
                    ((symbol-function 'tt-mirror--send-input-line)
                     (lambda (line) (push line sent) t))
                    ((symbol-function 'tt-mirror--publish-keyboard-owner) #'ignore)
                    ((symbol-function 'tt-mirror--offer) #'ignore))
            (cl-labels
                ((picture (proc ack)
                   (tt-mirror--line-check-live)
                   (process-put proc 'tt-mirror-key-acked ack)
                   (let ((snap (tt-mirror--client-snapshot
                                proc (list :host-id tt-mirror--host-id :windows
                                           (list (list :id window-id :selected t :buffer-id "b1"
                                                       :input-region (tt-mirror--window-input-region window)))))))
                     (when (fboundp 'tt-mirror--reconnect-picture)
                       (tt-mirror--reconnect-picture snap))
                     (setq tt-mirror-last-snapshot snap)
                     (tt-mirror--ack-inflight-items ack)
                     (tt-mirror--rga-reconcile snap)))
                 (receive (line)
                   ;; phoneclient's per-client acknowledged-number gate.
                   ;; The relay integration tests exercise the real queue.
                   (let* ((parts (split-string line))
                          (number (string-to-number (nth 1 parts)))
                          (item (seq-find (lambda (x) (= number (plist-get x :n)))
                                          tt-mirror--inflight-items)))
                     (when (> number watermark)
                       (pcase (plist-get item :line-kind)
                         ("OP" (should (tt-mirror--line-apply
                                        tt-line-test-client (plist-get item :line-payload)))
                          (cl-incf applied))
                         ("END" (should (tt-mirror--line-client-end
                                         tt-line-test-client (plist-get item :line-payload))))
                         (_ (should (equal (plist-get item :bytes) "\r"))
                            (cl-incf submissions)))
                       (setq watermark number)))))
              (process-put old 'tt-mirror-client-id tt-line-test-client)
              (process-put old 'tt-mirror-authenticated t)
              (tt-mirror--host-line old "(:resume-line-grant)")
              (should (tt-mirror--line-begin tt-line-test-client
                                             (list :window window-id :revision revision)))
              (let ((grant tt-mirror--line-grant))
                (picture old 0)
                (should (tt-mirror--rga-line-event ?x))
                (should (tt-mirror--rga-line-event ?y))
                (pcase case
                  ('unacked (receive (car (last sent)))) ; first OP applied, second outstanding
                  (_ (mapc #'receive (reverse sent))))
                (when (eq case 'acked) (picture old watermark))
                (when (eq case 'return)
                  (setq sent nil)
                  (should (tt-mirror--send-bytes-now "\r"))
                  (mapc #'receive (reverse sent)))
                (delete-process old)
                (tt-mirror--accept old "closed")
                (tt-mirror--input-lost old)
                (pcase case
                  ('expire
                   (should (timerp tt-mirror--reconnect-timer))
                   ;; Simulate an overdue timer whose callback has not run.
                   (timer-set-time tt-mirror--reconnect-timer (seconds-to-time 0))
                   ;; Make the expired text impossible to rebase.
                   (with-current-buffer buffer (insert "!")))
                  ('edit (with-current-buffer buffer
                           (goto-char (point-max))
                           (insert "!")
                           (setq tt-mirror--line-dirty t)))
                  ('transfer (let ((viewer (make-pipe-process :name "tt-lease-viewer" :noquery t)))
                               (unwind-protect
                                   (progn
                                     (push viewer tt-mirror--clients)
                                     (process-put viewer 'tt-mirror-client-id tt-line-test-viewer)
                                     (tt-mirror-grant-keyboard tt-line-test-viewer))
                                 (setq tt-mirror--clients (delq viewer tt-mirror--clients))
                                 (delete-process viewer)))))
                (setq tt-mirror--connection new tt-mirror--input-connection new sent nil)
                (tt-mirror--host-line new (format "(:hello %S :client %S)"
                                                  tt-mirror--token tt-line-test-client))
                ;; Deliberately omit the watermark in the first returning
                ;; picture: the terminal must replay the original numbers.
                (picture new 0)
                (setq tt-mirror--connected t)
                (tt-mirror--flush-pending-input)
                (pcase case
                  ((or 'acked 'unacked)
                   (should (eq grant tt-mirror--line-grant))
                   (should (equal (plist-get tt-mirror--rga-line :text) "abcxy"))
                   (should (= (length sent) (if (eq case 'acked) 0 2)))
                   (mapc #'receive (reverse sent))
                   (picture new watermark)
                   (should (= applied 2))
                   (should-not kill-ring)
                   (should-not (get-buffer tt-mirror-lost-lines-buffer))
                   (should (tt-mirror--rga-line-event ?z))
                   (receive (car sent))
                   (should (equal (plist-get (tt-mirror--window-input-region window) :text)
                                  "abcxyz")))
                  ('return
                   (should (seq-some (lambda (line) (string-prefix-p "KEY " line)) sent))
                   (should-not kill-ring)
                   (mapc #'receive (reverse sent))
                   (picture new watermark)
                   (should (= submissions 1))
                   (should-not tt-mirror--rga-line))
                  (_
                   (should-not tt-mirror--line-grant)
                   (should (eq (plist-get tt-mirror--line-ended :reason)
                               (pcase case ('expire 'owner-disconnected)
                                 ('edit 'host-edit) (_ 'keyboard-transferred))))
                   (should-not sent)
                   (should (equal (car kill-ring) "abcxy"))
                   (should (buffer-live-p (get-buffer tt-mirror-lost-lines-buffer))))))))
        (when (timerp tt-mirror--reconnect-timer) (cancel-timer tt-mirror--reconnect-timer))
        (delete-process old)
        (delete-process new)
        (when-let* ((lost (get-buffer tt-mirror-lost-lines-buffer))) (kill-buffer lost))))))

(ert-deftest tt-line-lease-acknowledged () (tt-line-test-lease 'acked))
(ert-deftest tt-line-lease-two-unacknowledged () (tt-line-test-lease 'unacked))
(ert-deftest tt-line-lease-return-once () (tt-line-test-lease 'return))
(ert-deftest tt-line-lease-expiry () (tt-line-test-lease 'expire))
(ert-deftest tt-line-lease-host-edit () (tt-line-test-lease 'edit))
(ert-deftest tt-line-lease-transfer () (tt-line-test-lease 'transfer))

(ert-deftest tt-line-lease-never-replays-on-a-new-host ()
  (let ((tt-mirror--input-host-id "old")
        (tt-mirror--resume-line-grant t)
        (tt-mirror--connected nil)
        (tt-mirror--inflight-items '((:n 4 :line-kind "OP") (:n 5 :bytes "\r")))
        (tt-mirror--queued-events '(?a))
        (tt-mirror--rga-line nil)
        (tt-mirror-native--drafts (make-hash-table)))
    (tt-mirror--reconnect-picture '(:host-id "new" :acked 0))
    (should (equal tt-mirror--input-host-id "new"))
    (should-not tt-mirror--inflight-items)
    (should-not tt-mirror--queued-events)))

(ert-deftest tt-line-lease-retains-rest-of-compound-edit ()
  (let ((tt-mirror--resume-line-grant t)
        (tt-mirror--connected t)
        (tt-mirror--input-connection (make-pipe-process :name "tt-lease-mid-edit" :noquery t))
        (tt-mirror--inflight-items nil)
        (tt-mirror--sent 0))
    (unwind-protect
        (cl-letf (((symbol-function 'tt-mirror--send-input-line)
                   (lambda (_)
                     (delete-process tt-mirror--input-connection)
                     (setq tt-mirror--connected nil))))
          (should (= (tt-mirror--send-line-now "OP" '(:grant "g" :op delete)) 1))
          (should (= (tt-mirror--send-line-now "OP" '(:grant "g" :op insert)) 2))
          (should (equal (mapcar (lambda (item) (plist-get item :n))
                                 tt-mirror--inflight-items)
                         '(1 2))))
      (delete-process tt-mirror--input-connection))))
