;;; test-host-runs.el --- Host grant serialization -*- lexical-binding: t; -*-

(require 'ert)
(require 'tt-mirror-host)
(require 'futon4a-together)
(eval-and-compile (load "test-line-mode.el" nil t))

(defun tt-host-runs-text (snapshot)
  (let ((runs (plist-get (plist-get snapshot :line-grant) :runs)))
    (futon4a-together-text (futon4a-together-from-runs runs))))

(ert-deftest tt-host-runs-reuse-until-edit-and-end ()
  (tt-line-test-with-region
    (let* ((proc (make-pipe-process :name "tt-host-runs" :noquery t))
           (tt-mirror--last nil)
           (tt-mirror--last-line-state nil)
           (tt-mirror--row-cache nil)
           (tt-mirror--frame-ids nil)
           (tt-mirror--record-file nil)
           (calls 0)
           (count-call (lambda (&rest _) (cl-incf calls)))
           (picture (lambda ()
                      (tt-mirror--client-snapshot
                       proc (tt-mirror--capture-shown-frame)))))
      (unwind-protect
          (progn
            (process-put proc 'tt-mirror-client-id tt-line-test-client)
            (advice-add 'futon4a-together-runs :before count-call)
            (let* ((id (tt-mirror--line-begin
                        tt-line-test-client
                        (list :window window-id :revision revision)))
                   (first (funcall picture)))
              (should (equal "abc" (tt-host-runs-text first)))
              (should (equal first (funcall picture)))
              (tt-mirror--offer-cached-frame proc)
              (should (= calls 1))
              (should (tt-mirror--line-apply
                       tt-line-test-client (list :grant id :point 1)))
              (should (equal "abc" (tt-host-runs-text (funcall picture))))
              (should (= calls 1))
              (should (tt-line-test-insert-x-after-b id))
              (let ((next (funcall picture)))
                (should (equal "abXc" (tt-host-runs-text next)))
                (should (equal "abc" (tt-host-runs-text first)))
                (should (equal next (funcall picture)))
                (should (= calls 2)))
              (tt-mirror--line-end 'client-ended)
              (let ((ended (funcall picture)))
                (should-not (plist-get ended :line-grant))
                (should (equal id (plist-get (plist-get ended :line-grant-ended) :id)))
                (should (= calls 2)))
              (let* ((fresh (tt-mirror--window-input-region window))
                     (new-id (tt-mirror--line-begin
                              tt-line-test-client
                              (list :window window-id
                                    :revision (plist-get fresh :revision)))))
                (should (equal new-id (plist-get (plist-get (funcall picture) :line-grant) :id)))
                (should (= calls 3)))))
        (advice-remove 'futon4a-together-runs count-call)
        (delete-process proc)))))

(ert-deftest tt-host-runs-got-between-edit-and-capture ()
  (tt-line-test-with-region
    (let* ((proc (make-pipe-process :name "tt-host-runs-got" :noquery t))
           (tt-mirror--frame-ids nil)
           (tt-mirror--last nil)
           (tt-mirror--last-line-state nil)
           (tt-mirror--row-cache nil)
           (tt-mirror--record-file nil)
           (id (tt-mirror--line-begin
                tt-line-test-client (list :window window-id :revision revision)))
           sent)
      (unwind-protect
          (cl-letf (((symbol-function 'process-send-string) #'ignore))
            (process-put proc 'tt-mirror-client-id tt-line-test-client)
            (process-put proc 'tt-mirror-authenticated t)
            (tt-mirror--offer proc (tt-mirror--capture-shown-frame))
            (setq sent (process-get proc 'tt-mirror-sent-snapshot))
            (should (tt-line-test-insert-x-after-b id))
            ;; The helper has yet to publish its ack.  The old picture is
            ;; still cached when the client acknowledges the previous send.
            (tt-mirror--host-line proc "(:got 1)")
            (should (eq sent (process-get proc 'tt-mirror-sent-snapshot)))
            (should-not (process-get proc 'tt-mirror-outstanding))
            (tt-mirror--offer proc (tt-mirror--capture-shown-frame))
            (let* ((next (process-get proc 'tt-mirror-sent-snapshot))
                   (input (plist-get (car (plist-get next :windows)) :input-region)))
              (should (equal "abXc" (plist-get input :text)))
              (should (equal "abXc" (tt-host-runs-text next))))
            (tt-mirror--line-end 'client-ended)
            (tt-mirror--host-line proc "(:got 2)")
            (should-not (process-get proc 'tt-mirror-outstanding))
            (tt-mirror--offer proc (tt-mirror--capture-shown-frame))
            (should-not (plist-get (process-get proc 'tt-mirror-sent-snapshot)
                                   :line-grant)))
        (delete-process proc)))))
