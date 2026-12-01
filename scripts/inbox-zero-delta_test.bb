#!/usr/bin/env bb
(require '[clojure.test :refer [deftest is run-tests testing]])

(load-file "scripts/inbox-zero-delta.bb")

(deftest failed-worker-changes-once
  (let [dir (fs/create-temp-dir {:prefix "inbox-zero-delta-test-"})
        receipt (str (fs/path dir "latest.json"))
        report {:repos []}]
    (try
      (spit receipt "{\"ok\":false,\"publication_exit\":7,\"recovery_exit\":3}")
      (let [new (signature report (clean-worker-signature receipt))
            changes (diff {"clean-worker" []} new)]
        (testing "a newly failed worker produces a detailed change"
          (is (= [{:repo "clean-worker" :kind :changed
                   :sig ["publication_exit/7" "recovery_exit/3"]}]
                 changes)))
        (testing "the same failed receipt is steady-state silent"
          (is (empty? (diff new new)))))
      (finally (fs/delete-tree dir)))))

(deftest absent-and-bad-receipts-fail-closed
  (let [dir (fs/create-temp-dir {:prefix "inbox-zero-receipt-test-"})
        receipt (str (fs/path dir "latest.json"))]
    (try
      (is (= ["receipt-missing"] (clean-worker-signature receipt)))
      (spit receipt "{not json")
      (is (= ["receipt-unparseable"] (clean-worker-signature receipt)))
      (finally (fs/delete-tree dir)))))

(deftest emacs-form-escapes-reason
  (let [reason "repo failed: quote=\" slash=\\"
        form (warning-form reason)]
    (is (= reason
           (read-string
            (subs form
                  (count "(display-warning 'inbox-zero ")
                  (- (count form) (count " :warning)"))))))))

(let [summary (run-tests)]
  (System/exit (if (pos? (+ (:fail summary) (:error summary))) 1 0)))
