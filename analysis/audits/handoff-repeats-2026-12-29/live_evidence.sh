#!/usr/bin/env bash
# Live evidence for E-usage-hacking-handoffs: turns the 2026-12-29 changes
# avoided since SINCE (default: the 2026-12-30 restart). Reads the running
# Agency JVM's invoke ledger over Drawbridge (read-only).
#   live_evidence.sh [SINCE-ISO]
# Each count is a delivery that, under the old rules, would have been a turn of
# its own in the receiving seat. Pair with repeats.py <date> (transcripts) for
# the 60-minute duplicate check, which leaves no ledger trace when it works.
SINCE="${1:-2026-12-30T00:53:18Z}"
exec /home/joe/code/futon3c/scripts/proof-eval.sh "(let [since \"$SINCE\"
      L (:jobs (deref (deref (var futon3c.transport.http/!invoke-jobs-ledger))))
      js (filter #(pos? (compare (str (:created-at %)) since)) (vals L))
      registered? #(boolean (futon3c.agency.registry/get-agent (str %)))]
  {:since since
   :jobs (count js)
   :bellbacks-sent (count (filter #(get-in % [:auto-bellback :sent?]) js))
   :bellbacks-suppressed (frequencies (keep #(get-in % [:auto-bellback :reason]) js))
   :answered-whistles-no-bellback
   (count (filter #(and (:sync-reply? %) (nil? (:overrun-at %)) (registered? (:caller %))
                        (#{\"done\" \"failed\"} (str (:state %)))) js))
   :notes-held (count (filter #(and (:note? %) (= \"held\" (:state %))) js))
   :notes-delivered (frequencies (keep #(when (:note? %) (get-in % [:note-delivery :as])) js))
   :note-wake-turns (count (filter :note-wake? js))
   :notes-per-carrying-turn (frequencies (vals (frequencies (keep #(when (:note? %) (get-in % [:note-delivery :turn-job-id])) js))))})"
