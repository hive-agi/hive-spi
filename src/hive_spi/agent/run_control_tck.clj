(ns hive-spi.agent.run-control-tck
  "Conformance suite for the run-control ports (hive-spi.agent.run-control).

   Ships in src, not test, because test/ is not on an outside consumer's
   classpath: any repo that implements the ports (a headless-backend adapter, a
   remote provider) runs its implementation through `run-control-suite` and is
   held to the same assertions as every other.

   The suite asserts through clojure.test, so call it from inside a deftest."
  (:require [clojure.test :refer [is testing]]
            [hive-dsl.result :as r]
            [hive-spi.agent.run-control :as rc]))

;; SPDX-License-Identifier: MIT

(defn run-control-suite
  "Assertions every run-control implementation must satisfy. `ctl` implements
   the ports; `drive!` advances a run one turn (writing a transcript entry);
   `end!` terminates it with the given terminal state; `since` reads the
   transcript entries strictly after a cursor for an agent-id."
  [{:keys [ctl drive! end! since]}]
  (let [agent-id "caller-chosen-agent-alpha"
        spec {:run/agent-id agent-id :run/task "do the thing"}
        sub  (rc/submit! ctl spec)]
    (testing "submit! returns a valid handle and preserves the CALLER's agent-id"
      (is (r/ok? sub))
      (is (rc/valid-run-handle? (:ok sub)))
      (is (= agent-id (get-in sub [:ok :run/transcript-ref :agent-id]))
          "a rewritten agent-id would make the SPI host-bound"))
    (let [h (:ok sub)]
      (testing "observe-run polls without blocking and reports a non-terminal state"
        (drive! h)
        (let [st (rc/observe-run ctl h)]
          (is (r/ok? st))
          (is (rc/valid-run-status? (:ok st)))
          (is (not (rc/terminal? (:ok st))))
          (is (= 1 (get-in st [:ok :run/cursor :turn])))))
      (testing "a timeout is an err, not a terminal outcome"
        (let [res (rc/await-run ctl h 5)]
          (is (r/err? res))
          (is (= :run/timeout (:error res)))))
      (testing "await-run returns a terminal outcome, and flush-before-terminal holds"
        (drive! h)
        (end! h :succeeded)
        (let [out (:ok (rc/await-run ctl h 100))]
          (is (rc/valid-run-outcome? out))
          (is (rc/terminal? out))
          (is (= :succeeded (:run/state out)))
          (is (empty? (since agent-id (:run/final-cursor out)))
              "the transcript was committed and closed BEFORE the terminal state")))
      (testing "the caller-chosen id reaches persisted transcript entries unchanged"
        (let [entries (since agent-id {:turn 0})]
          (is (= 2 (count entries)) "both driven turns must be queryable by the caller's id")
          (is (= [agent-id agent-id] (mapv :transcript/agent-id entries)))))
      (testing "cleanup! releases host resources, never the transcript"
        (is (r/ok? (rc/cleanup! ctl h)))
        (is (r/ok? (rc/cleanup! ctl h)) "idempotent")
        (is (seq (since agent-id {:turn 0}))
            "the transcript outlives the run — it is the evidence")))))
