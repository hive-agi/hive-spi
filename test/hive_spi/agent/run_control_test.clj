(ns hive-spi.agent.run-control-test
  "The run-control contract proved satisfiable by an in-memory fake, a stub
   behind the ports (never a with-redefs), and the two invariants proved
   EXPRESSIBLE. The reusable suite itself lives in
   hive-spi.agent.run-control-tck so outside implementations can run it."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-dsl.result :as r]
            [hive-spi.agent.run-control :as rc]
            [hive-spi.agent.run-control-tck :as tck]))

;; SPDX-License-Identifier: MIT

(defn- fake-state []
  (atom {:runs {} :entries []}))

(defn- append-entry [st agent-id turn]
  (update st :entries conj {:transcript/agent-id agent-id :transcript/turn turn}))

(defrecord FakeRunControl [state]
  rc/IRunSubmit
  (submit! [_ run-spec]
    (if-not (rc/valid-run-spec? run-spec)
      (r/err :run/invalid-spec {:spec run-spec})
      (let [id (str "run-" (count (:runs @state)))
            h  {:run/id id
                :run/adapter (:run/adapter run-spec :fake)
                :run/transcript-ref {:agent-id (:run/agent-id run-spec)
                                     :cursor (:run/resume-from run-spec {:turn 0})}}]
        (swap! state assoc-in [:runs id]
               {:handle h :state :queued :turn 0 :closed? false
                :agent-id (:run/agent-id run-spec)})
        (r/ok h))))

  rc/IRunObserve
  (observe-run [_ handle]
    (if-let [run (get-in @state [:runs (:run/id handle)])]
      (r/ok {:run/state (:state run) :run/cursor {:turn (:turn run)}})
      (r/err :run/unknown {:run/id (:run/id handle)})))

  rc/IRunAwait
  (await-run [this handle timeout-ms]
    (let [deadline (+ (System/currentTimeMillis) timeout-ms)]
      (loop []
        (let [obs (rc/observe-run this handle)]
          (cond
            (r/err? obs) (r/err :run/unknown {:run/id (:run/id handle)})

            (rc/terminal? (:ok obs))
            (let [run (get-in @state [:runs (:run/id handle)])]
              (r/ok (cond-> (assoc (:ok obs) :run/final-cursor {:turn (:turn run)})
                      (= :failed (:run/state (:ok obs)))
                      (assoc :run/error {:error/type :run/fake-failure}))))

            (< (System/currentTimeMillis) deadline)
            (do (Thread/sleep 1) (recur))

            ;; A timeout is not a terminal state — the run is still going.
            :else (r/err :run/timeout {:run/id (:run/id handle) :timeout-ms timeout-ms}))))))

  rc/IRunCancel
  (cancel! [this handle]
    (let [id (:run/id handle)]
      (if-not (get-in @state [:runs id])
        (r/err :run/unknown {:run/id id})
        (do (swap! state update-in [:runs id]
                   (fn [run]
                     (if (contains? rc/terminal-states (:state run))
                       run
                       ;; flush-before-terminal: close, THEN publish.
                       (assoc run :closed? true :state :cancelled))))
            (rc/observe-run this handle)))))

  rc/IRunCleanup
  (cleanup! [_ _handle] (r/ok nil)))

(defn- fake-run-control [] (->FakeRunControl (fake-state)))

(defn- advance!
  "Drive the fake forward one turn, writing a transcript entry."
  [ctl handle]
  (let [id (:run/id handle)]
    (swap! (:state ctl)
           (fn [st]
             (let [run (get-in st [:runs id])]
               (-> st
                   (append-entry (:agent-id run) (inc (:turn run)))
                   (assoc-in [:runs id] (assoc run :turn (inc (:turn run)) :state :running))))))))

(defn- finish!
  "Terminate the fake run the way an implementation MUST: close the transcript
   first, publish the terminal state second."
  [ctl handle terminal]
  (let [id (:run/id handle)]
    (swap! (:state ctl)
           (fn [st]
             (-> st
                 (assoc-in [:runs id :closed?] true)
                 (assoc-in [:runs id :state] terminal))))))

(defn- transcript-since
  "Stand-in for a transcript store read: entries strictly after cursor."
  [ctl agent-id cursor]
  (->> (:entries @(:state ctl))
       (filter #(and (= agent-id (:transcript/agent-id %))
                     (> (:transcript/turn %) (:turn cursor))))
       vec))

(deftest fake-satisfies-every-port
  (let [ctl (fake-run-control)]
    (is (satisfies? rc/IRunSubmit ctl))
    (is (satisfies? rc/IRunAwait ctl))
    (is (satisfies? rc/IRunObserve ctl))
    (is (satisfies? rc/IRunCancel ctl))
    (is (satisfies? rc/IRunCleanup ctl))
    (is (not (satisfies? rc/IRunContinue ctl))
        "continuation is optional: a provider that cannot continue need not pretend")))

(deftest fake-passes-the-conformance-suite
  (let [ctl (fake-run-control)]
    (tck/run-control-suite
     {:ctl    ctl
      :drive! (fn [h] (advance! ctl h))
      :end!   (fn [h terminal] (finish! ctl h terminal))
      :since  (fn [agent-id cursor] (transcript-since ctl agent-id cursor))})))

(deftest cancel-publishes-cancelled-after-the-flush
  (let [ctl (fake-run-control)
        h   (:ok (rc/submit! ctl {:run/agent-id "agent-beta" :run/task "long one"}))]
    (advance! ctl h)
    (let [st (:ok (rc/cancel! ctl h))]
      (is (= :cancelled (:run/state st)))
      (is (rc/terminal? st))
      (is (true? (get-in @(:state ctl) [:runs (:run/id h) :closed?]))
          "closed before :cancelled was published"))
    (testing "cancelling an already-terminal run reports the state it found"
      (is (= :cancelled (:run/state (:ok (rc/cancel! ctl h))))))))

(deftest run-spec-refuses-a-host-bound-or-incomplete-spec
  (testing "agent-id and task are required"
    (is (not (rc/valid-run-spec? {:run/task "no agent id"})))
    (is (not (rc/valid-run-spec? {:run/agent-id "a"}))))
  (testing "resume-from is a BARE cursor, never a store"
    (is (rc/valid-run-spec? {:run/agent-id "a" :run/task "t" :run/resume-from {:turn 7}}))
    (is (not (rc/valid-run-spec? {:run/agent-id "a" :run/task "t" :run/resume-from {:store :x}})))))

(deftest terminal-states-are-exactly-the-three
  (is (= #{:succeeded :failed :cancelled} rc/terminal-states))
  (is (rc/terminal? {:run/state :failed}))
  (is (not (rc/terminal? {:run/state :running})))
  (is (not (rc/terminal? {:run/state :queued}))))

(deftest outcome-extends-status-and-never-drifts
  (is (rc/valid-run-outcome? {:run/state :failed :run/cursor {:turn 2}
                              :run/final-cursor {:turn 2}
                              :run/error {:error/type :run/boom}}))
  (is (not (rc/valid-run-outcome? {:run/state :failed :run/cursor {:turn 2}}))
      "a terminal outcome without a final cursor states nothing the invariant can check"))

(deftest reloading-the-ns-keeps-installed-providers-valid
  (let [ctl (fake-run-control)]
    (require 'hive-spi.agent.run-control :reload)
    (is (satisfies? rc/IRunSubmit ctl)
        "defonce-guarded protocols are not re-minted on reload")))
