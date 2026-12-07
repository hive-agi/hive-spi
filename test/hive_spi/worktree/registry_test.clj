(ns hive-spi.worktree.registry-test
  "The owner-liveness slot: with nothing installed every owner is :unknown
   (never :dead), an installed adapter is resolved on every call, and the
   facade keeps a misbehaving adapter inside the vocabulary."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-spi.worktree :as wt]
            [hive-spi.worktree.registry :as r]))

;; SPDX-License-Identifier: MIT

(use-fixtures :each (fn [f] (r/clear-liveness!) (try (f) (finally (r/clear-liveness!)))))

(defn- table-liveness [table]
  (reify wt/IOwnerLiveness
    (owner-status [_ owner] (get table owner :unknown))))

(deftest degrades-to-unknown-without-an-adapter
  (is (not (r/liveness-set?)))
  (is (r/noop? (r/get-liveness)))
  (testing "every owner is unknown, and unknown is not dead"
    (doseq [owner ["ling-a" "coordinator:3f64a59b" "" nil]]
      (is (= :unknown (r/owner-status owner)) (pr-str owner))
      (is (false? (wt/dead? (r/owner-status owner)))))))

(deftest the-noop-passes-conformance
  (let [report (wt/conformance r/noop-liveness)]
    (is (every? :ok? report) (pr-str (remove :ok? report)))))

(deftest an-installed-adapter-answers-and-clearing-degrades-again
  (let [a (table-liveness {"ling-a" :live "ling-b" :parked})]
    (is (identical? a (r/set-liveness! a)))
    (is (r/liveness-set?))
    (is (= :live (r/owner-status "ling-a")))
    (is (= :parked (r/owner-status "ling-b")))
    (is (= :unknown (r/owner-status "ling-z")))
    (is (nil? (r/clear-liveness!)))
    (is (= :unknown (r/owner-status "ling-a")))))

(deftest a-later-installation-wins-at-call-time
  (r/set-liveness! (table-liveness {"ling-a" :live}))
  (is (= :live (r/owner-status "ling-a")))
  (r/set-liveness! (table-liveness {"ling-a" :dead}))
  (is (= :dead (r/owner-status "ling-a"))
      "the facade reads the slot on every call, never a captured adapter"))

(deftest set-liveness-rejects-a-non-adapter
  (is (thrown? Throwable (r/set-liveness! {:not "an adapter"})))
  (is (not (r/liveness-set?))))

(deftest the-facade-keeps-a-misbehaving-adapter-in-the-vocabulary
  (r/set-liveness! (reify wt/IOwnerLiveness
                     (owner-status [_ owner]
                       (case owner
                         "boom" (throw (ex-info "adapter failure" {}))
                         "gone" :gone
                         :live))))
  (testing "a throw is unknown, never dead"
    (is (= :unknown (r/owner-status "boom"))))
  (testing "an answer outside the vocabulary is unknown"
    (is (= :unknown (r/owner-status "gone"))))
  (is (= :live (r/owner-status "ok"))))

(deftest lineage-owner-status-folds-through-the-slot
  (r/set-liveness! (table-liveness {"ling-a" :parked "ling-a-w-1" :live
                                    "ling-b" :dead "ling-b-r1" :dead}))
  (testing "a parked owner whose successor lives is live"
    (is (= :live (r/lineage-owner-status ["ling-a" "ling-a-w-1"]))))
  (testing "a dead owner whose successor is unseen is unknown, not dead"
    (is (= :unknown (r/lineage-owner-status ["ling-b" "ling-b-w-9"]))))
  (testing "dead only when every link is dead"
    (is (= :dead (r/lineage-owner-status ["ling-b" "ling-b-r1"]))))
  (testing "no lineage is unknown"
    (is (= :unknown (r/lineage-owner-status [])))))
