(ns hive-spi.worktree-test
  "The worktree contract: the WorktreeRecord shape, the closed liveness
   vocabulary, the lineage fold (a parked owner whose successor lives is
   never dead), the event subjects, and the conformance cases an
   IOwnerLiveness adapter must pass. The cases are proven to discriminate:
   a faithful fake passes them, an adapter that reads unknown as dead fails."
  (:require [clojure.test :refer [deftest is testing]]
            [malli.core :as m]
            [malli.generator :as mg]
            [hive-spi.kanban :as kanban]
            [hive-spi.worktree :as wt]))

;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Fakes: a faithful adapter and two unfaithful ones
;; =============================================================================

(defn- table-liveness
  "An adapter answering from TABLE {owner status}; anything else is :unknown."
  [table]
  (reify wt/IOwnerLiveness
    (owner-status [_ owner] (get table owner :unknown))))

(def ^:private unknown-is-dead
  "Unfaithful: an owner it never saw is read as dead."
  (reify wt/IOwnerLiveness
    (owner-status [_ _] :dead)))

(def ^:private throws
  "Unfaithful: throws on a nil owner, answers a foreign keyword otherwise."
  (reify wt/IOwnerLiveness
    (owner-status [_ owner]
      (if (nil? owner) (throw (ex-info "boom" {})) :gone))))

(def ^:private fixtures
  {:live "ling-a" :parked "ling-b" :dead "ling-c"})

(def ^:private faithful
  (table-liveness {"ling-a" :live "ling-b" :parked "ling-c" :dead}))

;; =============================================================================
;; WorktreeRecord
;; =============================================================================

(def ^:private record
  {:repo    "/home/u/PP/hive/hive-spi"
   :path    "/home/u/PP/hive/.worktrees/hive-spi-feat-x"
   :branch  "feat/x"
   :owner   "ling-a"
   :card    "20261207132400-76cffa6c"
   :base    "github/staging"
   :created "2026-12-07T13:30:00-03:00"})

(deftest worktree-record-shape
  (testing "the full record validates"
    (is (m/validate wt/WorktreeRecord record)))
  (testing "owner, card and base may be absent or nil: a worktree nobody claimed"
    (is (m/validate wt/WorktreeRecord (dissoc record :owner :card :base)))
    (is (m/validate wt/WorktreeRecord (assoc record :owner nil :card nil :base nil))))
  (testing "a detached HEAD has no branch, and the key stays present"
    (is (m/validate wt/WorktreeRecord (assoc record :branch nil)))
    (is (not (m/validate wt/WorktreeRecord (dissoc record :branch)))))
  (testing "repo, path and created are required and non-blank"
    (doseq [k [:repo :path :created]]
      (is (not (m/validate wt/WorktreeRecord (dissoc record k))) (str k))
      (is (not (m/validate wt/WorktreeRecord (assoc record k ""))) (str k))))
  (testing "created is an ISO-8601 instant"
    (is (not (m/validate wt/WorktreeRecord (assoc record :created "yesterday")))))
  (testing "the record is open: an adapter may attach more keys"
    (is (m/validate wt/WorktreeRecord (assoc record :idle-hours 3))))
  (testing "the schema generates only what it admits"
    (is (every? #(m/validate wt/WorktreeRecord %)
                (mg/sample wt/WorktreeRecord {:size 50 :seed 7})))))

;; =============================================================================
;; The liveness vocabulary and dead?
;; =============================================================================

(deftest owner-status-vocabulary-is-closed
  (is (= #{:live :parked :dead :unknown} wt/owner-statuses))
  (doseq [s wt/owner-statuses] (is (m/validate wt/OwnerStatus s)))
  (is (not (m/validate wt/OwnerStatus :gone)))
  (is (not (m/validate wt/OwnerStatus nil))))

(deftest only-dead-is-dead
  (is (true? (wt/dead? :dead)))
  (testing "unknown is never read as dead"
    (is (false? (wt/dead? :unknown))))
  (is (false? (wt/dead? :parked)))
  (is (false? (wt/dead? :live)))
  (testing "anything outside the vocabulary is not dead either"
    (is (false? (wt/dead? nil)))
    (is (false? (wt/dead? :gone)))))

;; =============================================================================
;; Lineage: an owner and its successors answer as one
;; =============================================================================

(deftest lineage-status-folds-owner-and-successors
  (testing "a parked owner whose successor lives is live, never dead"
    (is (= :live (wt/lineage-status [:parked :live])))
    (is (= :live (wt/lineage-status [:dead :live]))))
  (testing "a parked link keeps the lineage parked"
    (is (= :parked (wt/lineage-status [:dead :parked])))
    (is (= :parked (wt/lineage-status [:parked :unknown]))))
  (testing "one unknown link makes a dead lineage unknown, not dead"
    (is (= :unknown (wt/lineage-status [:dead :unknown])))
    (is (= :unknown (wt/lineage-status [:unknown :dead]))))
  (testing "dead only when every link is dead"
    (is (= :dead (wt/lineage-status [:dead])))
    (is (= :dead (wt/lineage-status [:dead :dead]))))
  (testing "no link, or a link outside the vocabulary, is unknown"
    (is (= :unknown (wt/lineage-status [])))
    (is (= :unknown (wt/lineage-status nil)))
    (is (= :unknown (wt/lineage-status [:dead :gone])))))

(deftest lineage-status-is-order-free-and-never-dead-beside-a-live-link
  (let [statuses (vec wt/owner-statuses)]
    (doseq [a statuses b statuses]
      (is (= (wt/lineage-status [a b]) (wt/lineage-status [b a])))
      (when (some #{:live :parked} [a b])
        (is (not (wt/dead? (wt/lineage-status [a b]))) [a b])))))

;; =============================================================================
;; Event subjects
;; =============================================================================

(deftest worktree-subjects-are-hive-v1
  (is (= "hive.v1.worktree.entered" (wt/subject :entered)))
  (is (= "hive.v1.worktree.left" (wt/subject :left)))
  (is (= "hive.v1.worktree.kept" (wt/subject :kept)))
  (is (= "hive.v1.worktree.orphaned" (wt/subject :orphaned)))
  (is (nil? (wt/subject :exploded)) "an event outside the catalog has no subject")
  (is (= "hive.v1.worktree.>" wt/worktree-wildcard))
  (testing "every subject sits under the wildcard and has a payload schema"
    (doseq [[ev subj] wt/subjects]
      (is (.startsWith ^String subj "hive.v1.worktree.") ev)
      (is (some? (get wt/payloads ev)) ev))))

(deftest worktree-payloads
  (is (m/validate (wt/payloads :entered) record))
  (is (m/validate (wt/payloads :left) {:record record :reason :merged-and-clean}))
  (is (m/validate (wt/payloads :kept) {:record record :reason :dirty}))
  (is (not (m/validate (wt/payloads :kept) {:record record})) "a kept worktree says why")
  (is (m/validate (wt/payloads :orphaned) {:record record :owner-status :dead}))
  (is (not (m/validate (wt/payloads :orphaned) {:record record :owner-status :gone}))))

(deftest card-done-subject-lives-with-the-kanban-contract
  (is (= "hive.v1.kanban.card-done" kanban/card-done-subject))
  (is (m/validate kanban/CardDone {:task-id "20261207132400-76cffa6c" :project-id "hive"}))
  (is (m/validate kanban/CardDone {:task-id "t1"}) "project-id is optional")
  (is (not (m/validate kanban/CardDone {:project-id "hive"})))
  (is (not (m/validate kanban/CardDone {:task-id ""}))))

;; =============================================================================
;; Conformance: the cases discriminate
;; =============================================================================

(deftest a-faithful-adapter-passes-conformance
  (let [report (wt/conformance faithful fixtures)]
    (is (every? :ok? report) (pr-str (remove :ok? report)))
    (is (= #{:status/never-throws :status/in-vocabulary :status/nil-owner-is-unknown
             :status/unseen-owner-is-unknown :fixture/live :fixture/parked :fixture/dead}
           (set (map :case report))))))

(deftest conformance-without-fixtures-runs-the-universal-cases
  (let [report (wt/conformance (table-liveness {}))]
    (is (every? :ok? report) (pr-str (remove :ok? report)))
    (is (= 4 (count report)))))

(deftest an-adapter-that-reads-unknown-as-dead-fails
  (let [failed (set (map :case (remove :ok? (wt/conformance unknown-is-dead))))]
    (is (contains? failed :status/unseen-owner-is-unknown))
    (is (contains? failed :status/nil-owner-is-unknown))))

(deftest an-adapter-that-throws-or-leaves-the-vocabulary-fails
  (let [failed (set (map :case (remove :ok? (wt/conformance throws))))]
    (is (contains? failed :status/never-throws))
    (is (contains? failed :status/in-vocabulary))))

(deftest a-fixture-answered-wrongly-fails-its-case
  (let [report (wt/conformance (table-liveness {"ling-a" :live "ling-b" :dead "ling-c" :dead})
                               fixtures)]
    (is (= [:fixture/parked] (mapv :case (remove :ok? report)))
        "a parked owner answered :dead is the failure the contract exists to stop")))

(deftest a-non-adapter-fails-every-case-and-never-throws
  (let [report (wt/conformance {:not "an adapter"} fixtures)]
    (is (vector? report))
    (is (not-any? :ok? report))))
