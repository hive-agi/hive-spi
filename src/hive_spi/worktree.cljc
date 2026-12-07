(ns hive-spi.worktree
  "The worktree contract between the component that makes and removes git
   worktrees (hive-git) and the components that know who owns them (the ling
   registry, the card claims).

   Three parts, no implementation:
   - `WorktreeRecord`: what is known about one linked worktree.
   - `IOwnerLiveness`: whether the owner named on a record is still around.
     The answer is one of :live, :parked, :dead, :unknown. Only :dead is
     dead: an adapter that cannot tell answers :unknown, and a consumer must
     never treat :unknown as permission to remove anything.
   - The event subjects a worktree component publishes on
     hive-contracts.event-backbone, with their payload schemas. The subject
     of a card reaching done belongs to the kanban contract
     (hive-spi.kanban/card-done-subject).

   Lineage: a ling that parks is resumed by a successor with another id. An
   owner is answered for its whole lineage (`lineage-status`): a parked
   owner whose successor lives is :live, and a dead owner with one link
   nobody can answer for is :unknown, never :dead.

   Contract: `owner-status` never throws and answers only the four keywords.
   `conformance` holds an adapter to it.

   Protocols are declared inside a guarded block: reloading this namespace
   must not mint a fresh protocol, which would orphan installed adapters."
  (:require [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Schemas
;; =============================================================================

(def ^:private NonBlank
  [:string {:min 1}])

(def IsoInstant
  "An ISO-8601 instant: date, `T`, time to the second, then any fraction,
   zone or offset."
  [:re {:gen/fmap (fn [n] (str "2026-12-07T13:" (+ 10 (mod n 50)) ":00-03:00"))
        :gen/schema :int}
   #"^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}.*$"])

(def WorktreeRecord
  "One linked git worktree.

   :repo    absolute path of the repository's main checkout
   :path    absolute path of the linked worktree
   :branch  the checked-out branch; nil for a detached HEAD (the key stays)
   :owner   the agent or coordinator id that owns the work; nil or absent
            when nobody claimed it
   :card    the kanban card id the work belongs to; nil or absent when none
   :base    the ref the branch was cut from (e.g. github/staging)
   :created when the worktree was made, ISO-8601

   Open: an adapter may attach more keys and consumers must tolerate them."
  [:map
   [:repo NonBlank]
   [:path NonBlank]
   [:branch [:maybe NonBlank]]
   [:owner {:optional true} [:maybe NonBlank]]
   [:card {:optional true} [:maybe NonBlank]]
   [:base {:optional true} [:maybe NonBlank]]
   [:created IsoInstant]])

(def owner-statuses
  "The closed liveness vocabulary."
  #{:live :parked :dead :unknown})

(def OwnerStatus
  "What `owner-status` answers. :parked is a ling waiting on an event with a
   successor to come; :unknown is 'cannot tell', never 'dead'."
  (into [:enum] (sort owner-statuses)))

;; =============================================================================
;; Protocol
;; =============================================================================

(defonce ^:private -iownerliveness-defined? (atom false))

(when #?(:cljr true :default (compare-and-set! -iownerliveness-defined? false true))
  (defprotocol IOwnerLiveness
    "Whether the owner of a worktree is still around."
    (owner-status [this owner]
      "OWNER is an agent or coordinator id (a string; nil is allowed).
       Answers :live, :parked, :dead or :unknown, for the owner's whole
       lineage: a parked owner whose successor lives is :live. An owner the
       adapter has never seen, a nil owner, or any failure to tell is
       :unknown. Never throws.")))

;; =============================================================================
;; Pure helpers
;; =============================================================================

(defn dead?
  "True only for :dead. :unknown, :parked, :live and anything outside the
   vocabulary are not dead."
  [status]
  (= :dead status))

(defn lineage-status
  "Fold the statuses of an owner and its successors into one answer.
   :live when any link is live; else :parked when any is parked; else
   :dead only when there is at least one link and every link is :dead;
   otherwise :unknown (no link, or a link that is :unknown or outside the
   vocabulary). Order does not matter."
  [statuses]
  (let [ss (set statuses)]
    (cond
      (contains? ss :live)   :live
      (contains? ss :parked) :parked
      (= #{:dead} ss)        :dead
      :else                  :unknown)))

;; =============================================================================
;; Event subjects (hive-contracts.event-backbone)
;; =============================================================================

(def subjects
  "Worktree event -> backbone subject.
   :entered   a worktree was made (payload: the WorktreeRecord)
   :left      a worktree was removed, with the reason
   :kept      a removal was declined, with the reason (dirty, unmerged, ...)
   :orphaned  a worktree whose owner is no longer live, with its status"
  {:entered  "hive.v1.worktree.entered"
   :left     "hive.v1.worktree.left"
   :kept     "hive.v1.worktree.kept"
   :orphaned "hive.v1.worktree.orphaned"})

(def worktree-wildcard
  "Subscribes to every worktree event."
  "hive.v1.worktree.>")

(def payloads
  "Worktree event -> malli schema of the payload published on its subject."
  {:entered  WorktreeRecord
   :left     [:map [:record WorktreeRecord] [:reason :keyword]]
   :kept     [:map [:record WorktreeRecord] [:reason :keyword]]
   :orphaned [:map [:record WorktreeRecord] [:owner-status OwnerStatus]]})

(defn subject
  "The backbone subject of worktree EVENT, or nil for an event outside the
   catalog."
  [event]
  (get subjects event))

;; =============================================================================
;; Conformance: the cases every adapter must pass
;; =============================================================================

(defn- check [case-id ok? detail]
  {:case case-id :ok? (boolean ok?) :detail detail})

(m/=> check [:=> [:cat :any :any :any]
             [:map [:case :any] [:ok? :boolean] [:detail :any]]])

(defn- attempt [thunk]
  (try (thunk)
       (catch #?(:clj Throwable :cljs :default :cljr Exception :lpy python/Exception :default :default) t
         {::thrown (ex-message t)})))

;; Answers the thunk's value, or {::thrown message} when it raised.
(m/=> attempt [:=> [:cat ifn?] :any])

(defn- threw? [x]
  (and (map? x) (contains? x ::thrown)))

(m/=> threw? [:=> [:cat :any] :boolean])

(defn conformance
  "Run the contract cases against `impl` and return a vector of
   {:case kw :ok? bool :detail any}. An adapter conforms exactly when every
   case is ok.

   Universal cases: it never throws, it answers only the vocabulary, a nil
   owner is :unknown, and an owner it has never seen is :unknown (an adapter
   that reads 'not found' as dead fails here).

   `fixtures` may name owners the adapter's own test set up:
   {:live id :parked id :dead id}. Each given one adds a case that the
   adapter answers that status for it. :parked is the lineage case: set it
   up as a ling that parked with a live successor pending, and it must not
   answer :dead. `:unseen` overrides the never-seen owner id."
  ([impl] (conformance impl {}))
  ([impl {:keys [unseen] :or {unseen "worktree-conformance-unseen-owner"} :as fixtures}]
   (let [probe   (fn [owner] (attempt #(owner-status impl owner)))
         nil-ans (probe nil)
         unseen-ans (probe unseen)
         fixture-ids (select-keys fixtures [:live :parked :dead])
         fixture-ans (into {} (map (fn [[k id]] [k (probe id)])) fixture-ids)
         answers (into [nil-ans unseen-ans] (vals fixture-ans))]
     (into
      [(check :status/never-throws (not-any? threw? answers)
              (filterv threw? answers))
       (check :status/in-vocabulary (every? #(contains? owner-statuses %) answers)
              (vec (remove #(contains? owner-statuses %) answers)))
       (check :status/nil-owner-is-unknown (= :unknown nil-ans) nil-ans)
       (check :status/unseen-owner-is-unknown (= :unknown unseen-ans) unseen-ans)]
      (map (fn [[k ans]] (check (keyword "fixture" (name k)) (= k ans) ans)))
      (sort-by key fixture-ans)))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def CaseResult
  [:map [:case :keyword] [:ok? :boolean] [:detail :any]])

(def Fixtures
  [:maybe [:map
           [:live {:optional true} :string]
           [:parked {:optional true} :string]
           [:dead {:optional true} :string]
           [:unseen {:optional true} :string]]])

(m/=> dead? [:=> [:cat :any] :boolean])
(tc/ann-op dead?)
(m/=> lineage-status [:=> [:cat [:maybe [:sequential :any]]] OwnerStatus])
(tc/ann-op lineage-status)
(m/=> subject [:=> [:cat :any] [:maybe :string]])
(tc/ann-op subject)
;; The impl is probed through the protocol inside `attempt`, so any value is
;; accepted: a non-adapter fails its cases, it never throws.
(m/=> conformance [:function
                   [:=> [:cat :any] [:vector CaseResult]]
                   [:=> [:cat :any Fixtures] [:vector CaseResult]]])
(tc/ann-op conformance)
