(ns hive-spi.worktree.registry
  "The DIP swap point for IOwnerLiveness, plus a facade over it.

   One slot. An adapter (the ling registry with its park lineage, the card
   claims) installs itself with `set-liveness!`; consumers call
   `owner-status` and never name an adapter namespace. With nothing
   installed the slot answers from the Noop, whose answer is :unknown for
   every owner: a consumer loads and runs with no adapter on the classpath
   and removes nothing on the strength of a guess.

   The facade resolves the adapter on EVERY call, so a later installation
   is what the next call answers from. It also keeps a misbehaving adapter
   inside the vocabulary: a throw or an answer outside it is :unknown,
   never :dead."
  (:require [hive-spi.slot :as slot]
            [hive-spi.worktree :as wt]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Degraded default
;; =============================================================================

(defrecord NoopOwnerLiveness []
  wt/IOwnerLiveness
  ;; Cannot tell, so it says so. Never :dead.
  (owner-status [_ _owner] :unknown))

(def noop-liveness
  "The degraded default: every owner is :unknown."
  (->NoopOwnerLiveness))

(defn noop?
  "True when `impl` is the degraded default."
  [impl]
  (instance? NoopOwnerLiveness impl))

;; =============================================================================
;; Slot
;; =============================================================================

(defonce ^:private liveness-slot
  (slot/single-slot {:validate #(satisfies? wt/IOwnerLiveness %)
                     :on-empty (constantly noop-liveness)}))

(defn set-liveness!
  "Install ADAPTER as the active IOwnerLiveness. Returns ADAPTER. Throws
   when it does not satisfy the protocol: a wiring error fails loudly at
   startup, unlike a missing adapter which degrades to :unknown."
  [adapter]
  (slot/install! liveness-slot adapter))

(defn get-liveness
  "The active adapter: the installed one, else the Noop."
  []
  (slot/current liveness-slot))

(defn clear-liveness!
  "Remove the installed adapter, so every owner reads :unknown again.
   Returns nil."
  []
  (slot/clear! liveness-slot))

(defn liveness-set?
  "True iff an adapter is explicitly installed. The Noop does not count."
  []
  (slot/present? liveness-slot))

;; =============================================================================
;; Facade
;; =============================================================================

(defn owner-status
  "OWNER's status through the active adapter. See
   hive-spi.worktree/IOwnerLiveness. A throw, or an answer outside the
   vocabulary, is :unknown."
  [owner]
  (let [s (try (wt/owner-status (get-liveness) owner)
               (catch #?(:clj Throwable :cljs :default :cljr Exception :lpy python/Exception :default :default) _
                 :unknown))]
    (if (contains? wt/owner-statuses s) s :unknown)))

(defn lineage-owner-status
  "The status of a lineage given as OWNERS (the owner, then its successors),
   each asked through `owner-status` and folded by
   hive-spi.worktree/lineage-status. For a consumer that already holds the
   lineage; an adapter that knows it answers lineage-aware on its own."
  [owners]
  (wt/lineage-status (map owner-status owners)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Adapter
  "An IOwnerLiveness implementation. Generates the Noop."
  [:fn {:error/message "must satisfy IOwnerLiveness"
        :gen/elements  [noop-liveness]}
   #(satisfies? wt/IOwnerLiveness %)])

(m/=> noop? [:=> [:cat :any] :boolean])
(tc/ann-op noop?)
;; Throws on an impl of the wrong protocol.
(m/=> set-liveness! [:=> [:cat Adapter] Adapter])
(tc/ann-op set-liveness!)
(m/=> get-liveness [:=> [:cat] Adapter])
(tc/ann-op get-liveness)
(m/=> clear-liveness! [:=> [:cat] :nil])
(tc/ann-op clear-liveness!)
(m/=> liveness-set? [:=> [:cat] :boolean])
(tc/ann-op liveness-set?)
(m/=> owner-status [:=> [:cat [:maybe :string]] wt/OwnerStatus])
(tc/ann-op owner-status)
(m/=> lineage-owner-status [:=> [:cat [:maybe [:sequential [:maybe :string]]]] wt/OwnerStatus])
(tc/ann-op lineage-owner-status)
