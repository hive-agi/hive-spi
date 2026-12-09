(ns hive-spi.agent.spawn-route.registry
  "The DIP swap point for ISpawnRouter, plus a facade over it.

   One slot. The agent backend (hive-agent) installs its router with
   `set-router!` at initialize! and clears it with `clear-router!` at
   shutdown!; consumers (the hive-mcp spawn path) call `route-spawn`,
   `preflight` and `param-docs` and never name a router namespace. With
   nothing installed the slot answers from the Noop: provider and model pass
   through untouched, nothing is refused, and there are no docs, so a consumer
   loads and runs with no router on the classpath.

   The facade resolves the adapter on EVERY call, so a later installation is
   what the next call answers from. It also keeps a misbehaving adapter inside
   the vocabulary: a throw, or an answer that is not a Result, becomes a
   refusal, never an escaping exception."
  (:require [hive-spi.agent.spawn-route :as sr]
            [hive-spi.slot :as slot]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Degraded default
;; =============================================================================

(defrecord NoopSpawnRouter []
  sr/ISpawnRouter
  ;; Pass the request through untouched. A nil request reads as {} so the
  ;; answer is always a valid Result.
  (route-spawn [_ request] {:ok (or request {})})
  sr/ISpawnPreflight
  ;; Nothing to preflight: no provider is refused.
  (preflight [_ _provider] nil)
  sr/ISpawnParamDocs
  ;; No docs.
  (param-docs [_] nil))

(def noop-router
  "The degraded default: every request passes through, nothing is refused."
  (->NoopSpawnRouter))

(defn noop?
  "True when `impl` is the degraded default."
  [impl]
  (instance? NoopSpawnRouter impl))

;; =============================================================================
;; Slot
;; =============================================================================

(defonce ^:private router-slot
  (hive-spi.slot/single-slot
   {:validate #(satisfies? sr/ISpawnRouter %)
    :on-empty (constantly noop-router)}))

(defn set-router!
  "Install ADAPTER as the active ISpawnRouter. Returns ADAPTER. Throws when it
   does not satisfy the protocol: a wiring error fails loudly at startup,
   unlike a missing router which degrades to the Noop."
  [adapter]
  (hive-spi.slot/install! router-slot adapter))

(defn get-router
  "The active adapter: the installed one, else the Noop."
  []
  (hive-spi.slot/current router-slot))

(defn clear-router!
  "Remove the installed adapter, so every request passes through again.
   Returns nil."
  []
  (hive-spi.slot/clear! router-slot))

(defn router-set?
  "True iff an adapter is explicitly installed. The Noop does not count."
  []
  (hive-spi.slot/present? router-slot))

;; =============================================================================
;; Facade
;; =============================================================================

(defn- adapter-failure
  "The refusal the facade answers when the adapter throws or answers something
   that is not a Result. NAMES the fault so a caller can tell it from the
   adapter's own refusal."
  [detail]
  {:error :spawn-route/adapter-failure
   :message "the spawn router did not answer a valid Result"
   :fix (str "fix the installed ISpawnRouter: " detail)})

(defn route-spawn
  "REQUEST's route through the active adapter. See
   hive-spi.agent.spawn-route/ISpawnRouter. A throw, or an answer outside the
   Result vocabulary, is a refusal, never an escaping exception."
  ([request] (route-spawn request nil))
  ([request _opts]
   (let [ans (try (sr/route-spawn (get-router) request)
                  (catch #?(:clj Throwable :cljs :default :cljr Exception :lpy python/Exception :default :default) t
                    (adapter-failure (ex-message t))))]
     (if (and (map? ans) (or (contains? ans :ok) (contains? ans :error)))
       ans
       (adapter-failure (pr-str ans))))))

(defn preflight
  "PROVIDER's preflight through the active adapter, when it offers one. See
   hive-spi.agent.spawn-route/ISpawnPreflight. Nil when the adapter does not
   offer preflight, or when the provider can serve."
  [provider]
  (let [adapter (get-router)]
    (if (satisfies? sr/ISpawnPreflight adapter)
      (try (sr/preflight adapter provider)
           (catch #?(:clj Throwable :cljs :default :cljr Exception :lpy python/Exception :default :default) _
             (adapter-failure "preflight threw")))
      nil)))

(defn param-docs
  "The active adapter's parameter docs, when it offers them. See
   hive-spi.agent.spawn-route/ISpawnParamDocs. Nil when it offers none."
  []
  (let [adapter (get-router)]
    (when (satisfies? sr/ISpawnParamDocs adapter)
      (try (sr/param-docs adapter)
           (catch #?(:clj Throwable :cljs :default :cljr Exception :lpy python/Exception :default :default) _
             nil)))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Adapter
  "An ISpawnRouter implementation. Generates the Noop."
  [:fn {:error/message "must satisfy ISpawnRouter"
        :gen/elements  [noop-router]}
   #(satisfies? sr/ISpawnRouter %)])

(m/=> noop? [:=> [:cat :any] :boolean])
(tc/ann-op noop?)
;; Throws on an impl of the wrong protocol.
(m/=> set-router! [:=> [:cat Adapter] Adapter])
(tc/ann-op set-router!)
(m/=> get-router [:=> [:cat] Adapter])
(tc/ann-op get-router)
(m/=> clear-router! [:=> [:cat] :nil])
(tc/ann-op clear-router!)
(m/=> router-set? [:=> [:cat] :boolean])
(tc/ann-op router-set?)
(m/=> route-spawn [:function
                   [:=> [:cat [:maybe sr/Request]] sr/Result]
                   [:=> [:cat [:maybe sr/Request] :any] sr/Result]])
(tc/ann-op route-spawn)
(m/=> preflight [:=> [:cat [:maybe :string]] [:maybe sr/Refusal]])
(tc/ann-op preflight)
(m/=> param-docs [:=> [:cat] [:maybe sr/ParamDocs]])
(tc/ann-op param-docs)
