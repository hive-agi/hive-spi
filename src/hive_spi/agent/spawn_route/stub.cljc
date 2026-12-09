(ns hive-spi.agent.spawn-route.stub
  "In-memory ISpawnRouter: answers from a canned route table instead of
   resolving anything. The reference implementation the conformance suite is
   proven against, and the stand-in cards B and C reuse in their tests (no
   with-redefs anywhere).

   The stub resolves nothing on its own. It reads a TABLE, a map of
   {:provider str :model str} keys to routes, so a test states exactly which
   request it wants resolved and to what. A request the table does not name is
   refused with :spawn-route/unknown-route."
  (:require [hive-spi.agent.spawn-route :as sr]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

(defn- route-key
  "The table key of REQUEST: its raw :provider and :model, as given."
  [request]
  {:provider (:provider request) :model (:model request)})

(defrecord StubSpawnRouter [table calls preflight-answer docs]
  sr/ISpawnRouter
  (route-spawn [_ request]
    (let [req (or request {})]
      (swap! calls conj req)
      (if-let [route (get @table (route-key req))]
        {:ok (assoc route :requested-model? (some? (:model req)))}
        (sr/refusal :spawn-route/unknown-route
                    (str "the stub has no route for " (pr-str (route-key req)))
                    "add the request to the stub's table"))))
  sr/ISpawnPreflight
  (preflight [_ _provider] @preflight-answer)
  sr/ISpawnParamDocs
  (param-docs [_] @docs))

(defn make-router
  "A fresh StubSpawnRouter over TABLE, a map of {:provider .. :model ..} to a
   Routed value {:provider .. :model .. :available-models? [..]}. OPTS may
   carry :preflight (a Refusal or nil, default nil) and :docs (a ParamDocs map
   or nil, default nil)."
  ([] (make-router {}))
  ([table] (make-router table {}))
  ([table {:keys [preflight docs]}]
   (->StubSpawnRouter (atom table) (atom []) (atom (or preflight nil)) (atom (or docs nil)))))

(defn calls
  "The requests a stub has been asked to route, oldest first."
  [stub]
  @(:calls stub))

(defn set-preflight!
  "Make STUB answer REFUSAL (or nil) from `preflight` from now on. Returns nil."
  [stub refusal]
  (reset! (:preflight-answer stub) refusal)
  nil)

(defn harness
  "A fresh conformance harness for `hive-spi.agent.spawn-route/conformance`:
   one stub that resolves :provider \"stub\" with model \"stub-model\" and
   refuses everything else."
  []
  {:router (make-router {{:provider "stub" :model "stub-model"}
                         {:provider "stub" :model "stub-model"
                          :available-models? ["stub-model"]}}
                        {:preflight nil
                         :docs {:model "stub-model" :provider "stub"}})
   :ok-request {:provider "stub" :model "stub-model"}
   :refused-request {:provider "stub" :model "no-such-model"}
   :preflight-provider "stub"})

;; =============================================================================
;; Contracts
;; =============================================================================

(def Stub
  "A StubSpawnRouter."
  [:fn {:error/message "must be a StubSpawnRouter"
        :gen/schema    [:enum :stub]
        :gen/fmap      (fn [_] (make-router))}
   #(instance? StubSpawnRouter %)])

(m/=> make-router [:function
                   [:=> [:cat] Stub]
                   [:=> [:cat [:map-of :map sr/Routed]] Stub]
                   [:=> [:cat [:map-of :map sr/Routed]
                         [:map [:preflight {:optional true} [:maybe sr/Refusal]]
                          [:docs {:optional true} [:maybe sr/ParamDocs]]]] Stub]])
(tc/ann-op make-router)
(m/=> calls [:=> [:cat Stub] [:vector :map]])
(tc/ann-op calls)
(m/=> set-preflight! [:=> [:cat Stub [:maybe sr/Refusal]] :nil])
(tc/ann-op set-preflight!)
(m/=> harness [:=> [:cat]
               [:map [:router Stub]
                [:ok-request sr/Request]
                [:refused-request sr/Request]
                [:preflight-provider :string]]])
(tc/ann-op harness)
