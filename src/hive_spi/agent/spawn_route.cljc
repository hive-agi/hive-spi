(ns hive-spi.agent.spawn-route
  "The spawn-route contract between the component that owns provider, model and
   vendor routing (hive-agent) and the components that ask it for a route (the
   hive-mcp spawn path, the agent tool's parameter docs).

   Provider, model and vendor routing belongs to the agent backend, never to
   the host kernel: hive-mcp core must not carry agentic-loop specifics, and an
   addon must not import hive-mcp. The two meet through this port (DIP, OCP).

   Three parts, no implementation:
   - `ISpawnRouter` (required): resolve a spawn request's provider and model.
   - `ISpawnPreflight` (optional): can this provider serve right now?
   - `ISpawnParamDocs` (optional): the model and provider help text a tool
     description shows.

   A request names `:provider` and `:model` as RAW strings, exactly as the
   caller typed them (`\"gemini\"`, `\"venice:qwen3-coder\"`); the router owns
   every spelling, the vendor, the substrate and the default. The answer is a
   hive-dsl.result Result:

     ok  {:provider str :model str :requested-model? bool :available-models? [str]}
     err {:error kw :message str :fix str}

   `hive-spi.agent.spawn-route.registry` is the single slot. With nothing
   installed the Noop passes the request through (`{:ok request}`), refuses
   nothing and documents nothing.

   Protocols are declared inside a guarded block: reloading this namespace must
   not mint a fresh protocol, which would orphan an installed router."
  (:require [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Schemas
;; =============================================================================

(def Request
  "What a caller asks the router to route. `:provider` and `:model` are RAW
   strings, exactly as typed; the router owns every spelling. All keys are
   optional: a request that names neither asks the router for its own default.
   Open: an adapter may attach more keys and consumers must tolerate them."
  [:map
   [:provider {:optional true} [:maybe :string]]
   [:model {:optional true} [:maybe :string]]
   [:agent-type {:optional true} [:maybe [:or :string :keyword]]]
   [:spawn-mode {:optional true} [:maybe [:or :string :keyword]]]])

(def Routed
  "The ok side of a Result: the route the router settled on.

   :provider           the resolved provider, a raw string (nil when the
                       request named none and the router has no default)
   :model              the resolved model, a raw string (nil as for :provider)
   :requested-model?   true when the request named a model of its own, so a
                       caller can tell a resolved default from a request
   :available-models?  the models the router knows for the provider, or nil

   Open: an adapter may attach more keys. Every key is optional so the Noop's
   passthrough (the request itself) is a Routed value."
  [:map
   [:provider {:optional true} [:maybe :string]]
   [:model {:optional true} [:maybe :string]]
   [:requested-model? {:optional true} [:maybe :boolean]]
   [:available-models? {:optional true} [:maybe [:sequential :string]]]])

(def Refusal
  "The err side of a Result: why a route was refused, and what the caller can
   do about it. `:error` is a provider-agnostic keyword; `:message` says what
   was refused; `:fix` says the remedy."
  [:map
   [:error :keyword]
   [:message :string]
   [:fix :string]])

(def Result
  "What `route-spawn` answers: a hive-dsl.result Result. The ok side is a
   Routed value; the err side is a Refusal."
  [:or
   [:map [:ok Routed]]
   Refusal])

(def ParamDocs
  "What `param-docs` answers: the model and provider help text a tool
   description shows. Nil means no docs."
  [:map
   [:model :string]
   [:provider :string]])

;; =============================================================================
;; Protocols
;; =============================================================================

(defonce ^:private -ispawnrouter-defined? (atom false))

(when #?(:cljr true :default (compare-and-set! -ispawnrouter-defined? false true))
  (defprotocol ISpawnRouter
    "Resolve a spawn request's provider and model. The one required port."
    (route-spawn [this request]
      "REQUEST is a Request (a map; nil is tolerated and read as {}).
       Answers a Result: `{:ok Routed}` for a route, or `{:error kw :message
       str :fix str}` for a refusal. The router owns every spelling and the
       vendor; the caller names `:provider` and `:model` as raw strings.")))

(defonce ^:private -ispawnpreflight-defined? (atom false))

(when #?(:cljr true :default (compare-and-set! -ispawnpreflight-defined? false true))
  (defprotocol ISpawnPreflight
    "Optional: can this provider serve right now, before a spawn is attempted?"
    (preflight [this provider]
      "PROVIDER is a raw string. Answers nil when the provider can serve, or a
       Refusal map when it cannot. Cheap and side-effect free.")))

(defonce ^:private -ispawnparamdocs-defined? (atom false))

(when #?(:cljr true :default (compare-and-set! -ispawnparamdocs-defined? false true))
  (defprotocol ISpawnParamDocs
    "Optional: the model and provider help text a tool description shows."
    (param-docs [this]
      "Answers a ParamDocs map, or nil when this router documents nothing.")))

;; =============================================================================
;; Pure helpers
;; =============================================================================

(defn refusal
  "A Refusal map: the err side of a Result. ERROR is a provider-agnostic
   keyword, MESSAGE says what was refused, FIX says the remedy."
  [error message fix]
  (r/err error {:message message :fix fix}))

(defn valid-request?
  "True when X is a Request."
  [x]
  (m/validate Request x))

(defn valid-routed?
  "True when X is a Routed value."
  [x]
  (m/validate Routed x))

(defn valid-refusal?
  "True when X is a Refusal."
  [x]
  (m/validate Refusal x))

(defn valid-result?
  "True when X is a Result."
  [x]
  (m/validate Result x))

(defn valid-param-docs?
  "True when X is a ParamDocs map."
  [x]
  (m/validate ParamDocs x))

(defn ok?
  "True when RESULT is the ok side of a Result."
  [result]
  (r/ok? result))

(defn err?
  "True when RESULT is the err side of a Result."
  [result]
  (r/err? result))

;; =============================================================================
;; Conformance: the cases every router must pass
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

(defn- a-result? [x]
  (and (not (threw? x)) (m/validate Result x)))

(defn- result-of
  "`route-spawn` of REQUEST, or {::thrown message} when it raised."
  [impl request]
  (attempt #(route-spawn impl request)))

(defn- route-checks
  "The universal cases over the Results probed. A nil answer stands for a
   fixture the caller did not supply."
  [nil-ans empty-ans ok-ans refused-ans]
  (let [answers (cond-> [nil-ans empty-ans]
                  (some? ok-ans)      (conj ok-ans)
                  (some? refused-ans) (conj refused-ans))]
    [(check :route/never-throws (not-any? threw? answers) (filterv threw? answers))
     (check :route/valid-result (every? a-result? answers) (vec (remove a-result? answers)))
     (check :route/nil-request-is-a-result (a-result? nil-ans) nil-ans)]))

(defn- fixture-checks
  "The cases a supplied fixture adds: an ok-request must answer ok, a
   refused-request must answer a refusal carrying a string :message and :fix."
  [ok-request ok-ans refused-request refused-ans]
  (cond-> []
    ok-request
    (conj (check :fixture/ok-request (and (not (threw? ok-ans)) (r/ok? ok-ans)) ok-ans))
    refused-request
    (conj (check :fixture/refused-request
                 (and (not (threw? refused-ans)) (r/err? refused-ans)
                      (string? (:message refused-ans)) (string? (:fix refused-ans)))
                 refused-ans))))

(defn- optional-checks
  "The cases the optional ports add, when IMPL offers them."
  [impl preflight-provider]
  (let [pf   (when (and (satisfies? ISpawnPreflight impl) (some? preflight-provider))
               (let [ans (attempt #(preflight impl preflight-provider))]
                 (check :preflight/nil-or-refusal
                        (or (nil? ans) (and (not (threw? ans)) (m/validate Refusal ans)))
                        ans)))
        docs (when (satisfies? ISpawnParamDocs impl)
               (let [ans (attempt #(param-docs impl))]
                 (check :param-docs/nil-or-docs
                        (or (nil? ans) (and (not (threw? ans)) (m/validate ParamDocs ans)))
                        ans)))]
    (remove nil? [pf docs])))

(defn conformance
  "Run the contract cases against `impl` and return a vector of
   {:case kw :ok? bool :detail any}. A router conforms exactly when every case
   is ok.

   Universal cases: `route-spawn` never throws, every answer is a valid Result,
   and a nil request is a Result too (a router that needs a provider refuses,
   it never crashes).

   `fixtures` may name requests the router's own test set up:
   {:ok-request req :refused-request req :preflight-provider str}. Each given
   one adds a case: :ok-request must answer ok, :refused-request must answer a
   refusal carrying a string :message and :fix. When `impl` satisfies
   ISpawnPreflight and :preflight-provider is given, its answer must be nil or
   a Refusal; when it satisfies ISpawnParamDocs, `param-docs` must answer nil
   or a ParamDocs map."
  ([impl] (conformance impl {}))
  ([impl {:keys [ok-request refused-request preflight-provider]}]
   (let [nil-ans     (result-of impl nil)
         empty-ans   (result-of impl {})
         ok-ans      (when ok-request (result-of impl ok-request))
         refused-ans (when refused-request (result-of impl refused-request))]
     (into (route-checks nil-ans empty-ans ok-ans refused-ans)
           (concat (fixture-checks ok-request ok-ans refused-request refused-ans)
                   (optional-checks impl preflight-provider))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def CaseResult
  [:map [:case :keyword] [:ok? :boolean] [:detail :any]])

(def Fixtures
  [:maybe [:map
           [:ok-request {:optional true} Request]
           [:refused-request {:optional true} Request]
           [:preflight-provider {:optional true} [:maybe :string]]]])

(m/=> refusal [:=> [:cat :keyword :string :string] Result])
(tc/ann-op refusal)
(m/=> valid-request? [:=> [:cat :any] :boolean])
(tc/ann-op valid-request?)
(m/=> valid-routed? [:=> [:cat :any] :boolean])
(tc/ann-op valid-routed?)
(m/=> valid-refusal? [:=> [:cat :any] :boolean])
(tc/ann-op valid-refusal?)
(m/=> valid-result? [:=> [:cat :any] :boolean])
(tc/ann-op valid-result?)
(m/=> valid-param-docs? [:=> [:cat :any] :boolean])
(tc/ann-op valid-param-docs?)
(m/=> ok? [:=> [:cat :any] :boolean])
(tc/ann-op ok?)
(m/=> err? [:=> [:cat :any] :boolean])
(tc/ann-op err?)
;; The impl is probed through the protocol inside `attempt`, so any value is
;; accepted: a non-router fails its cases, it never throws.
(m/=> conformance [:function
                   [:=> [:cat :any] [:vector CaseResult]]
                   [:=> [:cat :any Fixtures] [:vector CaseResult]]])
(tc/ann-op conformance)
