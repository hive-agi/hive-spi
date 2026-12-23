(ns hive-shape.lang.evidence
  "What a foreign tier's `:evidence` entry buys: `provable?` and `lift`,
   derived over a tier VALUE and one of its declarations.

   A tier publishes two primitives and no more:

     :contract  (f decl [opts]) -> Contract | nil
                the declaration's OWN type signature as ONE malli function
                schema `[:=> [:cat ...] ret]`. nil when the declaration is not
                a function or the language states no types.
     :lower     (f decl [opts]) -> Lowering | {:error :reason}
                the body in the Clojure-shaped kernel surface: `(+ a b)`,
                `(if (< a b) a b)`, recursion on the declaration's own name.

   Everything else derives here. The malli contract is the single source:
   `hive-spi.schema.typed/schema->type` projects it to a Typed Clojure type,
   and ansatz's `a/defn` reads it from the `m/=>` registry as the kernel
   signature. `lift` therefore answers the two forms a kernel session evals,
   as plain data, and this namespace requires neither library.

   Entry points resolve through `*resolve*`, read at CALL time, so a test
   injects a stub tier by binding it rather than by redefining a var."
  (:require [hive-shape.lang.evidence.kernel :as kernel]
            [hive-shape.lang.schema :as ls]
            [malli.core :as m]))

(def ^:dynamic *resolve*
  "symbol -> the function it names, or nil. The seam every entry call passes
   through. Default: `requiring-resolve`, swallowing a load failure into nil."
  (fn [sym]
    (try (some-> (requiring-resolve sym) deref)
         (catch Throwable _ nil))))

(defn- entry
  "The function `tier` names at `path`, resolved, or nil."
  [tier path]
  (let [s (get-in tier path)]
    (when (symbol? s) (*resolve* s))))

(defn supports?
  "True iff `tier` publishes an `:evidence` entry at all."
  [tier]
  (boolean (:evidence tier)))

(defn contract
  "`tier`'s contract for `decl`: a Contract, nil when the tier states none
   for it, or `{:error ...}` when the entry is absent, unresolvable, or
   answered something that is not a Contract."
  [tier decl]
  (cond
    (not (supports? tier)) {:error :no-evidence-entry}
    :else
    (if-let [f (entry tier [:evidence :contract])]
      (let [a (try (f decl) (catch Throwable t {:error :contract-threw :detail (ex-message t)}))]
        (cond
          (nil? a) nil
          (and (map? a) (:error a)) a
          (ls/valid-contract? a) a
          :else {:error :malformed-contract :answer a}))
      {:error :contract-does-not-resolve :symbol (get-in tier [:evidence :contract])})))

(defn lower
  "`tier`'s lowering of `decl`: a Lowering, or `{:error ...}`."
  [tier decl]
  (cond
    (not (supports? tier)) {:error :no-evidence-entry}
    :else
    (if-let [f (entry tier [:evidence :lower])]
      (let [a (try (f decl) (catch Throwable t {:error :lower-threw :detail (ex-message t)}))]
        (cond
          (and (map? a) (:error a)) a
          (ls/valid-lowering? a) a
          :else {:error :malformed-lowering :answer a}))
      {:error :lower-does-not-resolve :symbol (get-in tier [:evidence :lower])})))

(defn provable
  "The ProvableAnswer for `decl` under `tier`: whether the kernel can carry
   it, and every reason it cannot. Never throws."
  [tier decl]
  (if-not (supports? tier)
    {:provable? false :reasons [:no-evidence-entry] :details [{:reason :no-evidence-entry}]}
    (kernel/judge (contract tier decl) (lower tier decl))))

(defn provable?
  "True iff `decl` under `tier` is inside the kernel fragment."
  [tier decl]
  (boolean (:provable? (provable tier decl))))

(defn lift
  "The kernel forms for `decl` under `tier`, or `{:error :not-provable ...}`.

   `:forms` are two plain lists a kernel session evals in order: the `m/=>`
   registration and the `a/defn`. They are DATA: this library has no ansatz
   dependency, and a consumer that does (hive-ansatz, hive-schemas.proven)
   evals them under its own kernel and env."
  [tier decl]
  (let [p (provable tier decl)]
    (if-not (:provable? p)
      (assoc p :error :not-provable)
      (let [c (contract tier decl)
            l (lower tier decl)
            body (kernel/normalise (:body l))]
        {:name     (:name l)
         :params   (:params l)
         :body     body
         :contract c
         :forms    [(list 'malli.core/=> (:name l) (:schema c))
                    (list 'ansatz.core/defn (:name l) (:params l) body)]}))))

(m/=> supports? [:=> [:cat :any] :boolean])
(m/=> contract [:=> [:cat :map :any] [:maybe :map]])
(m/=> lower [:=> [:cat :map :any] :map])
(m/=> provable [:=> [:cat :map :any] ls/ProvableAnswer])
(m/=> provable? [:=> [:cat :map :any] :boolean])
(m/=> lift [:=> [:cat :map :any] :map])
