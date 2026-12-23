(ns hive-shape.lang.evidence.kernel
  "The kernel fragment as DATA, and the judgement that reads a tier's
   contract and lowering against it. Pure.

   The fragment is what the ansatz surface elaborates today: the malli
   scalars its `schema->type-expr` maps, the containers it maps, and the
   heads its `elaborate` reads. It is written here ONCE so every foreign tier
   is judged by the same vocabulary; a tier states facts about its language
   and this namespace decides whether the kernel can carry them.

   Every refusal is a NAMED reason with the offending value beside it. A
   judgement that answered only `false` would tell a tier author nothing
   about which of five things to fix."
  (:require [clojure.walk :as walk]
            [malli.core :as m]))

;; =============================================================================
;; Types the kernel carries
;; =============================================================================

(def scalar-schemas
  "malli scalar KEYWORDS with a kernel type: Nat, Bool, String, Float.

   `:int` is Nat in the kernel's v1 embedding; a tier spelling an unsigned
   type says so with `[:int {:min 0}]`, which malli compiles and ansatz reads
   as definitionally Nat. There is no `:nat-int` keyword in malli, only the
   predicate `nat-int?`, which `scalar-predicates` carries."
  #{:int :boolean :string :double})

(def scalar-predicates
  "malli predicate SYMBOLS with a kernel type, the second spelling of the
   same four scalars."
  '#{int? integer? nat-int? pos-int? boolean? string?})

(def container-heads
  "malli container heads with a kernel type: List, Option, Prod."
  #{:vector :sequential :maybe :tuple})

(defn kernel-schema?
  "True iff malli schema form `s` has a kernel type. Pure and total.

   A scalar may carry a property map, `[:int {:min 0}]`, because the kernel
   reads bounds as a refinement. Anything else, `:keyword`, `[:map ...]`,
   `[:fn ...]`, answers false: the kernel carries those as Opaque, and an
   opaque slot proves nothing about the value in it."
  [s]
  (boolean
   (cond
     (contains? scalar-schemas s) true
     (contains? scalar-predicates s) true
     (vector? s)
     (let [[h & more] s
           more (if (map? (first more)) (rest more) more)]
       (cond
         (contains? scalar-schemas h) (empty? more)
         (contains? #{:vector :sequential :maybe} h)
         (and (= 1 (count more)) (kernel-schema? (first more)))
         (= :tuple h) (and (seq more) (every? kernel-schema? more))
         :else false))
     :else false)))

(defn contract-slots
  "`[:=> [:cat a b] ret]` -> `[a b ret]`, or nil when `schema` is not a
   single-arity function schema. Pure."
  [schema]
  (when (and (vector? schema) (= :=> (first schema)) (= 3 (count schema))
             (vector? (second schema)) (= :cat (first (second schema))))
    (conj (vec (rest (second schema))) (nth schema 2))))

;; =============================================================================
;; Forms the kernel reads
;; =============================================================================

(def arithmetic-heads
  "Heads the surface lifts type-directed onto Nat.add and its kin."
  '#{+ - * quot rem})

(def comparison-heads
  "Heads the surface decides on Nat."
  '#{< <= ==})

(def swapped-heads
  "Heads that are the comparison heads with their operands swapped."
  '{> <, >= <=})

(def refused-heads
  "Heads the fragment does not carry, each with the reason a tier reports."
  '{!= :inequality
    /  :ratio-division
    %  :modulo-spelling
    not :negation
    and :conjunction
    or  :disjunction})

(defn normalise
  "Rewrite `>` and `>=` as `<` and `<=` with the operands swapped, at every
   depth. Pure. Nothing else changes: a form outside the fragment stays
   outside it, so the judgement below still names it."
  [form]
  (walk/postwalk
   (fn [x]
     (if (and (seq? x) (= 3 (count x)) (contains? swapped-heads (first x)))
       (list (swapped-heads (first x)) (nth x 2) (second x))
       x))
   form))

(defn body-problems
  "Every way `form` steps outside the fragment, given the lowering's own
   `:name` and `:params`. Empty means the body is inside it. Pure.

   Runs over the NORMALISED form, so `>` never reaches here; a caller that
   skipped `normalise` reports `>` as an unsupported head, which is true."
  [form {:keys [name params]}]
  (let [bound (into #{name} params)
        arity (count params)]
    (letfn [(walk-form [x]
              (cond
                (nat-int? x) []
                (boolean? x) []
                (number? x) [{:reason :non-nat-literal :value x}]
                (symbol? x) (if (contains? bound x) [] [{:reason :free-symbol :symbol x}])
                (seq? x)
                (let [[h & args] x]
                  (cond
                    (= 'if h)
                    (if (= 3 (count args))
                      (into [] (mapcat walk-form) args)
                      [{:reason :malformed-if :form x}])

                    (or (contains? arithmetic-heads h) (contains? comparison-heads h))
                    (if (= 2 (count args))
                      (into [] (mapcat walk-form) args)
                      [{:reason :malformed-operator :form x}])

                    (= name h)
                    (into (if (= arity (count args))
                            []
                            [{:reason :self-call-arity :form x :expected arity}])
                          (mapcat walk-form) args)

                    (contains? refused-heads h)
                    [{:reason (refused-heads h) :form x}]

                    :else [{:reason :unsupported-head :head h :form x}]))
                :else [{:reason :unsupported-form :form x}]))]
      (walk-form form))))

;; =============================================================================
;; The judgement
;; =============================================================================

(defn contract-problems
  "Every way `contract` keeps a declaration out of the kernel. Pure."
  [contract]
  (cond
    (nil? contract) [{:reason :no-contract}]
    (:error contract) [{:reason (:error contract)}]
    :else
    (if-let [slots (contract-slots (:schema contract))]
      (-> []
          (into (map (fn [t] {:reason :unmapped-type :type t})) (:unmapped contract))
          (into (keep (fn [s] (when-not (kernel-schema? s) {:reason :non-kernel-type :schema s})))
                slots))
      [{:reason :not-a-function-schema :schema (:schema contract)}])))

(defn lowering-problems
  "Every way `lowering` keeps a declaration out of the kernel. Pure."
  [lowering]
  (cond
    (nil? lowering) [{:reason :no-lowering}]
    (:error lowering) [(assoc (select-keys lowering [:error :head :form :cause]) :reason (:error lowering))]
    :else (body-problems (normalise (:body lowering)) lowering)))

(defn arity-problems
  "The one cross-check: the contract's parameter count is the lowering's."
  [contract lowering]
  (when (and (map? contract) (not (:error contract))
             (map? lowering) (not (:error lowering)))
    (let [slots (contract-slots (:schema contract))
          n (count (:params lowering))]
      (when (and slots (not= n (dec (count slots))))
        [{:reason :arity-mismatch :contract (dec (count slots)) :lowering n}]))))

(defn judge
  "A tier's contract and lowering for one declaration -> a ProvableAnswer.

   `:provable?` is true iff no problem was found. `:reasons` are the distinct
   reason keywords in order of discovery and `:details` every problem with
   what it saw, so a consumer can both branch and explain."
  [contract lowering]
  (let [problems (-> []
                     (into (contract-problems contract))
                     (into (lowering-problems lowering))
                     (into (arity-problems contract lowering)))]
    {:provable? (empty? problems)
     :reasons   (vec (distinct (map :reason problems)))
     :details   problems}))

(m/=> kernel-schema? [:=> [:cat :any] :boolean])
(m/=> contract-slots [:=> [:cat :any] [:maybe [:vector :any]]])
(m/=> normalise [:=> [:cat :any] :any])
(m/=> body-problems [:=> [:cat :any :map] [:vector :map]])
(m/=> contract-problems [:=> [:cat :any] [:vector :map]])
(m/=> lowering-problems [:=> [:cat :any] [:vector :map]])
(m/=> arity-problems [:=> [:cat :any :any] [:maybe [:vector :map]]])
(m/=> judge [:=> [:cat :any :any] :map])
