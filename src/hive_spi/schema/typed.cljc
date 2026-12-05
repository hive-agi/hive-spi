(ns hive-spi.schema.typed
  "Derive Typed Clojure type syntax (as data) from a hive-registry malli schema.

   `schema->type` gives the validator-type (values that pass m/validate);
   `schema->parser-type` gives the type of m/parse results, wrapped as
   `(t/U (t/Val :malli.core/invalid) ..)`. Mapping:
     :map -> t/HMap, :multi/:or -> t/U, :maybe -> t/Nilable, :enum -> U of
     t/Val, :and -> first member, :=> -> [Arg.. :-> Ret], :function -> t/IFn,
     :orn -> t/U (tagged '[(t/Val k) T] in parser mode), :* / :+ / :repeat ->
     t/Seqable (t/Vec in parser mode), scalars -> t/Str|Kw|Sym|AnyInteger|
     Bool|UUID, :vector -> t/Vec, :sequential -> t/SequentialColl, :set ->
     t/Set, :map-of -> t/Map. Named registry refs deref through the registry;
     unknown nodes -> t/Any. Output is fully-qualified `typed.clojure/*`
     symbols; requires only malli.core."
  (:require [malli.core :as m]
            [hive-spi.schema.registry :as reg]))

;; SPDX-License-Identifier: MIT
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

(def ^:private Any 'typed.clojure/Any)

(declare -walk)

(defn- map->hmap
  "[:map ...] -> (t/HMap :mandatory {..} :optional {..}). Omits empty sections."
  [sch mode]
  (let [{req true opt false}
        (->> (m/children sch)
             (group-by (fn [[_ props _]] (not (:optional props)))))
        pair (fn [[k _ vs]] [k (-walk vs mode)])
        reqm (into {} (map pair) req)
        optm (into {} (map pair) opt)]
    (concat (list 'typed.clojure/HMap)
            (when (seq reqm) [:mandatory reqm])
            (when (seq optm) [:optional optm]))))

(defn- param-members
  "Positional members of a :=> param schema: the children of a :cat / :tuple,
   the entry schemas of a :catn, else the param itself as the sole member."
  [param]
  (case (m/type param)
    (:cat :tuple) (vec (m/children param))
    :catn         (mapv #(nth % 2) (m/children param))
    [param]))

(defn- arg-arities
  "Positional arg-type vectors a :=> param admits (args validate). A `[:? T]`
   member forks every arity into one without and one with T; a trailing
   `[:* T]` is the rest `T :*` and a trailing `[:+ T]` is `T T :*`. Any other
   member, a non-trailing repeat included, is one positional arg."
  [param]
  (let [ms    (param-members param)
        last? #(= % (dec (count ms)))
        item  #(-walk (first (m/children %)) :validator)
        add   (fn [arities & ts] (mapv #(into % ts) arities))]
    (reduce (fn [arities [i member]]
              (let [t (m/type member)]
                (cond
                  (= t :?)                    (into arities (add arities (item member)))
                  (and (= t :*) (last? i))    (add arities (item member) :*)
                  (and (= t :+) (last? i))    (add arities (item member) (item member) :*)
                  :else                       (add arities (-walk member :validator)))))
            [[]]
            (map-indexed vector ms))))

(defn- fn-arities
  "[:=> param ret] -> every `[ArgT.. :-> RetT]` arity its param admits."
  [sch mode]
  (let [[param ret] (m/children sch)
        rt          (-walk ret mode)]
    (mapv #(conj % :-> rt) (arg-arities param))))

(defn- ifn-of
  "The sole arity vector, or (t/IFn arity..) when there are several."
  [arities]
  (let [as (vec (distinct arities))]
    (if (= 1 (count as)) (first as) (cons 'typed.clojure/IFn as))))

(defn- fn-arity
  "[:=> param ret] -> `[ArgT.. :-> RetT]`, or t/IFn over the arities an
   optional (:?) or trailing variadic (:* / :+) param member admits."
  [sch mode]
  (ifn-of (fn-arities sch mode)))

(defn- expand-keys
  "{[k ..] v} -> {k v ..}: a table row may name several schema types."
  [rows]
  (into {} (for [[ks v] rows, k ks] [k v])))

(def ^:private scalar-types
  "Leaf schema types whose Typed Clojure type ignores children and mode."
  (expand-keys
   {[:any 'any? :fn]                                     Any
    [:string 'string?]                                   'typed.clojure/Str
    [:int 'integer? 'int? 'pos-int? 'neg-int? 'nat-int?] 'typed.clojure/AnyInteger
    [:double 'double?]                                   'Double
    [:float 'float?]                                     (list 'typed.clojure/U 'Double 'Float)
    [:> :< :>= :<= 'number? 'pos? 'neg? 'zero?
     'rational? 'decimal? 'ratio?]                       'typed.clojure/Num
    [:boolean 'boolean?]                                 'typed.clojure/Bool
    [:keyword 'keyword? :qualified-keyword
     'qualified-keyword? 'simple-keyword?]               'typed.clojure/Kw
    [:symbol 'symbol? :qualified-symbol
     'qualified-symbol? 'simple-symbol?]                 'typed.clojure/Sym
    [:nil 'nil?]                                         (list 'typed.clojure/Val nil)
    [:uuid]                                              'typed.clojure/UUID}))

(defn- walk-children [sch mode] (mapv #(-walk % mode) (m/children sch)))

(defn- walk-first [sch mode] (-walk (first (m/children sch)) mode))

(defn- wrap-first
  "Emitter for a one-child collection type: (Head ChildT)."
  [head]
  (fn [sch mode] (list head (walk-first sch mode))))

(defn- union-of
  "(t/U T..), or the sole T when there is one."
  [ts]
  (if (= 1 (count ts)) (first ts) (cons 'typed.clojure/U ts)))

(defn- orn-branch
  "One :orn branch: tagged '[(t/Val k) T] in parser mode, else T."
  [mode [k _ s]]
  (let [it (-walk s mode)]
    (if (= mode :parser)
      (list 'quote [(list 'typed.clojure/Val k) it])
      it)))

(defn- repeat-type
  "A :* / :+ / :repeat: t/Vec of parsed items in parser mode, else t/Seqable."
  [sch mode]
  (list (if (= mode :parser) 'typed.clojure/Vec 'typed.clojure/Seqable)
        (walk-first sch mode)))

(def ^:private composite-emitters
  "Schema type -> (fn [schema mode] type-syntax) for types built from their
   children. Adding a malli type is one row here, not another `case` arm."
  (expand-keys
   {[:map]                   map->hmap
    [:map-of]                (fn [sch mode] (cons 'typed.clojure/Map (walk-children sch mode)))
    [:vector]                (wrap-first 'typed.clojure/Vec)
    [:sequential]            (wrap-first 'typed.clojure/SequentialColl)
    [:set]                   (wrap-first 'typed.clojure/Set)
    [:maybe]                 (wrap-first 'typed.clojure/Nilable)
    [:tuple]                 (fn [sch mode] (list 'quote (walk-children sch mode)))
    [:enum]                  (fn [sch _] (cons 'typed.clojure/U
                                               (map #(list 'typed.clojure/Val %) (m/children sch))))
    [:=]                     (fn [sch _] (list 'typed.clojure/Val (first (m/children sch))))
    [:or]                    (fn [sch mode] (union-of (walk-children sch mode)))
    [:and]                   walk-first
    [:multi]                 (fn [sch mode] (union-of (mapv #(-walk (nth % 2) mode) (m/children sch))))
    [:=>]                    fn-arity
    [:function]              (fn [sch mode]
                               (ifn-of (into [] (mapcat #(fn-arities % mode)) (m/children sch))))
    [:orn]                   (fn [sch mode] (cons 'typed.clojure/U (mapv #(orn-branch mode %) (m/children sch))))
    [:* :+ :repeat]          repeat-type
    [:ref :schema ::m/schema] (fn [sch mode] (-walk (m/deref sch) mode))}))

(defn- -dispatch
  "Type syntax for the resolved schema SCH: a scalar from `scalar-types`, a
   composite from `composite-emitters`, a deref for any other ref schema,
   else t/Any."
  [sch mode]
  (let [t (m/type sch)]
    (if-let [scalar (get scalar-types t)]
      scalar
      (if-let [emit (get composite-emitters t)]
        (emit sch mode)
        (if (m/-ref-schema? sch)
          (-walk (m/deref sch) mode)
          Any)))))

(defn- -walk
  [?schema mode]
  (-dispatch (reg/schema ?schema) mode))

(defn schema->type
  "Typed Clojure validator-type (as data) for `?schema` — a registry key like
   :hive/result, or an inline malli form. Named registry refs resolve through
   the hive registry."
  [?schema]
  (-walk ?schema :validator))

(defn schema->parser-type
  "Typed Clojure type (as data) of `(m/parse ?schema x)` results:
   `(t/U (t/Val :malli.core/invalid) <parsed-type>)`. :orn branches are tagged
   `'[(t/Val k) T]`; :* / :+ / :repeat become t/Vec."
  [?schema]
  (list 'typed.clojure/U
        (list 'typed.clojure/Val :malli.core/invalid)
        (-walk ?schema :parser)))

(defn op-fn-type
  "Typed Clojure fn-type for an op handler: `[ArgT :-> ResultT]` (a vector —
   the checker's fn-type syntax). `result-schema` defaults to :hive/result."
  ([arg-schema] (op-fn-type arg-schema :hive/result))
  ([arg-schema result-schema]
   [(schema->type arg-schema) :-> (schema->type result-schema)]))

(defn ann-form
  "`(t/ann sym FnType)` form annotating handler var `sym` as an op over
   `arg-schema` returning `result-schema` (default :hive/result)."
  ([sym arg-schema] (ann-form sym arg-schema :hive/result))
  ([sym arg-schema result-schema]
   (list 'typed.clojure/ann sym (op-fn-type arg-schema result-schema))))

(defn defalias-form
  "`(t/defalias Name Type)` form aliasing `alias-sym` to the type of `?schema`."
  [alias-sym ?schema]
  (list 'typed.clojure/defalias alias-sym (schema->type ?schema)))

(defn =>-form
  "`(m/=> sym Schema)` form registering `sym`'s function schema (arg -> result)
   in malli's global function-schema registry — the malli-native counterpart of
   `ann-form`, consumable by m/instrument and typedclojure's :=> checking rule."
  ([sym arg-schema] (=>-form sym arg-schema :hive/result))
  ([sym arg-schema result-schema]
   (list 'malli.core/=> sym [:=> arg-schema result-schema])))

(defn registered-types
  "{schema-key validator-type} for every schema currently in the hive registry."
  []
  (into {} (map (fn [k] [k (schema->type k)])) (keys (reg/registered))))

(defn contract-schema
  "The function schema `(m/=> qsym ..)` registered for the fully-qualified
   var symbol `qsym` (in malli's :clj function-schema registry), or nil when
   that var carries no m/=> contract."
  [qsym]
  (when (and (symbol? qsym) (namespace qsym))
    (get-in (m/function-schemas)
            [(symbol (namespace qsym)) (symbol (name qsym)) :schema])))

(defn contract-ann-form
  "`(t/ann qsym FnType)` with FnType projected from the m/=> contract already
   registered for `qsym`, so the Typed Clojure annotation and the malli
   contract cannot drift: one source, two rungs. Nil when `qsym` has no
   contract."
  [qsym]
  (when-let [sch (contract-schema qsym)]
    (list 'typed.clojure/ann qsym (schema->type sch))))

;; ---------------------------------------------------------------------------
;; Contracts
;; ---------------------------------------------------------------------------

(def TypeSyntax
  "Typed Clojure type syntax as data: a symbol, a list form, or a fn-type
   vector."
  [:or :symbol [:sequential :any] :keyword])

(def FnType
  "`[ArgT :-> ResultT]`."
  [:tuple TypeSyntax [:= :->] TypeSyntax])

;; The contract vectors below pin emitted forms with `[:= SYM]`, so SYM is
;; named. Held as constants rather than as literals: `m/=>` expands in code
;; position and re-resolves every symbol in the schema through
;; cljs.analyzer.api/resolve, so a literal 'typed.clojure/ann is resolved by
;; the ClojureScript analyzer and warns (typed.clojure has no ClojureScript
;; source on the classpath). A constant is analysed as a symbol, not a
;; qualified one, and the schema still holds the very same fully-qualified
;; symbol on both platforms. A reader conditional does NOT help: it names the
;; same namespace on either branch.
(def ^:private U-sym 'typed.clojure/U)
(def ^:private ann-sym 'typed.clojure/ann)
(def ^:private defalias-sym 'typed.clojure/defalias)

(m/=> schema->type [:=> [:cat reg/SchemaRef] TypeSyntax])
(m/=> schema->parser-type [:=> [:cat reg/SchemaRef] [:cat [:= U-sym] :any :any]])
(m/=> op-fn-type [:function
                  [:=> [:cat reg/SchemaRef] FnType]
                  [:=> [:cat reg/SchemaRef reg/SchemaRef] FnType]])
(m/=> ann-form [:function
                [:=> [:cat :symbol reg/SchemaRef] [:cat [:= ann-sym] :symbol FnType]]
                [:=> [:cat :symbol reg/SchemaRef reg/SchemaRef] [:cat [:= ann-sym] :symbol FnType]]])
(m/=> defalias-form [:=> [:cat :symbol reg/SchemaRef] [:cat [:= defalias-sym] :symbol TypeSyntax]])
;; The schemas are copied into the form unresolved: any value is accepted.
(m/=> =>-form [:function
               [:=> [:cat :symbol :any] [:cat [:= 'malli.core/=>] :symbol [:tuple [:= :=>] :any :any]]]
               [:=> [:cat :symbol :any :any] [:cat [:= 'malli.core/=>] :symbol [:tuple [:= :=>] :any :any]]]])
(m/=> registered-types [:=> [:cat] [:map-of :keyword TypeSyntax]])
(m/=> contract-schema [:=> [:cat :any] [:maybe [:fn {:error/message "a malli schema"} m/schema?]]])
(m/=> contract-ann-form [:=> [:cat :any] [:maybe [:cat [:= ann-sym] :qualified-symbol TypeSyntax]]])

;; The walk's private stages.

(def ^:private Mode
  "Which type a walk derives: of validated values, or of m/parse results."
  [:enum :validator :parser])

(def ^:private Schema
  "A resolved malli schema instance."
  [:fn {:error/message "a malli schema"} m/schema?])

(m/=> expand-keys [:=> [:cat [:map-of [:sequential :any] :any]] [:map-of :any :any]])
(m/=> -walk [:=> [:cat reg/SchemaRef Mode] TypeSyntax])
(m/=> -dispatch [:=> [:cat Schema Mode] TypeSyntax])
(m/=> walk-children [:=> [:cat Schema Mode] [:vector TypeSyntax]])
(m/=> walk-first [:=> [:cat Schema Mode] TypeSyntax])
(m/=> wrap-first [:=> [:cat :symbol] [:=> [:cat Schema Mode] TypeSyntax]])
(m/=> union-of [:=> [:cat [:sequential TypeSyntax]] TypeSyntax])
(m/=> orn-branch [:=> [:cat Mode [:tuple :any :any :any]] TypeSyntax])
(m/=> repeat-type [:=> [:cat Schema Mode] [:cat :symbol TypeSyntax]])
