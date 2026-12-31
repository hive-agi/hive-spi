(ns hive-shape.lang.unify
  "Pattern unification and substitution over plain data: the language-neutral
   half of a structural rewrite on a foreign tier's form data.

   A PATTERN is data with holes. `?x` binds whatever stands there and must
   bind the same value everywhere it recurs; `_` matches anything and binds
   nothing; a map pattern matches a map that has EVERY key it names (extra
   keys in the data are fine, so a node's layout slots never get in the way);
   a vector pattern matches a vector element-wise, and `?&rest` as its last
   element captures the remaining elements as a vector; anything else must be
   equal.

   A TEMPLATE is data with the same holes, and `substitute` fills them. A
   hole the bindings do not hold is an error, never silently left in.

   `rewrite` walks data bottom-up and, at every node, applies the first rule
   whose pattern unifies. One pass: a template that itself matches a pattern
   is not rewritten again, which is what keeps `a -> f(a)` from diverging.

   Pure throughout. A tier's `:pattern` entry answers the holes (`PatternAnswer`
   in `hive-shape.lang.schema`); a consumer runs `rewrite` over each
   declaration's form data and renders back what changed."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [malli.core :as m]))

;; =============================================================================
;; Holes
;; =============================================================================

(defn hole?
  "A capturing hole: `?name`."
  [x]
  (and (symbol? x) (nil? (namespace x))
       (let [n (name x)] (and (> (count n) 1) (= \? (first n)) (not= \& (second n))))))

(defn rest-hole?
  "A tail-capturing hole: `?&name`, legal only as a vector's last element."
  [x]
  (and (symbol? x) (nil? (namespace x)) (str/starts-with? (name x) "?&") (> (count (name x)) 2)))

(defn blank?
  "The anonymous hole `_`."
  [x]
  (= '_ x))

(defn- hole-key [x] (keyword (subs (name x) (if (rest-hole? x) 2 1))))

;; =============================================================================
;; Unify
;; =============================================================================

(declare unify)

(defn- unify-vector
  [pattern data bindings]
  (let [n (count pattern)
        tail (when (pos? n) (peek pattern))]
    (if (rest-hole? tail)
      (let [fixed (subvec pattern 0 (dec n))]
        (when (>= (count data) (count fixed))
          (when-let [b (reduce (fn [b [p d]] (or (unify p d b) (reduced nil)))
                               bindings
                               (map vector fixed data))]
            (let [k (hole-key tail) v (vec (drop (count fixed) data))]
              (cond
                (not (contains? b k)) (assoc b k v)
                (= (get b k) v)       b
                :else                 nil)))))
      (when (= n (count data))
        (reduce (fn [b [p d]] (or (unify p d b) (reduced nil)))
                bindings
                (map vector pattern data))))))

(defn unify
  "`pattern` against `data` under `bindings` -> bindings, or nil when they do
   not unify. Pure."
  ([pattern data] (unify pattern data {}))
  ([pattern data bindings]
   (cond
     (blank? pattern) bindings

     (hole? pattern)
     (let [k (hole-key pattern)]
       (cond
         (not (contains? bindings k)) (assoc bindings k data)
         (= (get bindings k) data)    bindings
         :else                        nil))

     (map? pattern)
     (when (map? data)
       (reduce (fn [b [k p]]
                 (if (contains? data k)
                   (or (unify p (get data k) b) (reduced nil))
                   (reduced nil)))
               bindings
               pattern))

     (vector? pattern)
     (when (vector? data) (unify-vector pattern data bindings))

     :else
     (when (= pattern data) bindings))))

;; =============================================================================
;; Substitute
;; =============================================================================

(defn holes
  "Every hole a pattern or template names, as binding keys. Pure."
  [x]
  (let [acc (atom #{})]
    (walk/postwalk (fn [f] (when (or (hole? f) (rest-hole? f)) (swap! acc conj (hole-key f))) f) x)
    @acc))

(defn substitute
  "Fill `template`'s holes from `bindings`. A `?&rest` hole inside a vector
   splices its elements in place. Throws ex-info `::unbound` naming the
   hole when the bindings do not hold it: a template with a hole nobody
   bound is a program error, not a value."
  [template bindings]
  (walk/postwalk
   (fn [f]
     (cond
       (hole? f)
       (if (contains? bindings (hole-key f))
         (get bindings (hole-key f))
         (throw (ex-info (str "unbound hole " f) {:type ::unbound :hole f})))

       (and (vector? f) (some rest-hole? f))
       (into [] (mapcat (fn [e]
                          (if (rest-hole? e)
                            (if (contains? bindings (hole-key e))
                              (get bindings (hole-key e))
                              (throw (ex-info (str "unbound hole " e) {:type ::unbound :hole e})))
                            [e])))
             f)

       :else f))
   template))

;; =============================================================================
;; Rewrite
;; =============================================================================

(defn rewrite
  "Apply `rules`, a sequence of `[pattern template]`, everywhere in `data`,
   bottom-up, first rule to unify wins at each node. Answers
   `{:data data' :hits n}`. Pure."
  [rules data]
  (let [hits (atom 0)
        out  (walk/postwalk
              (fn [node]
                (or (some (fn [[pattern template]]
                            (when-let [b (unify pattern node)]
                              (swap! hits inc)
                              (substitute template b)))
                          rules)
                    node))
              data)]
    {:data out :hits @hits}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Bindings
  "Hole name -> the value it bound."
  [:map-of :keyword :any])

(def Rule
  "`[pattern template]`."
  [:tuple :any :any])

(m/=> hole? [:=> [:cat :any] :boolean])
(m/=> rest-hole? [:=> [:cat :any] :boolean])
(m/=> blank? [:=> [:cat :any] :boolean])
(m/=> unify [:function
             [:=> [:cat :any :any] [:maybe Bindings]]
             [:=> [:cat :any :any Bindings] [:maybe Bindings]]])
(m/=> holes [:=> [:cat :any] [:set :keyword]])
(m/=> substitute [:=> [:cat :any Bindings] :any])
(m/=> rewrite [:=> [:cat [:sequential Rule] :any]
               [:map [:data :any] [:hits :int]]])
