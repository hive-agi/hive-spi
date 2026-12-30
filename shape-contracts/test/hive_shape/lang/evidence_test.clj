(ns hive-shape.lang.evidence-test
  "The kernel judgement, and the facade over a tier.

   The judgement is held to its vocabulary with plain data. The facade is
   held to its contract through a STUB tier whose entries are symbols in
   this namespace, injected by binding `ev/*resolve*` rather than by
   redefining anything: the seam the facade publishes is the seam the test
   uses."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape.lang.evidence :as ev]
            [hive-shape.lang.evidence.kernel :as kernel]
            [hive-shape.lang.reference :as ref]
            [hive-shape.lang.schema :as ls]))

;; =============================================================================
;; The kernel fragment
;; =============================================================================

(deftest kernel-types
  (testing "scalars and their containers are carried"
    (doseq [s [:int :boolean :string :double 'nat-int? 'int? 'boolean?
               [:vector :int] [:maybe :boolean] [:tuple :int :string]
               [:int {:min 0}] [:int {:min 0 :max 9}] [:vector [:maybe :int]]]]
      (is (kernel/kernel-schema? s) (pr-str s))))
  (testing "opaque and structural schemas are not"
    (doseq [s [:keyword :any :nat-int [:map [:a :int]] [:fn any?] [:vector] [:tuple]
               [:or :int :string] "int" nil]]
      (is (not (kernel/kernel-schema? s)) (pr-str s)))))

(deftest contract-slots-read-a-single-arity-function-schema
  (is (= [:int :int :int] (kernel/contract-slots [:=> [:cat :int :int] :int])))
  (is (= [:boolean] (kernel/contract-slots [:=> [:cat] :boolean])))
  (is (nil? (kernel/contract-slots [:function [:=> [:cat] :int]])))
  (is (nil? (kernel/contract-slots [:map])))
  (is (nil? (kernel/contract-slots nil))))

(deftest normalise-swaps-only-the-reversed-comparisons
  (is (= '(< b a) (kernel/normalise '(> a b))))
  (is (= '(<= b a) (kernel/normalise '(>= a b))))
  (is (= '(if (< 0 n) (* n (f (- n 1))) 1)
         (kernel/normalise '(if (> n 0) (* n (f (- n 1))) 1))))
  (is (= '(!= a b) (kernel/normalise '(!= a b)))
      "a head outside the fragment is left for the judgement to name"))

(def ^:private lowering
  {:name 'f :params '[n m] :body nil})

(defn- reasons [body]
  (mapv :reason (kernel/body-problems (kernel/normalise body) lowering)))

(deftest body-judgement
  (testing "inside the fragment"
    (doseq [b ['(+ n m) '(if (< n m) n m) '(f (- n 1) m) 'n 0 true
               '(quot (* n 2) (rem m 3))]]
      (is (= [] (reasons b)) (pr-str b))))
  (testing "each way out is named"
    (is (= [:free-symbol] (reasons '(+ n k))))
    (is (= [:unsupported-head] (reasons '(g n))))
    (is (= [:self-call-arity] (reasons '(f n))))
    (is (= [:inequality] (reasons '(!= n m))))
    (is (= [:negation] (reasons '(not true))))
    (is (= [:malformed-if] (reasons '(if n m))))
    (is (= [:malformed-operator] (reasons '(+ n))))
    (is (= [:non-nat-literal] (reasons -1)))
    (is (= [:non-nat-literal] (reasons 1.5)))
    (is (= [:unsupported-form] (reasons '[n]))))
  (testing "problems accumulate rather than short-circuit"
    (is (= [:free-symbol :free-symbol] (reasons '(+ p q))))))

(deftest judge-composes-contract-and-lowering
  (let [c {:schema [:=> [:cat :int :int] :int] :unmapped [] :arity 2}
        l {:name 'f :params '[n m] :body '(+ n m)}]
    (is (= {:provable? true :reasons [] :details []} (kernel/judge c l)))
    (is (= [:no-contract] (:reasons (kernel/judge nil l))))
    (is (= [:no-lowering] (:reasons (kernel/judge c nil))))
    (is (= [:unmapped-type :non-kernel-type]
           (:reasons (kernel/judge {:schema [:=> [:cat :any :int] :int] :unmapped ["Foo"] :arity 2} l))))
    (is (= [:not-a-function-schema]
           (:reasons (kernel/judge {:schema [:map] :unmapped [] :arity 0} l))))
    (is (= [:arity-mismatch]
           (:reasons (kernel/judge c {:name 'f :params '[n] :body 'n}))))
    (is (= [:no-return]
           (:reasons (kernel/judge c {:error :no-return}))))))

;; =============================================================================
;; The facade, over a stub tier
;; =============================================================================

(defn stub-contract [_decl] {:schema [:=> [:cat :int] :int] :unmapped [] :arity 1})
(defn stub-lower [_decl] {:name 'twice :params '[n] :body '(* n 2)})
(defn leaky-lower [_decl] {:name 'twice :params '[n] :body '(* n k)})
(defn throwing-contract [_decl] (throw (ex-info "boom" {})))

(def ^:private stub
  (assoc ref/descriptor :evidence {:contract 'hive-shape.lang.evidence-test/stub-contract
                                   :lower    'hive-shape.lang.evidence-test/stub-lower}))

(deftest the-stub-tier-is-still-a-langtier
  (is (ls/valid-tier? stub)))

(deftest facade-over-a-provable-stub
  (let [a (ev/lift stub ::any)]
    (is (ev/provable? stub ::any))
    (is (ls/valid-lift-answer? a))
    (is (= '[(malli.core/=> twice [:=> [:cat :int] :int])
             (ansatz.core/defn twice [n] (* n 2))]
           (:forms a)))))

(deftest facade-refuses-with-a-reason
  (testing "a leaked symbol"
    (let [leaky (assoc-in stub [:evidence :lower] 'hive-shape.lang.evidence-test/leaky-lower)
          p (ev/provable leaky ::any)]
      (is (not (:provable? p)))
      (is (= [:free-symbol] (:reasons p)))
      (is (= :not-provable (:error (ev/lift leaky ::any))))))
  (testing "a tier without :evidence"
    (let [p (ev/provable (dissoc stub :evidence) ::any)]
      (is (= [:no-evidence-entry] (:reasons p)))
      (is (not (ev/supports? (dissoc stub :evidence))))))
  (testing "an entry that throws is a value, not an exception"
    (let [t (assoc-in stub [:evidence :contract] 'hive-shape.lang.evidence-test/throwing-contract)]
      (is (= [:contract-threw] (:reasons (ev/provable t ::any))))))
  (testing "an entry that does not resolve is named"
    (let [t (assoc-in stub [:evidence :contract] 'no.such.ns/contract)]
      (is (= [:contract-does-not-resolve] (:reasons (ev/provable t ::any)))))))

(deftest the-resolver-is-a-seam-read-per-call
  (binding [ev/*resolve* {'hive-shape.lang.evidence-test/stub-contract
                          (fn [_] {:schema [:=> [:cat :boolean] :boolean] :unmapped [] :arity 1})
                          'hive-shape.lang.evidence-test/stub-lower
                          (fn [_] {:name 'id :params '[b] :body 'b})}]
    (is (= '[(malli.core/=> id [:=> [:cat :boolean] :boolean])
             (ansatz.core/defn id [b] b)]
           (:forms (ev/lift stub ::any))))))

;; =============================================================================
;; The reference tier, end to end
;; =============================================================================

(deftest the-reference-tier-proves-its-sample
  (let [{:keys [provable-decl unprovable-decl]} ref/fixture
        nat [:int {:min 0}]]
    (is (= {:schema [:=> [:cat nat nat] nat] :unmapped [] :arity 2}
           (ref/contract provable-decl)))
    (is (= {:name 'add :params '[a b] :body '(+ a b)} (ref/lower provable-decl)))
    (is (ev/provable? ref/descriptor provable-decl))
    (is (nil? (ref/contract unprovable-decl)))
    (is (= {:error :no-signature} (ref/lower unprovable-decl)))
    (is (= [:no-contract :no-signature] (:reasons (ev/provable ref/descriptor unprovable-decl))))))

(deftest the-reference-tier-names-an-unmapped-type
  (let [d {:doc [] :name "len" :body ["sig s:list -> nat" "ret s"]}]
    (is (= {:schema [:=> [:cat :any] [:int {:min 0}]] :unmapped ["list"] :arity 1}
           (ref/contract d)))
    (is (= [:unmapped-type :non-kernel-type] (:reasons (ev/provable ref/descriptor d))))))
