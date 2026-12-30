(ns hive-shape.lang.unify-test
  "Unification over plain data, and the rewrite built on it."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-shape.lang.unify :as u]))

(deftest holes-bind-once-and-must-agree
  (is (= {:x 1} (u/unify '?x 1)))
  (is (= {:x 1} (u/unify '[?x ?x] [1 1])))
  (is (nil? (u/unify '[?x ?x] [1 2])) "a hole that recurs must bind the same value")
  (is (= {} (u/unify '_ :anything)))
  (is (= {} (u/unify 7 7)))
  (is (nil? (u/unify 7 8))))

(deftest a-map-pattern-is-a-subset
  (let [node {:go/kind :go/binary :op "==" :left {:go/kind :go/ident :name "x"}
              :right {:go/kind :go/lit :value ""} :break? true}]
    (is (= {:l {:go/kind :go/ident :name "x"}}
           (u/unify '{:go/kind :go/binary :op "==" :left ?l :right {:go/kind :go/lit :value ""}} node))
        "the node's layout slot :break? does not get in the way")
    (is (nil? (u/unify '{:go/kind :go/binary :op "!="} node)))
    (is (nil? (u/unify '{:go/kind :go/binary :missing ?m} node)) "a key the data lacks refuses")))

(deftest vectors-match-element-wise-with-an-optional-tail
  (is (= {:a 1 :b 2} (u/unify '[?a ?b] [1 2])))
  (is (nil? (u/unify '[?a ?b] [1 2 3])) "no tail hole, so the lengths must agree")
  (is (= {:a 1 :rest [2 3]} (u/unify '[?a ?&rest] [1 2 3])))
  (is (= {:a 1 :rest []} (u/unify '[?a ?&rest] [1])))
  (is (nil? (u/unify '[?a ?&rest] []))))

(deftest substitute-fills-holes-and-splices-tails
  (is (= [1 [2 3] :k] (u/substitute '[?a ?rest :k] {:a 1 :rest [2 3]})))
  (is (= [1 2 3 :k] (u/substitute '[?a ?&rest :k] {:a 1 :rest [2 3]})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unbound hole \?z"
                        (u/substitute '{:v ?z} {}))))

(deftest rewrite-is-one-bottom-up-pass
  (let [rule '[{:go/kind :go/binary :op "==" :left ?x :right {:go/kind :go/lit :value ""}}
               {:go/kind :go/binary :op "=="
                :left {:go/kind :go/call :fn {:go/kind :go/ident :name "len"} :args [?x]}
                :right {:go/kind :go/lit :value 0}}]
        node {:go/kind :go/if
              :cond {:go/kind :go/binary :op "==" :left {:go/kind :go/ident :name "s"}
                     :right {:go/kind :go/lit :value ""}}
              :then [{:go/kind :go/return
                      :values [{:go/kind :go/binary :op "==" :left {:go/kind :go/ident :name "t"}
                                :right {:go/kind :go/lit :value ""}}]}]}
        {:keys [data hits]} (u/rewrite [rule] node)]
    (is (= 2 hits) "both the condition and the nested return value matched")
    (is (= {:go/kind :go/call :fn {:go/kind :go/ident :name "len"} :args [{:go/kind :go/ident :name "s"}]}
           (get-in data [:cond :left])))
    (is (= 0 (get-in data [:then 0 :values 0 :right :value])))
    (testing "an unmatched tree is returned unchanged with zero hits"
      (is (= {:data {:a 1} :hits 0} (u/rewrite [rule] {:a 1}))))
    (testing "a template that matches its own pattern does not diverge"
      (is (= {:data 2 :hits 1} (u/rewrite '[[?n ?n]] 2))))))

(deftest holes-are-enumerable
  (is (= #{:x :rest} (u/holes '{:a ?x :b [1 ?&rest]}))))
