(ns hive-spi.tool.conformance-test
  "Observations of tools against the contract: a valid presentation, a
   declaration with malformed keys, a structured result that conforms, one
   that does not, and one for a command that declares no contract."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-spi.tool.conformance :as conf]
            [hive-spi.tool.contract :as contract]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]))

;; SPDX-License-Identifier: MIT

(defn- with-registrations [f]
  (defmethod contract/tool-presentation "conformance-test/fs" [_]
    {:title "Filesystem" :annotations {:destructiveHint true}})
  (defmethod contract/result-contract ["conformance-test/fs" "stat"] [_ _]
    [:map [:path :string] [:size :int]])
  (defmethod contract/result-contract ["conformance-test/fs" "broken"] [_ _]
    [:vector :string])
  (try (f)
       (finally
         (remove-method contract/tool-presentation "conformance-test/fs")
         (remove-method contract/result-contract ["conformance-test/fs" "stat"])
         (remove-method contract/result-contract ["conformance-test/fs" "broken"]))))

(use-fixtures :each with-registrations)

(def ^:private fs {:name "conformance-test/fs" :description "d"})

(deftest-golden tool-observations
  "test/golden/hive_spi/tool/conformance.edn"
  (let [obs (conf/observations
             [{:tool fs}
              {:tool (assoc fs :annotations {:readOnlyHint "yes"})}
              {:tool fs :command "stat" :result {:path "/a" :size 3}}
              {:tool fs :command "stat" :result {:path "/a"}}
              {:tool fs :command "rm" :result {:ok true}}
              {:tool fs :command "rm"}
              {:tool fs :command "broken" :result ["x"]}])]
    {:obs (mapv #(dissoc % :tool) obs)
     :conformant? [(conf/conformant? obs)
                   (conf/conformant? (take 3 obs))
                   (conf/conformant? (take 4 obs))
                   (conf/conformant? [])]}))

(deftest observations-are-well-formed
  (doseq [o (conf/observations [{:tool fs :command "stat" :result {:path "/a" :size 1}}
                                {:tool {:name "conformance-test/none"}}])]
    (is (m/validate conf/PresentationObservation o) (pr-str o))))

(deftest a-result-is-owed-only-where-a-contract-is-declared
  (testing "no structured value conforms whatever the command"
    (is (:conforms? (conf/observe-result "conformance-test/fs" "rm" nil))))
  (testing "a structured value for an undeclared command does not"
    (is (false? (:conforms? (conf/observe-result "conformance-test/fs" "rm" {:a 1})))))
  (testing "a contract whose root is not an object is reported"
    (is (false? (:valid-contract? (conf/observe-result "conformance-test/fs" "broken" ["x"]))))))
