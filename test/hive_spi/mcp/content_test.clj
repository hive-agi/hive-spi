(ns hive-spi.mcp.content-test
  "MCP text-content wrappers. The golden pins the wire bytes of the
   hive-carto handlers.common/to-json behaviour this namespace takes over:
   namespaced keyword and symbol VALUES keep their namespace, map KEYS are
   named by data.json, a top-level :notice is encoded first."
  (:require [clojure.data.json :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-spi.mcp.content :as c]
            [hive-test.golden :refer [deftest-golden]]))

;; SPDX-License-Identifier: MIT

(defn- body [item] (json/read-str (:text item) :key-fn keyword))

(deftest-golden carto-wire-bytes
  "test/golden/hive_spi/mcp/content.edn"
  {:ns-keyword-value    (c/to-json {:relation :kg-edge/depends-on})
   :plain-keyword-value (c/to-json {:status :done})
   :mixed-vector        (c/to-json {:rels [:a :b/c]})
   :ns-key-is-named     (c/to-json {:kg-edge/from "x"})
   :ns-symbol-value     (c/to-json {:sym 'ns/sym})
   :set-becomes-array   (c/to-json {:s #{:x/y}})
   :nested-map          (c/to-json {:m {:op :kg.tx/replace-form :n 1}})
   :notice-first        (c/to-json {:a 1 :notice "n"})
   :error-1             (:text (c/error-result :carto/refused))
   :error-detail        (:text (c/error-result :missing-cluster-deps
                                               {:missing ["acme.util/total-weight"]}))
   :name-only           (c/to-json {:relation :kg-edge/depends-on} {:faithful? false})
   :no-escape-slash     (c/to-json {:relation :kg-edge/depends-on} {:escape-slash? false})})

(deftest faithful-value-recurses-and-leaves-keys
  (is (= "kg-edge/depends-on" (c/faithful-json-value :kg-edge/depends-on)))
  (is (= :done (c/faithful-json-value :done)) "unqualified keyword left as-is")
  (is (= 'bare (c/faithful-json-value 'bare)) "unqualified symbol left as-is")
  (is (= "ns/sym" (c/faithful-json-value 'ns/sym)))
  (is (= {:rels [:a "b/c"]} (c/faithful-json-value {:rels [:a :b/c]})))
  (is (= {:kg-edge/from "x"} (c/faithful-json-value {:kg-edge/from "x"}))
      "a namespaced KEY is untouched")
  (is (= ["a/b"] (c/faithful-json-value '(:a/b))) "a seq becomes a vector")
  (is (nil? (c/faithful-json-value nil))))

(deftest text-result-shape
  (testing "a string passes through unencoded"
    (is (= {:type "text" :text "plain"} (c/text-result "plain"))))
  (testing "anything else is faithful JSON"
    (is (= {:type "text" :text "{\"r\":\"a\\/b\"}"} (c/text-result {:r :a/b})))))

(deftest json-result-always-encodes
  (is (= {:type "text" :text "\"plain\""} (c/json-result "plain")))
  (is (= {:type "text" :text "{\"r\":\"b\"}"} (c/json-result {:r :a/b} {:faithful? false}))))

(deftest error-result-detail
  (testing "1-arity"
    (is (= {:error "boom"} (body (c/error-result "boom"))))
    (is (not (contains? (c/error-result "boom") :isError))
        "no isError unless asked: the carto and hive-knowledge copies send none"))
  (testing "2-arity merges the detail; :error wins"
    (is (= {:error "real" :hint "h"} (body (c/error-result "real" {:error "shadow" :hint "h"})))))
  (testing "a non-map detail degrades to the bare error"
    (doseq [d [nil "str" 42 [:a]]]
      (is (= {:error "boom"} (body (c/error-result "boom" d))) (pr-str d))))
  (testing "3-arity opts: isError on the content item, name-only values"
    (let [item (c/error-result :a/b {:k :x/y} {:is-error? true :faithful? false})]
      (is (true? (:isError item)))
      (is (= {:error "b" :k "y"} (body item))))))

(deftest non-json-values-throw
  (is (thrown? Exception (c/to-json {:c \a}))
      "like every copy it replaces: data.json refuses a Character"))
