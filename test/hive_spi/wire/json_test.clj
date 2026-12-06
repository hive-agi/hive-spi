(ns hive-spi.wire.json-test
  "from-json answers the data or nil, keyword keys by default, as the
   hive-knowledge, hive-cloak and hive-git copies do; to-json is the
   hive-spi.mcp.content encoder."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-spi.mcp.content :as content]
            [hive-spi.wire.json :as wj]))

;; SPDX-License-Identifier: MIT

(deftest from-json-reads-with-keyword-keys
  (is (= {:a 1 :b [true nil "x"]} (wj/from-json "{\"a\":1,\"b\":[true,null,\"x\"]}")))
  (is (= [1 2] (wj/from-json " [1, 2] ")))
  (is (= "s" (wj/from-json "\"s\""))))

(deftest from-json-key-fn
  (is (= {"a" 1} (wj/from-json "{\"a\":1}" {:key-fn identity}))))

(deftest from-json-answers-nil-for-nothing-usable
  (doseq [x [nil "" "  " "{\"a\":" "not json" "{a:1}" 42 {:a 1}]]
    (is (nil? (wj/from-json x)) (pr-str x))))

(deftest to-json-is-the-content-encoder
  (doseq [[d o] [[{:relation :kg-edge/depends-on} nil]
                 [{:relation :kg-edge/depends-on} {:faithful? false}]
                 [{:p "a/b"} {:escape-slash? false}]]]
    (is (= (content/to-json d o) (wj/to-json d o)))))

(deftest round-trip
  (testing "plain data survives to-json then from-json"
    (let [d {:a 1 :b ["x" true nil] :c {:d 2.5}}]
      (is (= d (wj/from-json (wj/to-json d)))))))

(hst/deftrifecta-from-schema from-json-reads-what-to-json-wrote
  hive-spi.wire.json/from-json
  {:in  [:cat [:string {:gen/schema [:map-of :keyword [:or :int :string :boolean]]
                        :gen/fmap   wj/to-json}]]
   :out [:map-of :keyword [:or :int :string :boolean]]
   :mutation false
   :rel (fn [[_] out] (= out (wj/from-json (wj/to-json out))))})
