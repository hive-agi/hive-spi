(ns hive-spi.wire.edn-test
  "EDN params cross a JSON wire as source text. The decoder is total (never
   throws, never evals) and the published schema is always a string."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-spi.wire.edn :as wire]
            [hive-test.golden :refer [deftest-golden]]
            [malli.core :as m]
            [clojure.edn]
            [clojure.string]))

;; SPDX-License-Identifier: MIT

(def ^:private EdnText
  "EDN source text built from a generated EDN value, so the decoder reaches
   its reading branch, not only its unreadable one."
  [:string {:gen/schema [:or [:vector :int] [:map-of :keyword :string] [:set :keyword]]
            :gen/fmap   pr-str}])

(hst/deftrifecta-from-schema read-edn-param-round-trips-printed-edn
  hive-spi.wire.edn/read-edn-param
  {:in  [:cat EdnText]
   :out wire/ParamResult
   :rel (fn [[text] out] (= {:ok (clojure.edn/read-string text)} out))})

(hst/deftrifecta-from-schema wire-json-schema-is-always-a-string
  hive-spi.wire.edn/wire-json-schema
  {:in  [:cat [:map [:description {:optional true} [:string {:min 1}]]
               [:example {:optional true} [:vector :int]]]]
   :out wire/WireJsonSchema
   :rel (fn [[opts] out]
          (and (= "string" (:type out))
               (or (nil? (:example opts))
                   (clojure.string/ends-with? (:description out)
                                              (pr-str (:example opts))))))})

(deftest edn-param-validates-both-forms
  (let [s (wire/edn-param {:description "rule"})]
    (is (m/validate s "{:a 1}"))
    (is (m/validate s {:a 1}))
    (is (m/validate s nil))
    (is (not (m/validate s 42)))))

(deftest-golden decoding-every-branch
  "test/golden/hive_spi/wire/edn.edn"
  (mapv (fn [x] (let [r (wire/read-edn-param x)]
                  (cond-> r (:got r) (update :got str))))
        ["{:a 1}" "[1 2 3]" "" "{:a" "#foo 1" "#=(+ 1 2)" nil [1 2] 42 :kw]))

;; -----------------------------------------------------------------------------
;; read-edn-string: value or nil, unknown tags kept
;; -----------------------------------------------------------------------------

(deftest read-edn-string-reads-a-value
  (is (= {:a 1} (wire/read-edn-string "{:a 1}")))
  (is (= [1 2 3] (wire/read-edn-string " [1 2 3] ")))
  (is (= :kw (wire/read-edn-string ":kw")))
  (is (false? (wire/read-edn-string "false")) "a falsey VALUE is still answered"))

(deftest read-edn-string-answers-nil-for-nothing-usable
  (doseq [x [nil "" "   " "{:a" ")" 42 {:a 1} :kw]]
    (is (nil? (wire/read-edn-string x)) (pr-str x))))

(deftest read-edn-string-never-evals
  (is (nil? (wire/read-edn-string "#=(+ 1 2)"))))

(deftest read-edn-string-keeps-unknown-tags
  (let [v (wire/read-edn-string "{:at #inst-ish \"x\" :n 1}")]
    (is (= 1 (:n v)))
    (is (tagged-literal? (:at v)))
    (is (= 'inst-ish (:tag (:at v)))))
  (testing "built-in tags still read"
    (is (inst? (wire/read-edn-string "#inst \"2026-01-01\"")))
    (is (uuid? (wire/read-edn-string "#uuid \"00000000-0000-0000-0000-000000000000\"")))))

(deftest read-edn-string-options
  (testing ":readers adds a tag reader"
    (is (= 2 (wire/read-edn-string "#inc 1" {:readers {'inc inc}}))))
  (testing ":default nil refuses an unknown tag, which reads as nil"
    (is (nil? (wire/read-edn-string "#foo 1" {:default nil})))))

(hst/deftrifecta-from-schema read-edn-string-round-trips-printed-edn
  hive-spi.wire.edn/read-edn-string
  {:in  [:cat EdnText]
   :out [:or [:vector :int] [:map-of :keyword :string] [:set :keyword]]
   ;; the registered contract answers :any (any EDN value), so it has no
   ;; schema-derived mutant; the relation pins the value instead.
   :mutation false
   :rel (fn [[text] out] (= (clojure.edn/read-string text) out))})
