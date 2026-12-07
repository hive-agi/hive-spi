(ns hive-spi.json-test
  "Golden rows for hive-spi.json: the exact bytes `encode` writes and the
   values `decode`, `decode-or-nil` and `decode-stream` answer.

   The JVM rows are the bytes clojure.data.json 2.5.2 wrote before the
   backend moved to jsonista (measured in report 20261207125754-03f2fd65):
   \"/\" escaped, non-ASCII and U+2028/2029 as lowercase \\uXXXX, keyword
   and symbol VALUES and map KEYS by name, a Character, NaN, an infinity and
   a nil key refused. The same file runs under babashka (cheshire), via
   `bb test:bb`; a row a host answers differently is written with a reader
   conditional and said in hive-spi.json's docstring. Never weaken a JVM row
   to make another host pass."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-spi.json :as json]))

;; SPDX-License-Identifier: MIT

(defn- invalid?
  "True when (F) throws ex-info carrying :json/error :json/invalid."
  [f]
  (try (f) false
       (catch #?(:clj Exception :cljs :default) e
         (= :json/invalid (:json/error (ex-data e))))))

(defn- throws?
  "True when (F) throws anything."
  [f]
  (try (f) false
       (catch #?(:clj Throwable :cljs :default) _ true)))

;; =============================================================================
;; encode
;; =============================================================================

(def encode-rows
  "[label input expected-bytes] with the default options."
  [[:slash-escaped        {:s "a/b"}                     "{\"s\":\"a\\/b\"}"]
   [:slash-in-key         {"a/b" 1}                      "{\"a\\/b\":1}"]
   [:non-ascii            "caf\u00e9 \u00fc \u20ac"      "\"caf\\u00e9 \\u00fc \\u20ac\""]
   [:astral-surrogates    "x\ud83d\ude00"                "\"x\\ud83d\\ude00\""]
   [:line-separators      "\u2028\u2029"                 "\"\\u2028\\u2029\""]
   [:controls             (str "a" (char 1) "b\tc\n\b\f\r\"\\" (char 31))
                          "\"a\\u0001b\\tc\\n\\b\\f\\r\\\"\\\\\\u001f\""]
   [:del-is-raw           (str "a" (char 127))           (str "\"a" (char 127) "\"")]
   [:keyword-value        :done                          "\"done\""]
   [:ns-keyword-value     :kg-edge/depends-on            "\"depends-on\""]
   [:ns-key-by-name       {:kg-edge/from "x"}            "{\"from\":\"x\"}"]
   [:symbol-values        ['sym 'ns/sym]                 "[\"sym\",\"sym\"]"]
   [:symbol-key           {'ns/sym 1}                    "{\"sym\":1}"]
   [:number-key           {42 3}                         "{\"42\":3}"]
   [:set-to-array         #{:x/y}                        "[\"y\"]"]
   [:list-to-array        '(1 2)                         "[1,2]"]
   [:nested               {:m {:op :kg.tx/replace-form :n 1}}
                          "{\"m\":{\"op\":\"replace-form\",\"n\":1}}"]
   [:nil                  nil                            "null"]
   [:nil-value            {:a nil}                       "{\"a\":null}"]
   [:booleans             [true false]                   "[true,false]"]
   [:empty                [{} [] ""]                     "[{},[],\"\"]"]
   [:array-map-order      (array-map :z 1 :a 2 :m 3)     "{\"z\":1,\"a\":2,\"m\":3}"]
   [:long                 9007199254740993               "9007199254740993"]
   [:double               0.1                            "0.1"]
   ;; data.json wrote two keys that name alike twice: a duplicate on the wire.
   [:duplicate-named-keys (array-map :kw 1 :ns/kw 2) "{\"kw\":1,\"kw\":2}"]])

#?(:clj
   (def jvm-encode-rows
     "Rows whose inputs exist on the JVM and in babashka only."
     [[:ratio      1/3                                "0.3333333333333333"]
      [:bigdec     [1.50M 1E+3M]                      "[1.50,1E+3]"]
      [:bigint     123456789012345678901234567890N    "123456789012345678901234567890"]
      [:double-1   1.0                                "1.0"]
      [:uuid       (java.util.UUID/fromString "8a1c3f0e-1111-2222-3333-944455556666")
                   "\"8a1c3f0e-1111-2222-3333-944455556666\""]
      [:instant    (java.time.Instant/parse "2026-12-07T12:00:00.123Z")
                   "\"2026-12-07T12:00:00.123Z\""]
      [:date       (java.util.Date. 0)                "\"1970-01-01T00:00:00Z\""]]))

(deftest encode-golden-bytes
  (doseq [[label input expected] (concat encode-rows #?(:clj jvm-encode-rows))]
    (is (= expected (json/encode input)) (str label))))

(deftest encode-iterates-the-map-order
  (testing "keys are written in the map's own iteration order, never sorted"
    (let [m (zipmap (map #(keyword (str "k" %)) (range 20)) (repeat 1))]
      (is (= (str "{" (str/join "," (map #(str "\"" (name %) "\":1") (keys m))) "}")
             (json/encode m))))))

(deftest encode-escape-slash-option
  (is (= "{\"s\":\"a/b\"}" (json/encode {:s "a/b"} {:escape-slash? false})))
  (is (= "{\"s\":\"a\\/b\"}" (json/encode {:s "a/b"} {:escape-slash? true})))
  (is (= "{\"s\":\"a\\/b\"}" (json/encode {:s "a/b"} nil)) "nil opts are the defaults")
  (is (= "\"caf\\u00e9/x\"" (json/encode "caf\u00e9/x" {:escape-slash? false}))
      "non-ASCII stays escaped when slashes are not"))

(deftest encode-refuses-what-json-cannot-hold
  (testing "every refusal throws, as clojure.data.json did"
    (doseq [[label input] [[:nan ##NaN]
                           [:inf ##Inf]
                           [:neg-inf ##-Inf]
                           [:nil-key {nil 1}]
                           #?@(:clj [[:character \a]
                                     [:character-in-map {:c \a}]])]]
      (is (throws? #(json/encode input)) (str label)))))

;; =============================================================================
;; decode
;; =============================================================================

(deftest decode-golden-values
  (testing "object keys become keywords by default"
    (is (= {:a 1 :ns/k [1 2.5 nil "a/b"] (keyword "x y") true}
           (json/decode "{\"a\":1,\"ns/k\":[1,2.5,null,\"a\\/b\"],\"x y\":true}"))))
  (testing ":key-fn identity keeps string keys"
    (is (= {"a" {"b" 1}} (json/decode "{\"a\":{\"b\":1}}" {:key-fn identity}))))
  (testing "any other :key-fn is applied to every object key, nested ones too"
    (is (= {:A {:B 1} :C [{:D 2}]}
           (json/decode "{\"a\":{\"b\":1},\"c\":[{\"d\":2}]}"
                        {:key-fn (comp keyword str/upper-case)}))))
  (testing "scalars and arrays at the top"
    (is (nil? (json/decode "null")))
    (is (= [] (json/decode "[]")))
    (is (= "s" (json/decode "\"s\"")))
    (is (= "caf\u00e9" (json/decode "\"caf\\u00e9\""))))
  (testing "numbers keep their value (the in-memory class is the host's)"
    (is (= 9007199254740993 (json/decode "9007199254740993")))
    (is (= 1.1 (json/decode "1.10")))
    #?(:clj (is (= 123456789012345678901234567890N
                   (json/decode "123456789012345678901234567890")))))
  (testing "a duplicate key: the last one wins"
    (is (= {:a 2} (json/decode "{\"a\":1,\"a\":2}"))))
  (testing "text after the first value is ignored"
    (is (= {} (json/decode "{} x")))))

(deftest decode-throws-json-invalid
  (doseq [[label input] [[:truncated "{\"a\":"]
                         [:not-json "{bad"]
                         [:nan-token "NaN"]
                         [:empty ""]
                         [:blank "  \n"]
                         [:nil nil]
                         [:not-a-string 42]]]
    (is (invalid? #(json/decode input)) (str label))))

(deftest decode-or-nil-is-total
  (doseq [input [nil "" "   " "{bad" "{\"a\":" 42 :kw]]
    (is (nil? (json/decode-or-nil input)) (pr-str input)))
  (is (= {:a 1} (json/decode-or-nil "{\"a\":1}")))
  (is (= {"a" 1} (json/decode-or-nil "{\"a\":1}" {:key-fn identity})))
  (is (false? (json/decode-or-nil "false")) "false is a value, not nothing"))

#?(:clj
   (deftest decode-stream-reads-the-first-value
     (let [rdr #(java.io.StringReader. %)]
       (is (= {:a 1} (json/decode-stream (rdr "{\"a\":1} {\"b\":2}"))))
       (is (= {"a" [1 "x/y"]} (json/decode-stream (rdr "{\"a\":[1,\"x\\/y\"]}")
                                                  {:key-fn identity})))
       (is (nil? (json/decode-stream (rdr ""))) "an empty reader answers nil")
       (is (nil? (json/decode-stream (rdr "  \n"))) "so does a blank one")
       (is (invalid? #(json/decode-stream (rdr "{\"a\":")))))))

(deftest round-trip
  (let [data {:id "x/1" :n 3 :tags ["a" "caf\u00e9"] :nested {:ok true :v nil}}]
    (is (= data (json/decode (json/encode data))))
    (is (= data (json/decode (json/encode data {:escape-slash? false}))))))
