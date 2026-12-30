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

;; =============================================================================
;; Review rows (PR 63, review 20261207140104-77d40db2). Every expected literal
;; is what clojure.data.json 2.5.2 wrote for that input, taken by running it
;; (dev/hive_spi/json_probe.clj), with the default zone America/Bahia where
;; the output depends on the zone.
;; =============================================================================

(defrecord Rec [a b])

#?(:clj
   (defn- in-zone
     "(F) with the JVM default time zone set to ZONE, then restored."
     [zone f]
     (let [before (java.util.TimeZone/getDefault)]
       (try (java.util.TimeZone/setDefault (java.util.TimeZone/getTimeZone ^String zone))
            (f)
            (finally (java.util.TimeZone/setDefault before))))))

#?(:clj
   (def review-rows
     "[label input bytes-with-slash-escaped bytes-with-slash-raw]."
     [[:date-millis      (java.util.Date. 1234)
       "\"1970-01-01T00:00:01.234Z\"" "\"1970-01-01T00:00:01.234Z\""]
      ;; The babashka native image cannot construct a java.sql.Timestamp
      ;; (MissingReflectionRegistrationError), so those two rows are JVM only.
      #?@(:bb []
          :clj [[:timestamp        (java.sql.Timestamp. 1234)
                 "\"1970-01-01T00:00:01.234Z\"" "\"1970-01-01T00:00:01.234Z\""]
                [:timestamp-nanos  (doto (java.sql.Timestamp. 1234) (.setNanos 234567891))
                 "\"1970-01-01T00:00:01.234567891Z\"" "\"1970-01-01T00:00:01.234567891Z\""]])
      [:instant-nanos    (java.time.Instant/parse "2026-12-07T12:00:00.123456789Z")
       "\"2026-12-07T12:00:00.123456789Z\"" "\"2026-12-07T12:00:00.123456789Z\""]
      [:float-0.1        (float 0.1)        "0.1"     "0.1"]
      [:float-max        (float 3.4e38)     "3.4E38"  "3.4E38"]
      [:float-1          (float 1)          "1.0"     "1.0"]
      [:array-list       (java.util.ArrayList. [1 :a/b "c/d"])
       "[1,\"b\",\"c\\/d\"]" "[1,\"b\",\"c/d\"]"]
      [:java-hash-map    (java.util.HashMap. {"k/x" :v/w})
       "{\"k\\/x\":\"w\"}" "{\"k/x\":\"w\"}"]
      [:object-array     (object-array [1 "a"])   "[1,\"a\"]" "[1,\"a\"]"]
      [:int-array        (int-array [1 2])        "[1,2]"     "[1,2]"]
      [:long-array       (long-array [1 2])       "[1,2]"     "[1,2]"]
      [:double-array     (double-array [1.5])     "[1.5]"     "[1.5]"]
      [:boolean-array    (boolean-array [true])   "[true]"    "[true]"]
      [:byte-array       (byte-array [1 2 3])     "[1,2,3]"   "[1,2,3]"]
      [:record           (->Rec 1 2)              "{\"a\":1,\"b\":2}" "{\"a\":1,\"b\":2}"]
      [:record-extra-key (assoc (->Rec 1 2) :c 3) "{\"a\":1,\"b\":2,\"c\":3}" "{\"a\":1,\"b\":2,\"c\":3}"]
      [:string-builder   (StringBuilder. "a/b")   "\"a\\/b\""  "\"a/b\""]
      [:char-key         {\a 1}                   "{\"a\":1}" "{\"a\":1}"]
      [:double-key       {1.5 1}                  "{\"1.5\":1}" "{\"1.5\":1}"]
      [:uuid-key         {(java.util.UUID/fromString "8a1c3f0e-1111-2222-3333-944455556666") 1}
       "{\"8a1c3f0e-1111-2222-3333-944455556666\":1}" "{\"8a1c3f0e-1111-2222-3333-944455556666\":1}"]]))

#?(:clj
   (deftest encode-review-rows
     (doseq [[label input slashed raw] review-rows]
       (is (= slashed (json/encode input)) (str label " escape-slash"))
       (is (= raw (json/encode input {:escape-slash? false})) (str label " raw slash")))))

#?(:clj
   (deftest encode-zone-dependent-rows
     (testing "java.sql.Date is its local date at the start of the day in the default zone"
       (in-zone "America/Bahia"
                #(is (= "\"1969-12-31T03:00:00Z\"" (json/encode (java.sql.Date. 0))))))
     (testing "a Date map KEY is its toString, as data.json's key-fn str writes it"
       ;; The wall clock is literal; the zone's short name is asked of the JDK,
       ;; because it differs between versions (BRT on 21, GMT-03:00 on 27).
       ;; Through java.time: babashka does not allow TimeZone/getDisplayName.
       (let [zone-name (.format (java.time.format.DateTimeFormatter/ofPattern "zzz" java.util.Locale/US)
                                (.atZone (java.time.Instant/ofEpochMilli 0)
                                         (java.time.ZoneId/of "America/Bahia")))]
         (in-zone "America/Bahia"
                  #(is (= (str "{\"Wed Dec 31 21:00:00 " zone-name " 1969\":1}")
                          (json/encode {(java.util.Date. 0) 1}))))))))

#?(:clj
   (defn- refusal
     "The ex-data of what (encode X) throws, or :no-throw."
     [x]
     (try (json/encode x) :no-throw
          (catch clojure.lang.ExceptionInfo e (ex-data e))
          (catch Throwable e {:other (class e)}))))

#?(:clj
   (def refused-rows
     "[label input class-name]: data.json 2.5.2 threw for each of these."
     [[:ex-info         (ex-info "boom" {:a 1})                     "clojure.lang.ExceptionInfo"]
      [:throwable       (Throwable. "x")                            "java.lang.Throwable"]
      [:atom            (atom 1)                                    "clojure.lang.Atom"]
      [:delay           (delay 1)                                   "clojure.lang.Delay"]
      ;; babashka's Vars are sci.lang.Var: refused alike, named by their class.
      [:var             #'clojure.core/str                          #?(:bb "sci.lang.Var" :clj "clojure.lang.Var")]
      [:class           String                                      "java.lang.Class"]
      [:local-date      (java.time.LocalDate/of 2026 12 7)          "java.time.LocalDate"]
      [:local-date-time (java.time.LocalDateTime/of 2026 12 7 12 0) "java.time.LocalDateTime"]
      [:zoned-date-time (java.time.ZonedDateTime/of 2026 12 7 12 0 0 0 java.time.ZoneOffset/UTC)
       "java.time.ZonedDateTime"]
      [:offset-date-time (java.time.OffsetDateTime/of 2026 12 7 12 0 0 0 java.time.ZoneOffset/UTC)
       "java.time.OffsetDateTime"]
      [:duration        (java.time.Duration/ofSeconds 90)           "java.time.Duration"]
      [:uri             (java.net.URI. "http://x/y")                "java.net.URI"]
      [:url             (java.net.URL. "http://x/y")                "java.net.URL"]
      [:file            (java.io.File. "/tmp/x")                    "java.io.File"]
      [:optional        (java.util.Optional/of 1)                   "java.util.Optional"]
      [:object          (Object.)                                   "java.lang.Object"]
      [:locale          java.util.Locale/ROOT                       "java.util.Locale"]
      [:character       \a                                          "java.lang.Character"]
      [:char-array      (char-array "ab")                           "java.lang.Character"]
      [:float-nan       Float/NaN                                   "java.lang.Float"]
      [:float-inf       Float/POSITIVE_INFINITY                     "java.lang.Float"]
      [:double-nan      ##NaN                                       "java.lang.Double"]
      [:double-neg-inf  ##-Inf                                      "java.lang.Double"]
      [:nested          {:ok 1 :detail {:e (ex-info "x" {})}}       "clojure.lang.ExceptionInfo"]]))

#?(:clj
   (deftest encode-refuses-what-data-json-refused
     (doseq [[label input cls] refused-rows]
       (let [d (refusal input)]
         (is (= :json/unencodable (:json/error d)) (str label " " (pr-str d)))
         (is (= cls (:json/class d)) (str label))))))

;; =============================================================================
;; DRY-JSON-2-NITS (review 20261207144507-3c62b1db). Literals from
;; dev/hive_spi/json_probe.clj, i.e. what clojure.data.json 2.5.2 wrote.
;; =============================================================================

#?(:clj
   (def empty-array-rows
     "[label input bytes-with-slash-escaped bytes-with-slash-raw]: data.json's
      write-generic wrote a Java array as (seq arr), so an EMPTY one is null.
      An empty java.util.Collection stays []."
     [[:empty-object-array    (object-array 0)                    "null"       "null"]
      [:empty-int-array       (int-array 0)                       "null"       "null"]
      [:empty-array-in-vector [(int-array 0)]                     "[null]"     "[null]"]
      [:empty-array-in-map    {:a (long-array 0)}                 "{\"a\":null}" "{\"a\":null}"]
      [:empty-array-in-array  (object-array [(object-array 0) 1]) "[null,1]"   "[null,1]"]
      [:empty-array-list      (java.util.ArrayList.)              "[]"         "[]"]]))

#?(:clj
   (deftest encode-empty-java-array-is-null
     (doseq [[label input slashed raw] empty-array-rows]
       (is (= slashed (json/encode input)) (str label " escape-slash"))
       (is (= raw (json/encode input {:escape-slash? false})) (str label " raw slash")))))

(defn- nest
  "N vectors nested around 1, the shape of the probe's depth rows."
  [n]
  (reduce (fn [x _] [x]) 1 (range n)))

(defn- brackets
  "What data.json 2.5.2 wrote for (nest N): the probe checks this text
   against data.json at every depth these rows use."
  [n]
  (str (apply str (repeat n "[")) "1" (apply str (repeat n "]"))))

#?(:clj
   (deftest encode-nesting-depth
     (testing "data.json wrote these depths; Jackson's default limit refused past 1000"
       (doseq [n [999 1000 1001 2000]]
         (is (= (brackets n) (json/encode (nest n))) (str "depth " n))))
     (testing "past the stated limit (2000): the documented ex-info, on the JVM and under bb"
       (let [d (try (json/encode (nest 2001)) :no-throw
                    (catch clojure.lang.ExceptionInfo e (ex-data e))
                    (catch Throwable e {:other (class e)}))]
         (is (= :json/unencodable (:json/error d)) (pr-str d))
         (is (= 2000 (:json/max-depth d)))))
     (testing "a map counts as a level too"
       (is (= :json/unencodable
              (try (json/encode (reduce (fn [x _] {:k x}) 1 (range 2001))) nil
                   (catch clojure.lang.ExceptionInfo e (:json/error (ex-data e)))))))))

#?(:bb nil
   :clj
   (deftest encode-sql-time-is-refused-with-ex-info
     ;; data.json threw UnsupportedOperationException (java.sql.Time has no
     ;; instant). babashka cannot construct a java.sql.Time, so JVM only.
     (let [d (try (json/encode (java.sql.Time. 0)) :no-throw
                  (catch clojure.lang.ExceptionInfo e (ex-data e))
                  (catch Throwable e {:other (class e)}))]
       (is (= :json/unencodable (:json/error d)) (pr-str d))
       (is (= "java.sql.Time" (:json/class d))))))

(deftest nil-key-refused-alike-on-every-host
  (let [d (try (json/encode {nil 1}) nil
               (catch #?(:clj clojure.lang.ExceptionInfo :cljs :default) e (ex-data e)))]
    (is (= :json/unencodable (:json/error d)))
    (is (= "nil" (:json/class d)))))

(deftest round-trip
  (let [data {:id "x/1" :n 3 :tags ["a" "caf\u00e9"] :nested {:ok true :v nil}}]
    (is (= data (json/decode (json/encode data))))
    (is (= data (json/decode (json/encode data {:escape-slash? false}))))))
