(ns hive-spi.json
  "JSON text to and from Clojure data: the one home for the encode / decode
   helpers the fleet copies (census 20261207112348-347e2ed1). The backend is
   the host's library, chosen by reader conditional:
     JVM            Jackson (through jsonista): encode walks the data into
                    a jackson-core JsonGenerator from one of two factories
                    built once at load (escape-slash on / off); decode is
                    a jsonista mapper
     babashka       cheshire, built into babashka
     ClojureScript  js/JSON

   What is written, and what is refused, is ONE table on every host: the
   types clojure.data.json 2.5.2 extends its writer to (`scalar-kind`,
   `java-map?`, `array-like?`). Any other class throws ex-info
   {:json/error :json/unencodable :json/class <class name>}: an exception,
   an atom, a delay, a Var, a Class, java.time values other than Instant, a
   URI, a URL, a File, an Optional, a bean. No library serializer (Jackson's
   bean serializer, its JavaTimeModule, cheshire's encoders) is reached.

   The wire is the one clojure.data.json 2.5.2 wrote before (measured in
   report 20261207125754-03f2fd65, pinned by hive-spi.json-test):
   - \"/\" is escaped as \"\\/\" unless :escape-slash? false.
   - every character above U+007F, U+2028 and U+2029 included, is a
     lowercase \\uXXXX escape (an astral character is two surrogate escapes);
     control characters are \\b \\f \\n \\r \\t or a lowercase \\u00XX.
   - keyword and symbol VALUES and map KEYS are written by NAME, the
     namespace dropped (hive-spi.mcp.content/faithful-json-value keeps it
     for values by turning them into strings first). Two keys that name
     alike are both written, as data.json did.
   - sets and seqs become arrays; map keys follow the map's own iteration
     order, never sorted.
   - what JSON cannot hold is refused: a Character, NaN, an infinity and a
     nil map key throw.

   What each host does differently:
   - JVM: `decode` answers an Integer for a small integer and a
     java.math.BigInteger for a big one (data.json answered Long and
     clojure.lang.BigInt): `=` holds across them, `instance?` does not.
   - babashka: cheshire alone writes \"/\" and non-ASCII raw, keeps key
     namespaces, writes NaN as \"NaN\", a nil key as \"\", a Character as a
     string, a byte array as base64 and a Date without its millis. So under
     bb the same table is walked here, cheshire writes only the strings, and
     the finished text is escaped here; the bytes equal the JVM's on every
     row of hive-spi.json-test.
   - ClojureScript: the same walk over js/JSON.stringify. A whole double is
     written as an integer (1.0 -> \"1\"); there are no Characters, ratios,
     big numbers or `decode-stream`; js/JSON.parse refuses text after the
     first value. Compiled by the ClojureScript gate, not run: the
     repository has no ClojureScript test runner.

   Decoding: `decode` throws ex-info {:json/error :json/invalid} for
   anything that is not JSON text (nil, a non-string and blank text
   included); `decode-or-nil` answers nil instead and never throws. Object
   keys become keywords by default; :key-fn identity keeps the strings, any
   other function is applied to every key, nested ones included."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]
            #?@(:bb  [[cheshire.core :as ch]]
                :clj [[jsonista.core :as j]]))
  #?(:bb  (:import (java.io Reader))
     :clj (:import (com.fasterxml.jackson.core JsonFactory JsonFactoryBuilder JsonGenerator JsonParser)
                   (com.fasterxml.jackson.core.json JsonWriteFeature)
                   (com.fasterxml.jackson.databind ObjectMapper)
                   (java.io Reader))))

;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Shared by every host
;; =============================================================================

(defn- class-name
  "The name of X's class, \"nil\" for nil."
  [x]
  (if (nil? x)
    "nil"
    #?(:cljs (str (type x)) :default (.getName ^Class (class x)))))

(defn- refuse
  "Throw: JSON cannot hold X. Every host refuses with this ex-info."
  [what x]
  (throw (ex-info (str "JSON cannot hold " what ": " (class-name x))
                  {:json/error :json/unencodable :json/class (class-name x)})))

;; -----------------------------------------------------------------------------
;; What data.json wrote. clojure.data.json 2.5.2 extends its writer to exactly
;; these types (plus nil and Java arrays) and throws for every other class.
;; `encode` walks the data with the same table on every host, so the one
;; mechanism that writes is also the one that refuses: no bean serializer, no
;; JavaTimeModule, no key serializer of the backend library is ever reached.
;; -----------------------------------------------------------------------------

#?(:clj
   (def ^:private number-types
     "The Number classes data.json writes, each as (str x)."
     [Byte Short Integer Long Float Double clojure.lang.Ratio
      java.math.BigInteger java.math.BigDecimal clojure.lang.BigInt
      java.util.concurrent.atomic.AtomicInteger java.util.concurrent.atomic.AtomicLong]))

(defn- java-map?
  "True when X is written as a JSON object: any java.util.Map (records
   included) on the JVM and in babashka, a map in ClojureScript."
  [x]
  #?(:cljs (map? x) :default (instance? java.util.Map x)))

(defn- array-like?
  "True when X is written as a JSON array: a java.util.Collection (Clojure
   vectors, lists, seqs, sets, ArrayList ...) or a Java array; in
   ClojureScript a sequential, a set or a JS array."
  [x]
  #?(:cljs (or (sequential? x) (set? x) (array? x))
     :default (or (instance? java.util.Collection x)
                  (and (some? x) (.isArray ^Class (class x))))))

#?(:clj
   (defn- scalar-kind
     "How data.json wrote scalar X: :null :bool :string :name :number :uuid
      :instant :date, or nil when it refused X's class."
     [x]
     (cond
       (nil? x)                                  :null
       (instance? Boolean x)                     :bool
       (instance? CharSequence x)                :string
       (instance? clojure.lang.Named x)          :name
       (some #(instance? % x) number-types)      :number
       (instance? java.util.UUID x)              :uuid
       (instance? java.time.Instant x)           :instant
       (instance? java.util.Date x)              :date)))

#?(:clj
   (defn- number-text
     "Number X as data.json wrote it: (str x), a ratio as its double; NaN
      and the infinities (Double or Float) refused."
     [x]
     (cond
       (instance? clojure.lang.Ratio x) (number-text (double x))
       (and (or (instance? Double x) (instance? Float x))
            (let [d (double x)] (or (Double/isNaN d) (Double/isInfinite d))))
       (refuse "a non-finite number" x)
       :else (str x))))

#?(:clj
   (defn- instant-text
     "Instant I as data.json wrote it: DateTimeFormatter/ISO_INSTANT."
     [^java.time.Instant i]
     (.format java.time.format.DateTimeFormatter/ISO_INSTANT i)))

#?(:clj
   (defn- date-text
     "Date D as data.json wrote it: ISO_INSTANT of its instant, nanos kept
      (a Timestamp's too); a java.sql.Date is its local date at the start of
      the day in the default zone."
     [^java.util.Date d]
     (instant-text (if (instance? java.sql.Date d)
                     (.toInstant (.atStartOfDay (.toLocalDate ^java.sql.Date d)
                                                (java.time.ZoneId/systemDefault)))
                     (.toInstant d)))))

(defn- invalid
  "The ex-info `decode` throws for INPUT, which is not JSON text."
  [input cause]
  (ex-info (str "not JSON text: " (if cause (ex-message cause) (pr-str input)))
           {:json/error :json/invalid :json/input input}
           cause))

(defn- text?
  "True when X is a string with something in it."
  [x]
  (and (string? x) (not (str/blank? x))))

(defn- rekey
  "X with KEY-FN applied to every map key, nested maps included."
  [key-fn x]
  (cond
    (map? x)    (persistent! (reduce-kv (fn [acc k v] (assoc! acc (key-fn k) (rekey key-fn v)))
                                        (transient {}) x))
    (vector? x) (mapv #(rekey key-fn %) x)
    :else x))

;; -----------------------------------------------------------------------------
;; The walk: the encoder of the hosts whose library cannot be configured to
;; data.json's bytes (babashka, ClojureScript). The host library still
;; writes every scalar; the walk lays out the structure and `escape` turns
;; the finished text into data.json's escaping.
;; -----------------------------------------------------------------------------

(defn- key-name
  "The JSON name of map key K, as data.json's default key-fn wrote it:
   keywords and symbols by name, anything else by `str` (a Date key is its
   toString). A nil key is refused."
  [k]
  (cond
    (nil? k)                      (refuse "a nil map key" k)
    (or (keyword? k) (symbol? k)) (name k)
    :else                         (str k)))

(declare ^:private walk)

(defn- walk-map
  "The JSON text of map M, its scalars written by SCALAR."
  [m scalar]
  (str "{" (str/join "," (map (fn [[k v]] (str (scalar (key-name k)) ":" (walk v scalar))) m)) "}"))

(defn- walk
  "The JSON text of X, its scalars written by SCALAR (babashka and
   ClojureScript; the JVM walks into a Jackson generator instead)."
  [x scalar]
  (cond
    (java-map? x)   (walk-map x scalar)
    (array-like? x) (str "[" (str/join "," (map #(walk % scalar) x)) "]")
    :else           (scalar x)))

(defn- hex4
  "CODE as four lowercase hex digits."
  [code]
  (let [h (str "000" #?(:cljs (.toString code 16) :default (Integer/toHexString code)))]
    (subs h (- (count h) 4))))

(defn- code-at
  "The UTF-16 code unit of S at I."
  [s i]
  #?(:cljs (.charCodeAt s i) :default (int (.charAt ^String s (int i)))))

(defn- escape-step
  "[piece next-index] for the finished JSON text S at I: an escape the
   library wrote is copied with its hex lowercased, \"/\" is escaped when
   SLASH?, a code unit above U+007F becomes \\uXXXX."
  [s i slash?]
  (let [c (subs s i (inc i)) code (code-at s i)]
    (cond
      (and (= c "\\") (= "u" (subs s (inc i) (+ i 2))))
      [(str "\\u" (str/lower-case (subs s (+ i 2) (+ i 6)))) (+ i 6)]
      (= c "\\")               [(subs s i (+ i 2)) (+ i 2)]
      (and slash? (= c "/"))   ["\\/" (inc i)]
      (> code 127)             [(str "\\u" (hex4 code)) (inc i)]
      :else                    [c (inc i)])))

(defn- escape
  "JSON text S with data.json's escaping (see the namespace doc)."
  [s slash?]
  (loop [i 0 out (transient [])]
    (if (< i (count s))
      (let [[piece nxt] (escape-step s i slash?)]
        (recur nxt (conj! out piece)))
      (apply str (persistent! out)))))

;; =============================================================================
;; Host backends: write-json, read-json, read-stream
;; =============================================================================

#?(:bb
   (do
     (defn- scalar
       "Scalar X as JSON text: data.json's table (`scalar-kind`), cheshire
        writing the strings; anything else refused."
       [x]
       (case (scalar-kind x)
         :null    "null"
         :bool    (str x)
         :string  (ch/generate-string (str x))
         :name    (ch/generate-string (name x))
         :number  (number-text x)
         :uuid    (ch/generate-string (str x))
         :instant (ch/generate-string (instant-text x))
         :date    (ch/generate-string (date-text x))
         (refuse "a value data.json does not write" x)))

     (defn- cheshire-keys
       "cheshire's key argument for KEY-FN."
       [key-fn]
       (cond (= key-fn keyword) true
             (= key-fn identity) false
             :else key-fn))

     (defn- write-json [data slash?] (escape (walk data scalar) slash?))
     (defn- read-json [s key-fn] (ch/parse-string s (cheshire-keys key-fn)))
     (defn- read-stream [rdr key-fn] (ch/parse-stream rdr (cheshire-keys key-fn)))))

#?(:cljs
   (do
     (defn- scalar
       "Scalar X as JSON text, written by js/JSON."
       [x]
       (cond
         (and (number? x) (not (js/isFinite x))) (refuse "a non-finite number" x)
         (or (nil? x) (string? x) (number? x) (boolean? x)) (js/JSON.stringify x)
         (or (keyword? x) (symbol? x)) (js/JSON.stringify (name x))
         (uuid? x) (js/JSON.stringify (str x))
         (inst? x) (js/JSON.stringify (.toISOString x))
         :else (refuse "a value data.json does not write" x)))

     (defn- write-json [data slash?] (escape (walk data scalar) slash?))
     (defn- read-json [s key-fn] (rekey key-fn (js->clj (js/JSON.parse s))))))

#?(:bb nil
   :clj
   (do
     (defn- factory
       "A Jackson JsonFactory escaping strings as data.json did: non-ASCII
        (U+2028/9 included) as lowercase \\uXXXX, \"/\" when SLASH?."
       ^JsonFactory [slash?]
       (-> (JsonFactoryBuilder.)
           (.configure JsonWriteFeature/ESCAPE_FORWARD_SLASHES (boolean slash?))
           (.configure JsonWriteFeature/ESCAPE_NON_ASCII true)
           (.configure JsonWriteFeature/WRITE_HEX_UPPER_CASE false)
           (.build)))

     (def ^:private escaping-factory "Built once: writes \"/\" escaped." (factory true))
     (def ^:private raw-slash-factory "Built once: writes \"/\" raw." (factory false))
     (def ^:private reading-mapper "Built once: reads with string keys." (j/object-mapper {}))

     (defn- gen-scalar
       "Write scalar X to G by data.json's table (`scalar-kind`); refuse any
        other class. Numbers are written as data.json's (str x), raw."
       [x ^JsonGenerator g]
       (case (scalar-kind x)
         :null    (.writeNull g)
         :bool    (.writeBoolean g (boolean x))
         :string  (.writeString g (str x))
         :name    (.writeString g (name x))
         :number  (.writeRawValue g ^String (number-text x))
         :uuid    (.writeString g (str x))
         :instant (.writeString g ^String (instant-text x))
         :date    (.writeString g ^String (date-text x))
         (refuse "a value data.json does not write" x)))

     (defn- gen-walk
       "Write X to G: maps (any java.util.Map) as objects with `key-name`
        keys, collections and arrays as arrays, scalars by `gen-scalar`.
        Jackson's databind (bean serializer, JavaTimeModule) is never used
        for writing, so nothing outside data.json's table is ever written."
       [x ^JsonGenerator g]
       (cond
         (java-map? x)
         (do (.writeStartObject g)
             (doseq [[k v] x]
               (.writeFieldName g ^String (key-name k))
               (gen-walk v g))
             (.writeEndObject g))
         (array-like? x)
         (do (.writeStartArray g)
             (doseq [v x] (gen-walk v g))
             (.writeEndArray g))
         :else (gen-scalar x g)))

     (defn- write-json [data slash?]
       (let [sw (java.io.StringWriter.)
             ^JsonFactory f (if slash? escaping-factory raw-slash-factory)]
         (with-open [g (.createGenerator f sw)]
           (gen-walk data g))
         (str sw)))

     (defn- read-json [s key-fn]
       (let [v (j/read-value s reading-mapper)]
         (if (= key-fn identity) v (rekey key-fn v))))

     (defn- read-stream [^Reader rdr key-fn]
       (let [^ObjectMapper om reading-mapper
             ^JsonParser p (.createParser (.getFactory om) rdr)]
         (when (.nextToken p)
           (let [v (.readValue om p Object)]
             (if (= key-fn identity) v (rekey key-fn v))))))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn encode
  "DATA as JSON text, byte for byte what clojure.data.json 2.5.2 wrote (see
   the namespace doc). OPTS :escape-slash? (default true) false leaves \"/\"
   raw.

   Written as data.json wrote them, each pinned by a row of
   hive-spi.json-test: a java.util.Date or java.sql.Timestamp as ISO_INSTANT
   with its milliseconds (a Timestamp's nanos too); a java.sql.Date as its
   local date at the start of the day in the default zone; a Float by
   Float.toString ((float 0.1) is 0.1); any java.util.Map as an object in
   its own iteration order (a record's fields first, then its extra keys);
   any java.util.Collection and any Java array (byte, int, long, double,
   boolean, Object) as an array; a map key that is not a keyword, symbol or
   string by `str` (a Date key is its toString, zone-dependent).

   Throws ex-info {:json/error :json/unencodable :json/class <name>} on
   every host for what data.json refused: a Character (a char array too),
   a Double or Float NaN or infinity, a nil map key (:json/class \"nil\"),
   and every class outside data.json's table (exceptions, atoms, delays,
   Vars, Classes, java.time values other than Instant, URI, URL, File,
   Optional, beans)."
  ([data] (encode data nil))
  ([data {:keys [escape-slash?] :or {escape-slash? true}}]
   (write-json data (boolean escape-slash?))))

(defn decode
  "The data the JSON text S holds; text after the first value is ignored.
   Throws ex-info {:json/error :json/invalid :json/input S} when S is not a
   non-blank string or not JSON. OPTS :key-fn turns object keys (default
   `keyword`; `identity` keeps the strings)."
  ([s] (decode s nil))
  ([s {:keys [key-fn] :or {key-fn keyword}}]
   (when-not (text? s) (throw (invalid s nil)))
   (try
     (read-json s key-fn)
     (catch #?(:clj Exception :cljs :default) e
       (throw (invalid s e))))))

(defn decode-or-nil
  "Like `decode`, but nil where `decode` throws: nil, a non-string, blank
   text and text that is not JSON all answer nil. Never throws."
  ([s] (decode-or-nil s nil))
  ([s opts]
   (when (text? s)
     (try
       (decode s opts)
       (catch #?(:clj Exception :cljs :default) _ nil)))))

#?(:clj
   (defn decode-stream
     "The first JSON value READER holds, or nil when it holds none (empty or
      blank). Reads no further than that value; the reader is not closed.
      Throws ex-info {:json/error :json/invalid} for text that is not JSON.
      OPTS as in `decode`. JVM and babashka only."
     ([reader] (decode-stream reader nil))
     ([reader {:keys [key-fn] :or {key-fn keyword}}]
      (try
        (read-stream reader key-fn)
        (catch Exception e
          (throw (invalid reader e)))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def EncodeOpts
  "Options `encode` reads."
  [:maybe [:map [:escape-slash? {:optional true} :boolean]]])

(def DecodeOpts
  "Options `decode`, `decode-or-nil` and `decode-stream` read."
  [:maybe [:map [:key-fn {:optional true} ifn?]]])

(m/=> encode [:function
              [:=> [:cat :any] :string]
              [:=> [:cat :any EncodeOpts] :string]])
(tc/ann-op encode)
(m/=> decode [:function
              [:=> [:cat :any] :any]
              [:=> [:cat :any DecodeOpts] :any]])
(tc/ann-op decode)
(m/=> decode-or-nil [:function
                     [:=> [:cat :any] :any]
                     [:=> [:cat :any DecodeOpts] :any]])
(tc/ann-op decode-or-nil)
#?(:clj
   (do (m/=> decode-stream [:function
                            [:=> [:cat :any] :any]
                            [:=> [:cat :any DecodeOpts] :any]])
       (tc/ann-op decode-stream)))
