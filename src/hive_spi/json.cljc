(ns hive-spi.json
  "JSON text to and from Clojure data: the one home for the encode / decode
   helpers the fleet copies (census 20261207112348-347e2ed1). The backend is
   the host's library, chosen by reader conditional:
     JVM            jsonista (Jackson): one configured mapper per
                    :escape-slash? value, built once at load
     babashka       cheshire, built into babashka
     ClojureScript  js/JSON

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
     clojure.lang.BigInt): `=` holds across them, `instance?` does not. An
     encode refusal is a Jackson JsonMappingException wrapping the cause.
   - babashka: cheshire alone writes \"/\" and non-ASCII raw, keeps key
     namespaces, writes NaN as \"NaN\", a nil key as \"\", a Character as a
     string and an Instant without its millis. So under bb the structure is
     walked here, cheshire writes each scalar, an Instant is written by
     `str`, and the finished text is escaped here; the bytes then equal the
     JVM's on every row of hive-spi.json-test. A refusal is an ex-info
     {:json/error :json/unencodable}.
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
     :clj (:import (clojure.lang Keyword Ratio Symbol)
                   (com.fasterxml.jackson.core JsonFactoryBuilder JsonGenerator JsonParser)
                   (com.fasterxml.jackson.core.json JsonWriteFeature)
                   (com.fasterxml.jackson.databind JsonSerializer ObjectMapper)
                   (com.fasterxml.jackson.databind.module SimpleModule)
                   (java.io Reader))))

;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Shared by every host
;; =============================================================================

(defn- refuse
  "Throw: JSON cannot hold X."
  [what x]
  (throw (ex-info (str "JSON cannot hold " what ": " (pr-str x))
                  {:json/error :json/unencodable :json/value x})))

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
  "The JSON name of map key K: keywords and symbols by name, else `str`."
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
  "The JSON text of X, its scalars written by SCALAR."
  [x scalar]
  (cond
    (map? x)                               (walk-map x scalar)
    (or (sequential? x) (set? x))          (str "[" (str/join "," (map #(walk % scalar) x)) "]")
    (or (keyword? x) (symbol? x))          (scalar (name x))
    :else                                  (scalar x)))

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
       "Scalar X as JSON text, written by cheshire."
       [x]
       (cond
         (char? x) (refuse "a Character" x)
         (and (instance? Double x) (or (NaN? x) (infinite? x))) (refuse "a non-finite number" x)
         (ratio? x) (ch/generate-string (double x))
         (instance? java.time.Instant x) (ch/generate-string (str x))
         :else (ch/generate-string x)))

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
         :else (js/JSON.stringify (str x))))

     (defn- write-json [data slash?] (escape (walk data scalar) slash?))
     (defn- read-json [s key-fn] (rekey key-fn (js->clj (js/JSON.parse s))))))

#?(:bb nil
   :clj
   (do
     (defn- refuse-character
       "A jsonista encoder refusing a Character, as data.json does."
       [c _]
       (refuse "a Character" c))

     (defn- write-double
       "Write D, refusing NaN and the infinities as data.json does."
       [d ^JsonGenerator g]
       (let [d (double d)]
         (if (or (Double/isNaN d) (Double/isInfinite d))
           (refuse "a non-finite number" d)
           (.writeNumber g d))))

     (def ^:private symbol-key-module
       "Writes a symbol map KEY by name, as data.json does."
       (doto (SimpleModule. "hive-spi.json/symbol-keys")
         (.addKeySerializer Symbol
                            (proxy [JsonSerializer] []
                              (serialize [s ^JsonGenerator g _]
                                (.writeFieldName g (name s)))))))

     (defn- mapper
       "The jsonista mapper writing data.json's bytes (see the namespace doc);
        SLASH? escapes \"/\"."
       ^ObjectMapper [slash?]
       (j/object-mapper
        {:factory (-> (JsonFactoryBuilder.)
                      (.configure JsonWriteFeature/ESCAPE_FORWARD_SLASHES (boolean slash?))
                      (.configure JsonWriteFeature/ESCAPE_NON_ASCII true)
                      (.configure JsonWriteFeature/WRITE_HEX_UPPER_CASE false)
                      (.build))
         :encode-key-fn name
         :modules [symbol-key-module]
         :encoders {Character refuse-character
                    Keyword   (fn [k ^JsonGenerator g] (.writeString g (name k)))
                    Symbol    (fn [s ^JsonGenerator g] (.writeString g (name s)))
                    Double    write-double
                    Float     write-double
                    Ratio     (fn [r ^JsonGenerator g] (.writeNumber g (double r)))}}))

     (def ^:private escaping-mapper "Built once: writes \"/\" escaped." (mapper true))
     (def ^:private raw-slash-mapper "Built once: writes \"/\" raw." (mapper false))
     (def ^:private reading-mapper "Built once: reads with string keys." (j/object-mapper {}))

     (defn- write-json [data slash?]
       (j/write-value-as-string data (if slash? escaping-mapper raw-slash-mapper)))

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
   raw. Throws for what JSON cannot hold: a Character, NaN, an infinity, a
   nil map key, an object no backend knows."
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
