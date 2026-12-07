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
     bb the same table is walked here, in one pass into one StringBuilder
     (a loop over an explicit stack, so depth is bounded by `max-depth`, not
     by the interpreter's stack), and cheshire writes only the strings that
     need an escape; the bytes equal the JVM's on every row of
     hive-spi.json-test.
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
     :clj (:import (com.fasterxml.jackson.core JsonFactory JsonFactoryBuilder JsonGenerator JsonParser
                                             StreamWriteConstraints)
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
      the day in the default zone. A java.sql.Time is refused with the
      documented ex-info: it has no instant (its toInstant throws
      UnsupportedOperationException, which is what data.json let escape).
      Matched by class name, because babashka cannot name java.sql.Time."
     [^java.util.Date d]
     (cond
       (= "java.sql.Time" (class-name d)) (refuse "a time of day without a date" d)
       (instance? java.sql.Date d)
       (instant-text (.toInstant (.atStartOfDay (.toLocalDate ^java.sql.Date d)
                                                (java.time.ZoneId/systemDefault))))
       :else (instant-text (.toInstant d)))))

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

(defn- hex4
  "CODE as four lowercase hex digits."
  [code]
  (let [h (str "000" #?(:cljs (.toString code 16) :default (Integer/toHexString code)))]
    (subs h (- (count h) 4))))

#?(:clj
   (do
     (def ^:private max-depth
       "The deepest nesting `encode` writes: 2000 open objects and arrays.
        Deeper data is refused with the documented ex-info on the JVM and
        under babashka alike. Chosen by measurement with the default thread
        stack (dev/hive_spi/json_depth_probe.clj): clojure.data.json 2.5.2
        itself overflowed the stack at depth 2662 on the JVM 27 main thread
        (between 2750 and 7363 in a fresh thread), and under babashka
        1.13.224 at 12773, where the previous recursive babashka walk of
        this namespace overflowed at 2279. 2000 is below every one of those,
        so the limit, not the stack, decides on both hosts: neither walk is
        recursive (a recursive one overflowed the test runner's stack before
        2000) and Jackson's own nesting limit is raised to the same number."
       2000)

     (defn- too-deep
       "Throw: X would open nesting level DEPTH, past `max-depth`."
       [x depth]
       (throw (ex-info (str "JSON nesting deeper than " max-depth ": " (class-name x))
                       {:json/error :json/unencodable :json/class (class-name x)
                        :json/depth depth :json/max-depth max-depth})))

     (defn- push
       "FRAMES (the containers open now, innermost on top) with FRAME, just
        opened for X, on top; refused when that is more than `max-depth`
        open containers. A nil FRAME (X was a scalar) leaves FRAMES alone."
       [frames frame x]
       (cond
         (nil? frame) frames
         (>= (count frames) max-depth) (too-deep x (inc (count frames)))
         :else (conj frames frame)))

     (defn- empty-java-array?
       "True for a Java array of length 0, which data.json wrote as null (its
        write-generic writes (seq arr), and (seq arr) is nil)."
       [x]
       (and (some? x) (.isArray ^Class (class x)) (zero? (count x))))))

;; -----------------------------------------------------------------------------
;; ClojureScript: the walk builds text, js/JSON writes the scalars, and
;; `escape` turns the finished text into data.json's escaping.
;; -----------------------------------------------------------------------------

#?(:cljs
   (do
     (declare ^:private walk)

     (defn- walk-map
       "The JSON text of map M, its scalars written by SCALAR."
       [m scalar]
       (str "{" (str/join "," (map (fn [[k v]] (str (scalar (key-name k)) ":" (walk v scalar))) m)) "}"))

     (defn- walk
       "The JSON text of X, its scalars written by SCALAR."
       [x scalar]
       (cond
         (java-map? x)   (walk-map x scalar)
         (array-like? x) (str "[" (str/join "," (map #(walk % scalar) x)) "]")
         :else           (scalar x)))

     (defn- escape-step
       "[piece next-index] for the finished JSON text S at I: an escape the
        library wrote is copied with its hex lowercased, \"/\" is escaped when
        SLASH?, a code unit above U+007F becomes \\uXXXX."
       [s i slash?]
       (let [c (subs s i (inc i)) code (.charCodeAt s i)]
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
           (apply str (persistent! out)))))))

;; =============================================================================
;; Host backends: write-json, read-json, read-stream
;; =============================================================================

#?(:bb
   (do
     (defn- append-string
       "Append string S to SB quoted, escaped as data.json escaped it. Every
        step is compiled code, none walks the characters in the interpreter:
        cheshire (Jackson) writes the string with every code unit above
        U+007F escaped and the control characters as data.json wrote them
        (\\b \\f \\n \\r \\t, else \\u00XX); its uppercase hex is lowercased
        (an escaped backslash is matched first, so a literal backslash-u in
        the text is left alone); \"/\" becomes \"\\/\" when SLASH? (Jackson
        never escapes it)."
       [^StringBuilder sb ^String s slash?]
       (let [t (if (re-find #"[\x00-\x1f\"\\\x{80}-\x{10ffff}]" s)
                 (str/replace (ch/generate-string s {:escape-non-ascii true})
                              #"\\\\|\\u[0-9A-F]{4}" str/lower-case)
                 (str "\"" s "\""))]
         (.append sb ^String (if (and slash? (str/includes? t "/")) (str/replace t "/" "\\/") t))))

     (defn- append-scalar
       "Append scalar X to SB by data.json's table (`scalar-kind`); refuse any
        other class."
       [x ^StringBuilder sb slash?]
       (case (scalar-kind x)
         :null    (.append sb "null")
         :bool    (.append sb (str x))
         :string  (append-string sb (str x) slash?)
         :name    (append-string sb (name x) slash?)
         :number  (.append sb ^String (number-text x))
         :uuid    (append-string sb (str x) slash?)
         :instant (append-string sb (instant-text x) slash?)
         :date    (append-string sb (date-text x) slash?)
         (refuse "a value data.json does not write" x)))

     ;; The babashka walk is a loop over an explicit stack of open containers,
     ;; not a recursion: an interpreted recursion overflowed the default stack
     ;; at depth 1679, so the stack would have been the limit, not `max-depth`.
     ;; A frame is [kind remaining-seq first?], kind :map or :array.

     (defn- open
       "Append the start of X to SB: a scalar (or an empty Java array, null)
        entirely, answering nil; a map or a collection its bracket, answering
        its frame."
       [x ^StringBuilder sb slash?]
       (cond
         (empty-java-array? x) (do (.append sb "null") nil)
         (java-map? x)         (do (.append sb "{") [:map (seq x) true])
         (array-like? x)       (do (.append sb "[") [:array (seq x) true])
         :else                 (do (append-scalar x sb slash?) nil)))

     (defn- next-value
       "Append the separator (and for a map the key) of the next element of
        the frame [KIND S FIRST?] to SB; answer that element's value."
       [[kind s first?] ^StringBuilder sb slash?]
       (when-not first? (.append sb ","))
       (if (= kind :map)
         (let [e (first s)]
           (append-string sb (key-name (key e)) slash?)
           (.append sb ":")
           (val e))
         (first s)))

     (defn- append-json
       "Append X to SB as data.json wrote it."
       [x sb slash?]
       (loop [frames (push () (open x sb slash?) x)]
         (when-let [[kind s :as frame] (peek frames)]
           (if s
             (let [v (next-value frame sb slash?)
                   frames (conj (pop frames) [kind (next s) false])]
               (recur (push frames (open v sb slash?) v)))
             (do (.append ^StringBuilder sb (if (= kind :map) "}" "]"))
                 (recur (pop frames)))))))

     (defn- cheshire-keys
       "cheshire's key argument for KEY-FN."
       [key-fn]
       (cond (= key-fn keyword) true
             (= key-fn identity) false
             :else key-fn))

     (defn- write-json [data slash?]
       (let [sb (StringBuilder.)]
         (append-json data sb slash?)
         (str sb)))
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
        (U+2028/9 included) as lowercase \\uXXXX, \"/\" when SLASH?. Its
        nesting limit is one above `max-depth` (Jackson's default of 1000
        refused with its own StreamConstraintsException). Jackson checks when
        a start token is written, before `push` sees the new frame, so its
        limit sits one higher and `push` refuses first, with the documented
        ex-info: Jackson's limit is only a backstop."
       ^JsonFactory [slash?]
       (-> (JsonFactoryBuilder.)
           (.streamWriteConstraints (-> (StreamWriteConstraints/builder)
                                        (.maxNestingDepth (int (inc max-depth)))
                                        (.build)))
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

     ;; Like the babashka walk, a loop over an explicit stack of frames
     ;; [kind remaining-seq], not a recursion: a recursive walk overflowed the
     ;; test runner's stack before depth 2000, so the stack, not `max-depth`,
     ;; would have decided.

     (defn- gen-open
       "Write the start of X to G: a scalar (or an empty Java array, null)
        entirely, answering nil; a map or a collection its start token,
        answering its frame. Jackson's databind (bean serializer,
        JavaTimeModule) is never used, so nothing outside data.json's table
        is ever written."
       [x ^JsonGenerator g]
       (cond
         (empty-java-array? x) (do (.writeNull g) nil)
         (java-map? x)         (do (.writeStartObject g) [:map (seq x)])
         (array-like? x)       (do (.writeStartArray g) [:array (seq x)])
         :else                 (do (gen-scalar x g) nil)))

     (defn- gen-next-value
       "Write the field name of the next entry of a :map frame to G (nothing
        for an :array frame); answer the next element's value."
       [[kind s] ^JsonGenerator g]
       (if (= kind :map)
         (let [e (first s)]
           (.writeFieldName g ^String (key-name (key e)))
           (val e))
         (first s)))

     (defn- gen-walk
       "Write X to G as data.json wrote it: maps (any java.util.Map) as
        objects with `key-name` keys, collections and non-empty arrays as
        arrays, scalars by `gen-scalar`."
       [x ^JsonGenerator g]
       (loop [frames (push () (gen-open x g) x)]
         (when-let [[kind s :as frame] (peek frames)]
           (if s
             (let [v (gen-next-value frame g)
                   frames (conj (pop frames) [kind (next s)])]
               (recur (push frames (gen-open v g) v)))
             (do (if (= kind :map) (.writeEndObject g) (.writeEndArray g))
                 (recur (pop frames)))))))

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

   An EMPTY Java array is null, as data.json wrote it (its write-generic
   wrote (seq arr), which is nil); an empty Collection is [].

   Nesting is limited to 2000 open objects and arrays (`max-depth`, on the
   JVM and under babashka): clojure.data.json 2.5.2 itself overflowed the
   default stack near 2700 on the JVM, and Jackson's default limit of 1000
   no longer applies. Deeper data is refused (below), with :json/depth and
   :json/max-depth in the ex-data.

   A java.sql.Time is refused (below): data.json let the
   UnsupportedOperationException of its toInstant escape.

   Throws ex-info {:json/error :json/unencodable :json/class <name>} on
   every host for what data.json refused: a Character (a char array too),
   a Double or Float NaN or infinity, a java.sql.Time, nesting past 2000,
   a nil map key (:json/class \"nil\"),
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
