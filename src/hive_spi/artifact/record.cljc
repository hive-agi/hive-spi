(ns hive-spi.artifact.record
  "ArtifactRecord — one swarm work product, as data.

   A swarm lane writes files (screenshots, transcripts, logs, tables, patches,
   data dumps, binary reports). The bytes stay on disk; this value object is
   the RECORD that makes the file registered, queryable and expirable through
   hive memory: where it is, what kind it is, its sha256, its size, when it was
   written, which lane (and optionally run and card) it belongs to.

   It is a superset of the line the funeraria harness already appends to
   `artifacts.manifest.edn` (`e2e.playground.evidence/manifest-line`):

     {:path :kind :sha256 :bytes :at :seq :mode
      :artifact/id :run/id :context/id :account/id}

   The harness writes the first seven UNQUALIFIED; `from-manifest-line` maps
   them onto the qualified record keys, so the existing writer stays valid and
   no producer has to change.

   Pure leaf: schema, a total line->record mapper, and the tag projection a
   registry verb stores beside the record. No IO, no clock, no registry.
   Registering, expiring and guarding are other namespaces' jobs."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [malli.error :as me]))

;; MIT License - Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Schemas
;;; ===========================================================================

(defn- whole?
  "True when `s` is a string and `re` matches ALL of it. `re-matches` is a
   whole-string match with the same meaning on the JVM and in JS, unlike an
   unanchored `[:re ...]` ending in `$`, which on the JVM also matches before
   a final line terminator (so a trailing newline would pass)."
  [re s]
  (and (string? s) (some? (re-matches re s))))

(defn- whole-string
  "A malli schema accepting exactly the strings `re` matches in full. `gen-re`
   (any regex that generates only members) drives the generator, so the schema
   stays generative; the validation itself never uses `$`."
  [re gen-re]
  [:and {:gen/schema [:re gen-re]} [:fn (fn [s] (whole? re s))]])

(def kinds
  "The closed set of artifact kinds, in presentational order. `:other` is the
   honest kind for files that are none of the named shapes (probe scripts,
   `.done` / `.exit` / `.pid` markers, reports kept as markdown or json)."
  [:screenshot :transcript :log :table :patch :data :report-binary :other])

(def ArtifactKind
  "What the file is. CLOSED: a new kind is an edit here, so every consumer of
   the sum sees it. `:report-binary` is a report that is not text (pdf, xlsx);
   a text report is a `:transcript`, `:log` or `:table` by shape; anything
   else is `:other`.

   A line whose kind is NOT in this set is refused by `from-manifest-line`
   (`:artifact/invalid-record`). A refused line has no record, so a registry
   MUST quarantine the file it names and MUST NOT read \"no record\" as a reap
   criterion: an unknown kind from another producer is a file to look at,
   never a file to delete."
  (m/schema (into [:enum] kinds)))

(def Retention
  "How long the record lives. Same vocabulary as the hive memory duration, so
   the record's retention IS its memory duration."
  (m/schema [:enum :ephemeral :short :medium :long :permanent]))

(def Sha256Hex
  "A sha256 digest: exactly 64 lowercase hex characters, matched as a WHOLE
   string (a trailing newline is refused on every host)."
  (m/schema (whole-string #"[0-9a-f]{64}" #"[0-9a-f]{64}")))

(def ^:private path-segments-ok?
  "Every segment of an absolute path is non-empty (no `//`, no trailing `/`)
   and is neither `.` nor `..`."
  (fn [p]
    (let [segs (str/split (subs p 1) #"/" -1)]
      (and (every? seq segs)
           (not-any? #{"." ".."} segs)))))

(def AbsolutePath
  "A lexically normalised POSIX absolute path string: starts with `/`, at most
   4096 characters, no NUL, CR or LF, no empty segment (`//`, trailing `/`)
   and no `.` or `..` segment.

   This is a LEXICAL check only. Containment under the artifact root (a record
   whose path resolves outside it, symlinks included) is the registry
   boundary's check, made before it stores, reads or reaps anything."
  (m/schema
   [:and
    {:gen/schema [:re #"/[a-z0-9_-][a-z0-9_.-]{0,11}(/[a-z0-9_-][a-z0-9_.-]{0,11}){0,3}"]}
    [:fn (fn [p]
           (and (string? p)
                (<= (count p) 4096)
                (whole? #"/[^\u0000\r\n]+" p)
                (path-segments-ok? p)))]]))

(def IsoInstant
  "An ISO-8601 instant in UTC (`Z`), with optional fractional seconds of 1 to
   9 digits, as `java.time.Instant/toString` prints it. Matched as a WHOLE
   string. Only the shape is checked (`2026-02-31T00:00:00Z` passes).

   ORDER: compare records by the PARSED instant, never by this string. The
   fraction is variable length and `Instant/toString` drops it when it is zero,
   so `...:41.5Z` sorts lexically before `...:41Z`."
  (m/schema
   (whole-string
    #"\d{4}-(0[1-9]|1[0-2])-(0[1-9]|[12]\d|3[01])T([01]\d|2[0-3]):[0-5]\d:[0-5]\d(\.\d{1,9})?Z"
    #"20[0-9]{2}-(0[1-9]|1[0-2])-(0[1-9]|1[0-9]|2[0-8])T([01][0-9]|2[0-3]):[0-5][0-9]:[0-5][0-9](\.[0-9]{1,9})?Z")))

(def NonBlank
  "A string with at least one visible character. Whitespace, NBSP and the
   zero-width characters do not count, the same on the JVM and in JS (Java's
   `\\s` leaves NBSP out, JS's includes it, so the class is spelled out)."
  (m/schema
   [:and
    {:gen/schema [:re #"[A-Za-z0-9][A-Za-z0-9 _.-]{0,19}"]}
    [:fn (fn [s]
           (and (string? s)
                (some? (re-find #"[^\s\u00a0\u200b\u200c\u200d\u2060\ufeff]" s))))]]))

(def LaneId
  "A lane id that is safe inside a tag: starts alphanumeric, then letters,
   digits, `.`, `_` or `-`, 1 to 128 characters, matched as a WHOLE string.
   No comma, colon, whitespace or newline can ride into `lane:<id>`."
  (m/schema (whole-string #"[A-Za-z0-9][A-Za-z0-9._-]{0,127}"
                          #"[A-Za-z0-9][A-Za-z0-9._-]{0,39}")))

(def CardId
  "A kanban card id that is safe inside a tag. Same shape as `LaneId`."
  (m/schema (whole-string #"[A-Za-z0-9][A-Za-z0-9._-]{0,127}"
                          #"[A-Za-z0-9][A-Za-z0-9._-]{0,39}")))

(def FileMode
  "A POSIX permission string such as \"600\" (the harness writes 0600): 3 or 4
   octal digits, matched as a WHOLE string."
  (m/schema (whole-string #"[0-7]{3,4}" #"[0-7]{3,4}")))

(def ArtifactRecord
  "Malli schema for one artifact record. CLOSED: an unknown key is a failure,
   so a typo cannot ride along unnoticed.

   Shape:
     {:artifact/path       AbsolutePath (required)
      :artifact/kind       ArtifactKind (required)
      :artifact/sha256     Sha256Hex    (required)
      :artifact/bytes      nat-int      (required)
      :artifact/at         IsoInstant   (required)
      :lane/id             LaneId       (required; tag-safe)
      :artifact/id         NonBlank     (optional)
      :run/id              NonBlank     (optional)
      :card/id             CardId       (optional; tag-safe)
      :artifact/mode       FileMode     (optional)
      :artifact/seq        nat-int      (optional) — position in the producer's
                                         event stream; gaps are normal
      :artifact/retention  Retention    (optional)
      :artifact/sensitive? boolean      (optional)
      :context/id          NonBlank     (optional)
      :account/id          NonBlank     (optional)}"
  (m/schema
   [:map {:closed true}
    [:artifact/path       AbsolutePath]
    [:artifact/kind       ArtifactKind]
    [:artifact/sha256     Sha256Hex]
    [:artifact/bytes      [:int {:min 0}]]
    [:artifact/at         IsoInstant]
    [:lane/id             LaneId]
    [:artifact/id         {:optional true} NonBlank]
    [:run/id              {:optional true} NonBlank]
    [:card/id             {:optional true} CardId]
    [:artifact/mode       {:optional true} FileMode]
    [:artifact/seq        {:optional true} [:int {:min 0}]]
    [:artifact/retention  {:optional true} Retention]
    [:artifact/sensitive? {:optional true} :boolean]
    [:context/id          {:optional true} NonBlank]
    [:account/id          {:optional true} NonBlank]]))

(def LineError
  "The error half of `from-manifest-line`'s Result (a hive-dsl error map)."
  [:map {:closed false}
   [:error [:enum :artifact/invalid-line :artifact/invalid-record]]])

(def LineResult
  "`from-manifest-line`'s answer: `{:ok ArtifactRecord}` or a `LineError`."
  [:or [:map [:ok ArtifactRecord]] LineError])

;;; ===========================================================================
;;; Predicates
;;; ===========================================================================

(defn valid?
  "True if `x` conforms to `ArtifactRecord`. Pure; never throws."
  [x]
  (try (m/validate ArtifactRecord x) (catch #?(:clj Exception :cljs :default :cljr Exception :lpy python/Exception :default :default) _ false)))

(defn explain
  "Return a malli explanation map for `x`, or nil if it conforms.
   Pure; never throws."
  [x]
  (try (m/explain ArtifactRecord x) (catch #?(:clj Exception :cljs :default :cljr Exception :lpy python/Exception :default :default) _ nil)))

;;; ===========================================================================
;;; Manifest line -> record
;;; ===========================================================================

(def ^:private unqualified->qualified
  "The keys the funeraria harness writes unqualified, and where they land."
  {:path   :artifact/path
   :kind   :artifact/kind
   :sha256 :artifact/sha256
   :bytes  :artifact/bytes
   :at     :artifact/at
   :seq    :artifact/seq
   :mode   :artifact/mode})

(def ^:private passthrough-keys
  "Qualified keys a line may already carry; copied as they are."
  [:artifact/path :artifact/kind :artifact/sha256 :artifact/bytes
   :artifact/at :artifact/seq :artifact/mode
   :artifact/id :artifact/retention :artifact/sensitive?
   :run/id :card/id :context/id :account/id :lane/id])

(defn- normalize-kind
  "A kind arrives as a keyword (EDN) or as text (JSON, a tag): `\"log\"`,
   `\":log\"` and `\"Log\"` all mean `:log` (text is lower-cased). Anything
   else is left for the schema to refuse."
  [k]
  (if (string? k)
    (keyword (str/lower-case (if (= \: (first k)) (subs k 1) k)))
    k))

(defn- normalize-mode
  "A mode arrives as \"600\" (the harness), or as an integer read from an
   octal literal such as `0600` (the value 384). An integer renders in OCTAL
   (`384` -> \"600\"), so a literal and its text spelling agree; a negative
   integer is left for the schema to refuse. Any other type is refused."
  [x]
  (if (and (integer? x) (not (neg? x)))
    #?(:clj  (Long/toOctalString (long x))
       :cljs (.toString x 8)
       :default (str x))
    x))

(defn- normalize-at
  "An instant arrives as ISO text, or as a host instant value (an EDN `#inst`
   read as a `java.util.Date`, a `java.time.Instant`, a JS `Date`), which maps
   to an ISO-8601 UTC string. Anything else is left for the schema to refuse.

   Order records by the PARSED instant, not by this string (see `IsoInstant`)."
  [x]
  (if (and (not (string? x)) (inst? x))
    #?(:clj  (str (java.time.Instant/ofEpochMilli (inst-ms x)))
       :cljs (.toISOString (js/Date. (inst-ms x)))
       :default x)
    x))

(def ^:private required-keys
  "The record keys a line must carry; a nil value here is an error, never a
   silently dropped key."
  #{:artifact/path :artifact/kind :artifact/sha256 :artifact/bytes
    :artifact/at :lane/id})

(def ^:private max-echo
  "The longest string `:candidate` carries back in an error value."
  120)

(defn- bound-value
  "A value fit for an error value: strings are cut at `max-echo` characters,
   collections and other objects collapse to a short type label."
  [v]
  (cond
    (string? v)  (if (> (count v) max-echo)
                   (str (subs v 0 max-echo) "...[" (count v) " chars]")
                   v)
    (or (nil? v) (keyword? v) (number? v) (boolean? v)) v
    :else        (str "<" (pr-str (type v)) ">")))

(defn- bound-candidate
  "`cand` with every value bounded, so an error never echoes a megabyte path."
  [cand]
  (persistent! (reduce-kv (fn [acc k v] (assoc! acc k (bound-value v)))
                          (transient {}) cand)))

(defn- plain-map
  "`line` as a plain hash map whose lookups need no key comparison. A sorted
   map's comparator can throw on a keyword probe, and non-keyword keys are
   irrelevant to the record, so only the keyword keys are kept."
  [line]
  (reduce-kv (fn [acc k v] (if (keyword? k) (assoc acc k v) acc))
             {}
             (into {} line)))

(defn- gather
  "Collect the record keys a line carries: unqualified harness keys first, then
   the qualified keys, which win when both spell the same field. A nil value
   on an OPTIONAL key is dropped; a nil value on a required key is kept, so
   the schema reports it. `line` must be a `plain-map`."
  [line]
  (let [keep-kv? (fn [qk v] (or (some? v) (contains? required-keys qk)))
        step     (fn [acc k qk]
                   (if (and (contains? line k) (keep-kv? qk (get line k)))
                     (assoc acc qk (get line k))
                     acc))
        base     (reduce-kv (fn [acc k qk] (step acc k qk)) {} unqualified->qualified)]
    (reduce (fn [acc k] (step acc k k)) base passthrough-keys)))

(defn from-manifest-line
  "Map one `artifacts.manifest.edn` line to an `ArtifactRecord`.

   `line` is the map the harness appended; `lane-id` names the lane the
   manifest belongs to (the harness does not write it). A non-nil `lane-id`
   wins over a `:lane/id` the line carries; nil falls back to the line's.
   Keys outside the record are dropped: the record is closed, the manifest is
   a producer's open format. A sorted map, or a map with non-keyword keys
   (string keys from a JSON reader), is read through its keyword keys only.
   A nil value on an optional key is dropped; on a required key it is an error.

   Ids are tag-safe (`LaneId`, `CardId`): a bad id is REFUSED, never slugged.
   A line whose kind is not in `kinds` is refused too; a registry must
   quarantine the file it names and never reap it (see `ArtifactKind`).

   Total: never throws. Answers `{:ok record}`, or a hive-dsl error:
     {:error :artifact/invalid-line   :got <type>}                  — not a map
     {:error :artifact/invalid-record :explanation <humanized>
                                      :candidate <map, strings bounded>}"
  [line lane-id]
  (if-not (map? line)
    (r/err :artifact/invalid-line
           {:got  (some-> line type pr-str)
            :hint "A manifest line is one EDN map."})
    (let [cand (try
                 (let [pm (plain-map line)]
                   (cond-> (gather pm)
                     (some? lane-id)       (assoc :lane/id lane-id)
                     true (as-> c
                              (cond-> c
                                (contains? c :artifact/kind) (update :artifact/kind normalize-kind)
                                (contains? c :artifact/mode) (update :artifact/mode normalize-mode)
                                (contains? c :artifact/at)   (update :artifact/at normalize-at)))))
                 (catch #?(:clj Exception :cljs :default :cljr Exception :lpy python/Exception :default :default) _
                   nil))]
      (if (nil? cand)
        (r/err :artifact/invalid-line
               {:got  (some-> line type pr-str)
                :hint "The line could not be read as a keyword-keyed map."})
        (try
          (if (m/validate ArtifactRecord cand)
            (r/ok cand)
            (r/err :artifact/invalid-record
                   {:explanation (me/humanize (m/explain ArtifactRecord cand))
                    :candidate   (bound-candidate cand)}))
          (catch #?(:clj Exception :cljs :default :cljr Exception :lpy python/Exception :default :default) e
            (r/err :artifact/invalid-record
                   {:explanation (ex-message e)
                    :candidate   (bound-candidate cand)})))))))

;;; ===========================================================================
;;; Tags
;;; ===========================================================================

(defn sha12
  "The first 12 hex characters of a sha256: the short form hive memory tags
   carry (`evidence:<sha256-12>`)."
  [sha256]
  (subs sha256 0 12))

(defn record->tags
  "The tags a registry stores beside the record, in a stable order:
     \"lane:<id>\" \"kind:<kind>\" \"sha:<first 12 hex>\"
     [\"card:<id>\" when :card/id is present]
     [\"sensitive\"  when :artifact/sensitive? is true]

   Ids are copied verbatim: `LaneId` and `CardId` admit only letters, digits,
   `.`, `_` and `-`, so every tag matches `^[a-z]+:[A-Za-z0-9._-]+$` (or is
   `sensitive`) and carries no comma, colon, space or newline. `record` must
   conform to `ArtifactRecord`."
  [record]
  (cond-> [(str "lane:" (:lane/id record))
           (str "kind:" (name (:artifact/kind record)))
           (str "sha:" (sha12 (:artifact/sha256 record)))]
    (:card/id record)                     (conj (str "card:" (:card/id record)))
    (true? (:artifact/sensitive? record)) (conj "sensitive")))

;;; ===========================================================================
;;; Function contracts
;;; ===========================================================================

(m/=> valid? [:=> [:cat :any] :boolean])
(m/=> explain [:=> [:cat :any] [:maybe :map]])
(m/=> from-manifest-line [:=> [:cat :any [:maybe :string]] LineResult])
(m/=> sha12 [:=> [:cat Sha256Hex] [:and :string [:fn (fn [s] (whole? #"[0-9a-f]{12}" s))]]])
(m/=> record->tags [:=> [:cat ArtifactRecord] [:vector :string]])
