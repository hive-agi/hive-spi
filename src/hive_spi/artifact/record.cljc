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

(def kinds
  "The closed set of artifact kinds, in presentational order."
  [:screenshot :transcript :log :table :patch :data :report-binary])

(def ArtifactKind
  "What the file is. CLOSED: a new kind is an edit here, so every consumer of
   the sum sees it. `:report-binary` is a report that is not text (pdf, xlsx);
   a text report is a `:transcript`, `:log` or `:table` by shape."
  (m/schema (into [:enum] kinds)))

(def Retention
  "How long the record lives. Same vocabulary as the hive memory duration, so
   the record's retention IS its memory duration."
  (m/schema [:enum :ephemeral :short :medium :long :permanent]))

(def Sha256Hex
  "A sha256 digest: exactly 64 lowercase hex characters."
  (m/schema [:re #"^[0-9a-f]{64}$"]))

(def AbsolutePath
  "A POSIX absolute path string."
  (m/schema [:re #"^/[^\n]*$"]))

(def IsoInstant
  "An ISO-8601 instant in UTC (`Z`), with optional fractional seconds of 1 to
   9 digits, as `java.time.Instant/toString` prints it."
  (m/schema
   [:re #"^\d{4}-(0[1-9]|1[0-2])-(0[1-9]|[12]\d|3[01])T([01]\d|2[0-3]):[0-5]\d:[0-5]\d(\.\d{1,9})?Z$"]))

(def NonBlank
  "A string with at least one non-whitespace character."
  (m/schema [:and :string [:re #"\S"]]))

(def FileMode
  "A POSIX permission string such as \"600\" (the harness writes 0600)."
  (m/schema [:re #"^[0-7]{3,4}$"]))

(def ArtifactRecord
  "Malli schema for one artifact record. CLOSED: an unknown key is a failure,
   so a typo cannot ride along unnoticed.

   Shape:
     {:artifact/path       AbsolutePath (required)
      :artifact/kind       ArtifactKind (required)
      :artifact/sha256     Sha256Hex    (required)
      :artifact/bytes      nat-int      (required)
      :artifact/at         IsoInstant   (required)
      :lane/id             NonBlank     (required)
      :artifact/id         NonBlank     (optional)
      :run/id              NonBlank     (optional)
      :card/id             NonBlank     (optional)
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
    [:lane/id             NonBlank]
    [:artifact/id         {:optional true} NonBlank]
    [:run/id              {:optional true} NonBlank]
    [:card/id             {:optional true} NonBlank]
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
  "A kind arrives as a keyword (EDN) or as text (JSON, a tag): `\"log\"` and
   `\":log\"` both mean `:log`. Anything else is left for the schema to refuse."
  [k]
  (if (string? k)
    (keyword (if (= \: (first k)) (subs k 1) k))
    k))

(defn- normalize-mode
  "A mode arrives as \"600\" (the harness) or as the octal digits in a number."
  [x]
  (if (integer? x) (str x) x))

(defn- normalize-at
  "An instant arrives as ISO text; a host instant object prints as ISO text."
  [x]
  (if (or (nil? x) (string? x)) x (str x)))

(defn- gather
  "Collect the record keys a line carries: unqualified harness keys first, then
   the qualified keys, which win when both spell the same field."
  [line]
  (into (reduce-kv (fn [acc k qk]
                     (if (contains? line k) (assoc acc qk (get line k)) acc))
                   {}
                   unqualified->qualified)
        (keep (fn [k] (when (contains? line k) [k (get line k)])))
        passthrough-keys))

(defn from-manifest-line
  "Map one `artifacts.manifest.edn` line to an `ArtifactRecord`.

   `line` is the map the harness appended; `lane-id` names the lane the
   manifest belongs to (the harness does not write it). A non-nil `lane-id`
   wins over a `:lane/id` the line carries; nil falls back to the line's.
   Keys outside the record are dropped: the record is closed, the manifest is
   a producer's open format.

   Total: never throws. Answers `{:ok record}`, or a hive-dsl error:
     {:error :artifact/invalid-line   :got <type>}                  — not a map
     {:error :artifact/invalid-record :explanation <humanized> :candidate <map>}"
  [line lane-id]
  (if-not (map? line)
    (r/err :artifact/invalid-line
           {:got  (some-> line type pr-str)
            :hint "A manifest line is one EDN map."})
    (let [cand (cond-> (gather line)
                 (some? lane-id)           (assoc :lane/id lane-id)
                 (contains? line :kind)    (update :artifact/kind normalize-kind)
                 (contains? line :mode)    (update :artifact/mode normalize-mode)
                 (contains? line :at)      (update :artifact/at normalize-at))]
      (try
        (if (m/validate ArtifactRecord cand)
          (r/ok cand)
          (r/err :artifact/invalid-record
                 {:explanation (me/humanize (m/explain ArtifactRecord cand))
                  :candidate   cand}))
        (catch #?(:clj Exception :cljs :default :cljr Exception :lpy python/Exception :default :default) e
          (r/err :artifact/invalid-record
                 {:explanation (ex-message e)
                  :candidate   cand}))))))

;;; ===========================================================================
;;; Tags
;;; ===========================================================================

(defn sha12
  "The first 12 hex characters of a sha256: the short form hive memory tags
   carry (`evidence:<sha256-12>`)."
  [sha256]
  (subs sha256 0 12))

(defn- lane-slug
  "A lane id as a tag-safe slug: trimmed, whitespace runs folded to `-`."
  [lane-id]
  (-> lane-id
      str/trim
      (str/replace #"\s+" "-")))

(defn record->tags
  "The tags a registry stores beside the record, in a stable order:
     \"lane:<slug>\" \"kind:<kind>\" \"sha:<first 12 hex>\"
     [\"card:<id>\" when :card/id is present]
     [\"sensitive\"  when :artifact/sensitive? is true]"
  [record]
  (cond-> [(str "lane:" (lane-slug (:lane/id record)))
           (str "kind:" (name (:artifact/kind record)))
           (str "sha:" (sha12 (:artifact/sha256 record)))]
    (:card/id record)             (conj (str "card:" (:card/id record)))
    (true? (:artifact/sensitive? record)) (conj "sensitive")))

;;; ===========================================================================
;;; Function contracts
;;; ===========================================================================

(m/=> valid? [:=> [:cat :any] :boolean])
(m/=> explain [:=> [:cat :any] [:maybe :map]])
(m/=> from-manifest-line [:=> [:cat :any [:maybe :string]] LineResult])
(m/=> sha12 [:=> [:cat Sha256Hex] [:re #"^[0-9a-f]{12}$"]])
(m/=> record->tags [:=> [:cat ArtifactRecord] [:vector :string]])
