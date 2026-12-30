(ns hive-shape.lang.registry
  "Language tiers, keyed by language: where a tier library puts its descriptor
   and a host finds it.

   Clojure is NOT an entry here. A host written in Clojure reads Clojure
   itself, by direct call; a tier in this registry is for a language the host
   can only address as text plus an external oracle.

   Registration is for TIER LIBRARIES, which hold no dependency on any
   consumer. A consumer reads the registry and never names a tier library."
  (:require [hive-shape.lang.schema :as ls]
            [malli.core :as m]
            [clojure.string :as str]))

(defonce ^:private registry
  (atom {}))

(defn- assert-tier
  "Throw when `t` is not a LangTier, when it registers under a key its own
   `:language` disagrees with, or when that language already holds a DIFFERENT
   tier and `replace?` is not set. Returns nil."
  [language t replace?]
  (when-not (ls/valid-tier? t)
    (throw (ex-info "not a LangTier"
                    {:language language
                     :errors (mapv (fn [e] (select-keys e [:path :value]))
                                   (:errors (ls/explain-tier t)))})))
  (when-not (= language (:language t))
    (throw (ex-info "tier :language disagrees with the key it registers under"
                    {:key language :tier-language (:language t)})))
  (let [current (get @registry language)]
    (when (and current (not= current t) (not replace?))
      (throw (ex-info "a different tier is already registered for this language"
                      {:language language})))))

(defn register!
  "Register `t` under its own `:language`. Returns `t`.

   Re-registering an IDENTICAL tier is idempotent. A different tier for the
   same language is refused unless :replace? is true, and a value that fails
   LangTier is refused outright. Refusal throws.

   opts: {:replace? bool}."
  ([t] (register! t {}))
  ([t {:keys [replace?]}]
   (let [language (:language t)]
     (assert-tier language t replace?)
     (swap! registry assoc language t)
     t)))

(defn unregister!
  "Remove the tier registered for `language`. Returns the former tier, or nil."
  [language]
  (let [former (get @registry language)]
    (swap! registry dissoc language)
    former))

(defn clear!
  "Remove every registration. Returns nil."
  []
  (reset! registry {})
  nil)

(defn tier
  "The tier registered for `language`, or nil."
  [language]
  (get @registry language))

(defn tiers
  "Snapshot of the registry as {language tier}."
  []
  @registry)

(defn languages
  "The set of registered languages."
  []
  (set (keys @registry)))

(defn tier-for-extension
  "The tier claiming `ext` (no leading dot), or nil.

   Deterministic when two tiers claim one extension: the lowest language name
   wins, so the answer does not depend on registration order."
  [ext]
  (->> (sort-by key @registry)
       (some (fn [[_ t]] (when (contains? (:extensions t) ext) t)))))

(defn path-extension
  "Extension of `path` without the dot, or nil. Pure, case-sensitive.

   Considers only the basename, so a dot in a parent directory name is not an
   extension, and a leading-dot file (.bashrc) has none."
  [path]
  (when (some? path)
    (let [s    (str path)
          cut  (max (long (or (str/last-index-of s "/") -1))
                    (long (or (str/last-index-of s "\\") -1)))
          base (subs s (inc cut))
          i    (str/last-index-of base ".")]
      (when (and i (pos? i) (< (inc i) (count base)))
        (subs base (inc i))))))

(defn tier-for-path
  "The tier claiming `path`'s extension, or nil."
  [path]
  (some-> (path-extension path) tier-for-extension))

(defn entry
  "The symbol `language`'s tier names at `path`, e.g. [:render :file] or
   [:verify]. Nil when the tier or that entry is absent.

   Returns a SYMBOL. Resolution is the consumer's, at call time."
  [language path]
  (get-in (tier language) path))

(m/=> clear! [:=> [:cat] :nil])

(m/=> register! [:function
                 [:=> [:cat ls/LangTier] ls/LangTier]
                 [:=> [:cat ls/LangTier [:map [:replace? {:optional true} :boolean]]]
                  ls/LangTier]])
(m/=> unregister! [:=> [:cat :keyword] [:maybe ls/LangTier]])
(m/=> tier [:=> [:cat :keyword] [:maybe ls/LangTier]])
(m/=> tiers [:=> [:cat] [:map-of :keyword ls/LangTier]])
(m/=> languages [:=> [:cat] [:set :keyword]])
(m/=> tier-for-extension [:=> [:cat :string] [:maybe ls/LangTier]])
(m/=> path-extension [:=> [:cat :any] [:maybe :string]])
(m/=> tier-for-path [:=> [:cat :string] [:maybe ls/LangTier]])
(m/=> entry [:=> [:cat :keyword [:sequential :any]] [:maybe :symbol]])
