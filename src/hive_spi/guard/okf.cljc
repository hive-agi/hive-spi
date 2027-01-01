(ns hive-spi.guard.okf
  "OKF v0.2 GuardRule profile: one GuardRule as one Open Knowledge Format
   concept document, as data.

   A document is {:frontmatter <map> :body <markdown string>}. Frontmatter
   keys are unqualified keywords named exactly as the YAML keys
   (`:requires_preds`, not `:requires-preds`), values are YAML scalars,
   vectors and maps of strings, so any YAML codec renders them without a
   custom tag. Reading and writing YAML or files is NOT this namespace's job;
   it is the pure leaf a rule source, validator or exporter stands on.

   The body's fenced ```guard-rule block is the AUTHORITATIVE rule: the same
   fence hive memory entries carry, so a block moves between a memory entry
   and a bundle file unchanged. The frontmatter `guard` block is a derived
   index over it (id, phases, verdict, requires_preds, scope) for filtering without
   reading EDN; `okf-doc->rule` refuses a document where the two disagree.

   OKF obligations honoured here: only `type` is required of a concept;
   unknown keys and unknown types are tolerated (schemas are open, and a
   concept whose type is not \"GuardRule\" is ignored, never rejected); a bare
   `verified` mapping is a one-element list."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            #?(:clj [clojure.edn :as edn] :cljs [cljs.reader :as edn])
            #?(:clj [clojure.pprint :as pp] :cljs [cljs.pprint :as pp])
            [hive-spi.guard.decision :as d]
            [hive-spi.guard.rule :as r]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; MIT License - Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

;;; ===========================================================================
;;; Constants
;;; ===========================================================================

(def okf-version
  "The OKF version this profile targets. A bundle-root index.md declares it
   as `okf_version`."
  "0.2")

(def concept-type
  "The OKF `type` value of a GuardRule concept."
  "GuardRule")

(def fence-lang
  "Info string of the fenced code block holding the rule's EDN."
  "guard-rule")

(def rule-heading
  "The body heading `rule->okf-doc` writes above the rule fence."
  "# Guard rule")

(def memory-source-scheme
  "Prefix of a `sources[].resource` naming a hive memory entry a rule cites."
  "hive-memory:")

(def default-tags
  "Tags `rule->okf-doc` writes when the caller supplies none."
  ["guard-rule"])

;;; ===========================================================================
;;; Schemas
;;; ===========================================================================

(def NonBlank [:and :string [:re #"\S"]])

(def Concept
  "Any OKF concept frontmatter: `type` is the only required key, every other
   key is tolerated."
  (m/schema [:map {:closed false} [:type NonBlank]]))

(def IndexFrontmatter
  "Frontmatter of a bundle-root index.md: at most `okf_version`."
  (m/schema [:map {:closed false} [:okf_version {:optional true} :string]]))

(def GuardBlock
  "The frontmatter `guard` block, derived from the body rule.

     id             string    — rule id without the colon, e.g. \"guard/no-x\"
     phases         [string]  — sorted phase names, e.g. [\"pre-tool\"]
     verdict        string    — allow | warn | ask | deny
     requires_preds [string]  — engine predicates the match names, sorted;
                                [] when the rule needs none
     harnesses      [string]  — optional; absent => every harness
     projects       [string]  — optional; absent => every project
     agent_kinds    [string]  — optional; absent => every agent kind
     enabled        boolean   — optional; written only when false"
  (m/schema
   [:map {:closed false}
    [:id NonBlank]
    [:phases [:vector {:min 1} NonBlank]]
    [:verdict (into [:enum] (map name d/verdict-order))]
    [:requires_preds [:vector NonBlank]]
    [:harnesses {:optional true} [:vector NonBlank]]
    [:projects {:optional true} [:vector :string]]
    [:agent_kinds {:optional true} [:vector NonBlank]]
    [:enabled {:optional true} :boolean]]))

(def ExamplesResult
  "The `:rule/examples` outcome a verification event carries: how many
   :fires and :passes examples were checked and how many failed."
  (m/schema
   [:map {:closed false}
    [:fires nat-int?] [:passes nat-int?] [:failures nat-int?]]))

(def VerifiedEntry
  "One OKF verification event (actor + ISO 8601 instant). A GuardRule
   verification by the examples oracle adds `examples`."
  (m/schema
   [:map {:closed false}
    [:by NonBlank]
    [:at NonBlank]
    [:examples {:optional true} ExamplesResult]]))

(def Verified
  "OKF `verified`: a list of events, or one bare event."
  (m/schema [:or VerifiedEntry [:vector VerifiedEntry]]))

(def Source
  "One OKF `sources` entry; `resource` is required within an entry."
  (m/schema
   [:map {:closed false}
    [:resource NonBlank]
    [:id {:optional true} NonBlank]
    [:title {:optional true} :string]]))

(def Frontmatter
  "Frontmatter of a GuardRule concept."
  (m/schema
   [:map {:closed false}
    [:type [:= concept-type]]
    [:title {:optional true} :string]
    [:description {:optional true} :string]
    [:tags {:optional true} [:vector :string]]
    [:status {:optional true} [:enum "draft" "stable" "deprecated"]]
    [:guard GuardBlock]
    [:verified {:optional true} Verified]
    [:sources {:optional true} [:vector Source]]]))

(def OkfGuardDoc
  "A GuardRule concept document."
  (m/schema [:map [:frontmatter Frontmatter] [:body :string]]))

(defn valid-doc?
  "True if `x` conforms to `OkfGuardDoc`. Pure; never throws."
  [x]
  (try (m/validate OkfGuardDoc x)
       (catch #?(:clj Exception :cljs :default) _invalid-input-is-false false)))

(defn explain-doc
  "Malli explanation of why `x` is not an `OkfGuardDoc`, or nil."
  [x]
  (m/explain OkfGuardDoc x))

;;; ===========================================================================
;;; Pure helpers
;;; ===========================================================================

(defn kw->str
  "Keyword -> its text without the colon (:guard/x -> \"guard/x\")."
  [k]
  (subs (str k) 1))

(defn guard-rule-concept?
  "True when frontmatter `fm` declares the GuardRule type. Concepts of any
   other type are not errors: a consumer skips them."
  [fm]
  (= concept-type (:type fm)))

(defn verified-list
  "OKF `verified` as a vector: a bare mapping becomes a one-element list,
   nil becomes []."
  [v]
  (cond (nil? v) [] (map? v) [v] :else (vec v)))

(defn concept-id
  "OKF concept id of a bundle-relative path: the path without `.md` and
   without a leading slash."
  [path]
  (-> path (str/replace #"^/+" "") (str/replace #"\.md$" "")))

(defn rule-concept-path
  "Bundle-relative path of the file holding `rule`, derived from its id:
   :guard/no-x -> \"guard/no-x.md\"."
  [rule]
  (str (kw->str (:rule/id rule)) ".md"))

(defn requires-preds
  "Sorted vector of the predicate names `rule`'s match asks the engine for."
  [rule]
  (->> [(get-in rule [:rule/match :match/pred])]
       (remove nil?) (map kw->str) distinct sort vec))

(defn guard-block
  "The frontmatter `guard` block derived from `rule`."
  [rule]
  (let [hs (:rule/harnesses rule)
        ps (:rule/projects rule)
        ks (:rule/agent-kinds rule)]
    (cond-> {:id             (kw->str (:rule/id rule))
             :phases         (vec (sort (map name (:rule/phases rule))))
             :verdict        (name (:rule/verdict rule))
             :requires_preds (requires-preds rule)}
      (seq hs)                         (assoc :harnesses (vec (sort (map kw->str hs))))
      (seq ps)                         (assoc :projects (vec (sort ps)))
      (seq ks)                         (assoc :agent_kinds (vec (sort (map kw->str ks))))
      (false? (:rule/enabled? rule))   (assoc :enabled false))))

(defn citation-sources
  "OKF `sources` entries for `rule`'s memory-id citations."
  [rule]
  (mapv (fn [mid] {:id mid :resource (str memory-source-scheme mid)})
        (:rule/citations rule)))

(defn- merge-sources [derived extra]
  (let [ids (set (keep :id extra))]
    (into (vec (remove #(contains? ids (:id %)) derived)) extra)))

(defn- first-sentence [s]
  (let [line (first (str/split-lines (str/trim s)))
        sent (or (second (re-find #"^(.*?[.;!?])(\s|$)" line)) line)]
    (if (> (count sent) 160) (str (subs sent 0 157) "...") sent)))

(def rule-key-order
  "Key order of the rendered rule EDN; keys not listed follow, sorted."
  [:rule/id :rule/phases :rule/harnesses :rule/projects :rule/agent-kinds
   :rule/match :rule/verdict :rule/enabled? :rule/examples :rule/reason
   :rule/citations])

(defn- ordered-map
  "Array map of `m` with `order` keys first, the rest sorted by their text."
  [m order]
  (let [known (filter #(contains? m %) order)
        rest* (sort-by str (remove (set order) (keys m)))]
    (apply array-map (mapcat (fn [k] [k (get m k)]) (concat known rest*)))))

(defn canonical-rule
  "`rule` with keys whose value equals `r/default-rule` removed and keys put
   in `rule-key-order`, the match spec sorted. `r/guard-rule` restores the
   removed defaults, so the canonical form denotes the same rule."
  [rule]
  (let [stripped (reduce-kv (fn [acc k dv]
                              (if (and (contains? acc k) (= dv (get acc k)))
                                (dissoc acc k)
                                acc))
                            rule r/default-rule)]
    (-> stripped
        (cond-> (map? (:rule/match stripped))
          (update :rule/match ordered-map []))
        (ordered-map rule-key-order))))

(defn render-rule-edn
  "The rule in canonical form (`canonical-rule`) as pretty-printed EDN text,
   no namespace-map syntax, ending in a newline. Deterministic for equal
   rules, so a bundle file diffs only when the rule changes."
  [rule]
  (binding [*print-namespace-maps* false]
    (with-out-str (pp/pprint (canonical-rule rule)))))

(defn render-body
  "Markdown body: `prose` (may be blank), then `rule-heading` and the rule
   fence."
  [prose rule]
  (str (when-not (str/blank? prose) (str (str/trim prose) "\n\n"))
       rule-heading "\n\n"
       "```" fence-lang "\n"
       (render-rule-edn rule)
       "```\n"))

(def ^:private fence-re
  #"(?m)^```guard-rule[ \t]*\r?\n([\s\S]*?)^```[ \t]*$")

(defn extract-rule-edn
  "EDN text of the first ```guard-rule fence in `body`, or nil."
  [body]
  (when (string? body) (second (re-find fence-re body))))

(defn body-prose
  "The prose `rule->okf-doc` wrote ahead of `rule-heading`, trimmed; for a
   hand-authored body, everything before the rule fence."
  [body]
  (let [i (or (str/index-of body (str rule-heading "\n"))
              (str/index-of body (str "```" fence-lang)))]
    (str/trim (if i (subs body 0 i) body))))

;;; ===========================================================================
;;; The two directions
;;; ===========================================================================

(defn rule->okf-doc
  "GuardRule + prose -> OkfGuardDoc. Pure.

   `prose` is either a markdown string or an opts map:
     {:prose       markdown placed ahead of the rule (the human definition)
      :title       default: the rule id
      :description default: first sentence of :rule/reason
      :tags        default: `default-tags`
      :status      draft | stable | deprecated (absent => stable)
      :verified    VerifiedEntry or vector of them, e.g. examples results
      :sources     extra Source entries, merged after the citation sources
      :frontmatter extra producer keys, merged first (profile keys win)}

   FAIL-LOUD: throws ex-info {:error :guard/invalid-rule} for an invalid
   rule, so an unloadable rule is never exported."
  ([rule] (rule->okf-doc rule {}))
  ([rule prose]
   (let [rule (r/guard-rule rule)
         opts (if (map? prose) prose {:prose prose})
         srcs (merge-sources (citation-sources rule) (:sources opts))
         fm   (cond-> (merge (:frontmatter opts)
                             {:type        concept-type
                              :title       (or (:title opts) (kw->str (:rule/id rule)))
                              :description (or (:description opts)
                                               (first-sentence (:rule/reason rule)))
                              :tags        (vec (or (:tags opts) default-tags))
                              :guard       (guard-block rule)})
                (:status opts)   (assoc :status (:status opts))
                (:verified opts) (assoc :verified (:verified opts))
                (seq srcs)       (assoc :sources srcs))]
     {:frontmatter fm
      :body        (render-body (:prose opts) rule)})))

(defn- fail [error msg data]
  (throw (ex-info msg (assoc data :error error))))

(defn- guard-block-disagreement
  "Differences between a frontmatter `guard` block and the one derived from
   `rule`. Absent `enabled` reads as true; an absent or empty list
   (`harnesses`, `projects`, `agent_kinds`, `requires_preds`) reads as none;
   list order is ignored."
  [fm-block rule]
  (let [derived (guard-block rule)
        norm    (fn [b k]
                  (let [v (get b k)]
                    (cond (= k :enabled) (not (false? v))
                          (sequential? v) (not-empty (vec (sort (map str v))))
                          :else           (some-> v str))))]
    (seq (for [k [:id :phases :verdict :requires_preds :harnesses :projects
                  :agent_kinds :enabled]
               :let [a (norm fm-block k) b (norm derived k)]
               :when (not= a b)]
           {:key k :frontmatter (get fm-block k) :rule (get derived k)}))))

(def ^:private fence-open-re #"(?m)^```guard-rule[ \t]*$")

(defn- fenced-forms
  "Every EDN form in fence text `text`, or nil when a stray closing delimiter
   ends the reading early. The newline keeps a trailing comment from hiding
   the end marker."
  [text]
  (let [forms (edn/read-string (str "[" text "\n" ::end "]"))]
    (when (= ::end (peek forms)) (pop forms))))

(defn- body-rule-map
  "The one rule map of `body`, unvalidated. Throws :okf/missing-rule or
   :okf/multiple-rules, with `guard` (the frontmatter block) in the data."
  [body guard]
  (let [text    (or (extract-rule-edn body)
                    (fail :okf/missing-rule "No ```guard-rule fence in the body"
                          {:guard guard}))
        fences  (count (re-seq fence-open-re body))
        _       (when (> fences 1)
                  (fail :okf/multiple-rules "A GuardRule document holds exactly one guard-rule fence"
                        {:guard guard :fences fences}))
        forms   (fenced-forms text)]
    (when-not (and (= 1 (count forms)) (map? (first forms)))
      (fail :okf/multiple-rules "A guard-rule fence holds exactly one rule map"
            {:guard guard :forms (count forms)}))
    (first forms)))

(defn okf-doc->rule
  "OkfGuardDoc -> validated GuardRule. Pure.

   Frontmatter keys may be keywords or strings (whatever the YAML codec
   produced). The rule is read from the body's ```guard-rule fence. The body
   must have exactly one such fence, holding exactly one rule map; comments
   around the map are fine.

   FAIL-LOUD, ex-info :error one of
     :okf/not-a-guard-rule  — `type` is not GuardRule (callers skip these)
     :okf/invalid-doc       — frontmatter does not conform (explanation)
     :okf/missing-rule      — no ```guard-rule fence in the body
     :okf/multiple-rules    — a second ```guard-rule fence, or a fence whose
                              content is not exactly one map (a second form,
                              a vector of rules, nothing)
     :okf/guard-mismatch    — frontmatter `guard` disagrees with the rule
     :guard/invalid-rule    — the fenced rule is not a GuardRule"
  [doc]
  (let [fm  (walk/keywordize-keys (:frontmatter doc))
        doc (assoc doc :frontmatter fm)]
    (when-not (guard-rule-concept? fm)
      (fail :okf/not-a-guard-rule "OKF concept is not a GuardRule" {:type (:type fm)}))
    (when-not (valid-doc? doc)
      (fail :okf/invalid-doc "Invalid OKF GuardRule document"
            {:explanation (explain-doc doc)}))
    (let [rule (r/guard-rule (body-rule-map (:body doc) (:guard fm)))]
      (when-let [diffs (guard-block-disagreement (:guard fm) rule)]
        (fail :okf/guard-mismatch "Frontmatter guard block disagrees with the rule"
              {:rule-id (:rule/id rule) :diffs (vec diffs)}))
      rule)))

;;; ===========================================================================
;;; Bundle files
;;; ===========================================================================

(def index-frontmatter
  "Frontmatter of a bundle-root index.md for a GuardRule pack."
  {:okf_version okf-version})

(defn index-entry
  "One index.md list line for `doc` stored at bundle-relative `path`."
  [path doc]
  (let [fm (:frontmatter doc)]
    (str "* [" (:title fm) "](/" (str/replace path #"^/+" "") ")"
         (when-let [d (:description fm)] (str " - " d)))))

;;; ===========================================================================
;;; Contracts
;;; ===========================================================================

(def DocOpts
  "The opts map `rule->okf-doc` reads (see its docstring)."
  [:map {:closed false}
   [:prose {:optional true} [:maybe :string]]
   [:title {:optional true} :string]
   [:description {:optional true} :string]
   [:tags {:optional true} [:sequential :string]]
   [:status {:optional true} [:enum "draft" "stable" "deprecated"]]
   [:verified {:optional true} Verified]
   [:sources {:optional true} [:vector Source]]
   [:frontmatter {:optional true} [:map-of :keyword :any]]])

(def DerivedDoc
  "What `rule->okf-doc` guarantees whatever extra frontmatter it merges: the
   profile keys it writes itself win. A full `OkfGuardDoc` for clean opts."
  [:map
   [:frontmatter [:map {:closed false}
                  [:type [:= concept-type]]
                  [:title :string]
                  [:description :string]
                  [:tags [:vector :string]]
                  [:guard GuardBlock]]]
   [:body :string]])

(m/=> valid-doc? [:=> [:cat :any] :boolean])
(tc/ann-op valid-doc?)
(m/=> explain-doc [:=> [:cat :any] [:maybe :map]])
(tc/ann-op explain-doc)
(m/=> kw->str [:=> [:cat :keyword] :string])
(tc/ann-op kw->str)
(m/=> guard-rule-concept? [:=> [:cat [:maybe :map]] :boolean])
(tc/ann-op guard-rule-concept?)
(m/=> verified-list [:=> [:cat [:maybe [:or :map [:sequential :map]]]] [:vector :map]])
(tc/ann-op verified-list)
(m/=> concept-id [:=> [:cat :string] :string])
(tc/ann-op concept-id)
(m/=> rule-concept-path [:=> [:cat [:map [:rule/id :keyword]]] [:re #"^.+\.md$"]])
(tc/ann-op rule-concept-path)
(m/=> requires-preds [:=> [:cat [:maybe :map]] [:vector :string]])
(tc/ann-op requires-preds)
(m/=> guard-block [:=> [:cat r/GuardRule] GuardBlock])
(tc/ann-op guard-block)
(m/=> citation-sources [:=> [:cat r/GuardRule] [:vector Source]])
(tc/ann-op citation-sources)
(m/=> canonical-rule [:=> [:cat :map] :map])
(tc/ann-op canonical-rule)
(m/=> render-rule-edn [:=> [:cat :map] [:string {:min 3}]])
(tc/ann-op render-rule-edn)
(m/=> render-body [:=> [:cat [:maybe :string] :map] :string])
(tc/ann-op render-body)
(m/=> extract-rule-edn [:=> [:cat :any] [:maybe :string]])
(tc/ann-op extract-rule-edn)
(m/=> body-prose [:=> [:cat :string] :string])
(tc/ann-op body-prose)
(m/=> rule->okf-doc [:function
                     [:=> [:cat :map] DerivedDoc]
                     [:=> [:cat :map [:maybe [:or :string DocOpts]]] DerivedDoc]])
(tc/ann-op rule->okf-doc)
(m/=> okf-doc->rule [:=> [:cat :map] r/GuardRule])
(tc/ann-op okf-doc->rule)
(m/=> index-entry [:=> [:cat :string [:map [:frontmatter :map]]] [:re #"^\* \[.*$"]])
(tc/ann-op index-entry)
