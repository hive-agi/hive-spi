(ns hive-spi.tool.contract
  "What an MCP tool tells a client beside its inputSchema: a `:title`, the
   ToolAnnotations hints (`:annotations`), and the shape of a structured
   result. The contract lives here so hive-mcp, the addons and the bridges
   (bb-mcp) read one definition.

   Two open extension points, both multimethods, so the owner of a root
   registers its own case next to its own code and no table in a host names
   another repository's tools:

     (defmethod tool-presentation \"fs\" [_]
       {:title \"Filesystem\"
        :annotations {:destructiveHint true :openWorldHint false}})

     (defmethod result-contract [\"kanban\" \"get\"] [_ _]
       [:map [:id :string] [:title :string]])

   `presentation` and `presented` merge a tool map's own :title and
   :annotations over the registered presentation, hint by hint, and drop
   anything malformed, so a client never receives a hint that is not a
   boolean or a title that is not text. A hint under both a string key and a
   keyword key resolves to the keyword key's well-formed value.

   The hints describe a root as a whole. A root dispatches many commands and
   addons contribute more at run time, so a hint is stated for a root only
   when it holds for every one of its commands, addon contributions
   included (`root-annotations`): no command-dispatch root claims
   readOnlyHint, and destructiveHint false only where no command deletes or
   overwrites."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [malli.json-schema :as mjs]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

;; =============================================================================
;; Schemas
;; =============================================================================

(def hint-keys
  "The boolean hints of MCP ToolAnnotations."
  [:readOnlyHint :destructiveHint :idempotentHint :openWorldHint])

(def ToolAnnotations
  "MCP ToolAnnotations: the four boolean hints and a text title, all optional."
  [:map
   [:readOnlyHint {:optional true} :boolean]
   [:destructiveHint {:optional true} :boolean]
   [:idempotentHint {:optional true} :boolean]
   [:openWorldHint {:optional true} :boolean]
   [:title {:optional true} [:string {:min 1}]]])

(def Presentation
  "The presentation keys a client receives; both optional."
  [:map
   [:title {:optional true} [:string {:min 1}]]
   [:annotations {:optional true} ToolAnnotations]])

(def ResultContract
  "An MCP outputSchema: a JSON Schema whose root is an object, as the spec
   requires of structuredContent."
  [:map
   [:type [:= "object"]]
   [:properties {:optional true} :map]
   [:required {:optional true} [:sequential :any]]])

(def Table
  "A fixed presentation table, tool name -> presentation; what `presentation`
   reads in place of the `tool-presentation` multimethod when given one."
  [:map-of :string :map])

;; =============================================================================
;; Extension points
;; =============================================================================

(defmulti tool-presentation
  "The registered presentation of the root named `tool-name`, a map
   {:title .. :annotations ..}; nil when none is registered. The owner of
   the root adds a method; a tool map's own keys still win over it."
  (fn [tool-name] tool-name))

(defmethod tool-presentation :default [_] nil)

(defmulti result-contract
  "The malli schema of the structured result of `command` on root `tool`,
   dispatched on [tool command]; nil (the default) when that command
   declares no structured result. Its root must be a map, so the derived
   `output-schema` is a JSON object schema."
  (fn [tool command] [tool command]))

(defmethod result-contract :default [_ _] nil)

;; =============================================================================
;; Pure functions
;; =============================================================================

(defn- text
  "`v` when it is a non-blank string, else nil."
  [v]
  (when (and (string? v) (not (str/blank? v))) v))

(defn- hint-entry
  "[k v] when `k` names a hint (or the title) and `v` is well formed for it."
  [[k v]]
  (when (or (keyword? k) (string? k) (symbol? k))
    (let [k (keyword (name k))]
      (cond
        (and (some #{k} hint-keys) (boolean? v)) [k v]
        (and (= :title k) (text v)) [k v]))))

(defn hints
  "The well-formed part of an annotations value: boolean hints and a text
   title, under keyword keys; nil when nothing is left. A hint given under
   both a string (or symbol) key and a keyword key takes the keyword key's
   well-formed value."
  [annotations]
  (when (map? annotations)
    (not-empty
     (into {}
           (keep hint-entry)
           (sort-by (fn [[k _]] (if (keyword? k) 1 0)) annotations)))))

(defn- presentation-over
  "The tool's own well-formed keys over the `known` presentation."
  [known tool]
  (let [title (or (text (:title tool)) (text (:title known)))
        annotations (hints (merge (hints (:annotations known))
                                  (hints (:annotations tool))))]
    (cond-> {}
      title (assoc :title title)
      annotations (assoc :annotations annotations))))

(defn presentation
  "The presentation of `tool`: its own :title and :annotations over the
   registered presentation of its name, hint by hint. The 1-arity reads the
   `tool-presentation` multimethod; the 2-arity reads the fixed `table`
   instead. Pure over the registered methods; {} when there is nothing to say."
  ([tool]
   (presentation-over (tool-presentation (:name tool)) tool))
  ([table tool]
   (presentation-over (get table (:name tool)) tool)))

(defn presented
  "`tool` carrying exactly its `presentation`: :title and :annotations are
   set to the well-formed values, or removed when there are none. Every
   other key is untouched."
  ([tool] (merge (dissoc tool :title :annotations) (presentation tool)))
  ([table tool] (merge (dissoc tool :title :annotations) (presentation table tool))))

(defn root-annotations
  "The hints a root may state, given the annotations of each of its
   commands (addon contributions included): a hint is kept only when every
   command states it, well formed, with the same value. No commands, no
   hints."
  [command-annotations]
  (let [all (map #(or (hints %) {}) command-annotations)]
    (if (empty? all)
      {}
      (into {}
            (keep (fn [k]
                    (let [vs (map #(get % k ::absent) all)]
                      (when (and (apply = vs) (boolean? (first vs)))
                        [k (first vs)]))))
            hint-keys))))

(defn output-schema
  "The outputSchema of `command` on root `tool`: the JSON Schema derived
   from its `result-contract`, or nil when it declares none."
  [tool command]
  (when-let [schema (result-contract tool command)]
    (mjs/transform schema)))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> hints [:=> [:cat :any] [:maybe ToolAnnotations]])
(tc/ann-op hints)
(m/=> presentation
      [:function
       [:=> [:cat [:maybe :map]] Presentation]
       [:=> [:cat Table [:maybe :map]] Presentation]])
(tc/ann-op presentation)
(m/=> presented
      [:function
       [:=> [:cat :map] :map]
       [:=> [:cat Table :map] :map]])
(tc/ann-op presented)
(m/=> root-annotations [:=> [:cat [:sequential :any]] ToolAnnotations])
(tc/ann-op root-annotations)
(m/=> output-schema [:=> [:cat :string :string] [:maybe :map]])
(tc/ann-op output-schema)
