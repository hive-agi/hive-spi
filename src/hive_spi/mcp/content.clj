(ns hive-spi.mcp.content
  "MCP text content items, shared by every tool namespace that answers an
   MCP call: `text-result`, `json-result`, `error-result` and the `to-json`
   they encode with.

   The encoding is the one hive-carto handlers.common established, and a
   golden test pins it. `to-json` shapes the data (the faithful step, the
   :notice order) and hands it to hive-spi.json/encode, which writes the
   bytes clojure.data.json wrote (on jsonista since DRY-JSON-2); the
   data.json named below is the behaviour, kept byte for byte:
   - a namespaced keyword or symbol VALUE keeps its namespace on the wire
     (:kg-edge/depends-on -> \"kg-edge/depends-on\"); clojure.data.json alone
     writes only its name. Unqualified values and all map KEYS are left to
     data.json, which writes their name.
   - sets and seqs become JSON arrays.
   - a top-level :notice is encoded first, so a reader meets it first.
   - a value data.json cannot write (a Character, an arbitrary object)
     throws, as it does in every copy this namespace replaces.

   The copies did not all agree. Where they differ, the choice is an option,
   never a silent default change:
     :faithful?     (default true)  false writes namespaced values by name
                                    only, as the hive-knowledge, hive-compose
                                    and hive-mcp copies do.
     :escape-slash? (default true)  false leaves \"/\" unescaped, as
                                    hive-compose does.
     :is-error?     (default false) error-result only: true adds
                                    :isError true to the content item, as
                                    hive-mcp mcp-error and hive-compose do."
  (:require [hive-spi.json :as json]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

(defn faithful-json-value
  "X with every namespaced keyword or symbol VALUE replaced by its
   \"ns/name\" string. Recurses through map values, vectors, sets and seqs
   (sets and seqs come back as vectors). Unqualified keywords and symbols
   and map KEYS are left as they are."
  [x]
  (cond
    (map? x)    (reduce-kv (fn [acc k v] (assoc acc k (faithful-json-value v))) {} x)
    (vector? x) (mapv faithful-json-value x)
    (set? x)    (mapv faithful-json-value x)
    (seq? x)    (mapv faithful-json-value x)
    (and (keyword? x) (namespace x)) (subs (str x) 1)
    (and (symbol? x) (namespace x))  (str x)
    :else x))

(defn- notice-first
  "M with its :notice entry moved to the front, so it is encoded first.
   Any other value is returned unchanged."
  [m]
  (if (and (map? m) (contains? m :notice))
    (apply array-map :notice (:notice m) (mapcat identity (dissoc m :notice)))
    m))

(defn to-json
  "DATA as a JSON string. See the namespace doc for the encoding and the
   :faithful? and :escape-slash? options."
  ([data] (to-json data nil))
  ([data {:keys [faithful? escape-slash?] :or {faithful? true escape-slash? true}}]
   (json/encode (notice-first (if faithful? (faithful-json-value data) data))
                {:escape-slash? escape-slash?})))

(defn json-result
  "An MCP text content item whose text is DATA encoded by `to-json`, a
   string included."
  ([data] (json-result data nil))
  ([data opts] {:type "text" :text (to-json data opts)}))

(defn text-result
  "An MCP text content item. A string is sent as it is; any other value is
   encoded by `to-json`."
  ([data] (text-result data nil))
  ([data opts] {:type "text" :text (if (string? data) data (to-json data opts))}))

(defn error-result
  "An MCP text content item whose text is the JSON object {\"error\": MSG}.

   DETAIL, when it is a map, is merged into that object, so a caller can say
   what to do about the error; :error always wins over a detail key of the
   same name. A DETAIL that is not a map is dropped. OPTS are the `to-json`
   options plus :is-error?, which adds :isError true to the item."
  ([msg] (error-result msg nil nil))
  ([msg detail] (error-result msg detail nil))
  ([msg detail opts]
   (cond-> {:type "text"
            :text (to-json (if (map? detail) (assoc detail :error msg) {:error msg})
                           opts)}
     (:is-error? opts) (assoc :isError true))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def McpTextContent
  "An MCP text content item."
  [:map
   [:type [:= "text"]]
   [:text :string]
   [:isError {:optional true} :boolean]])

(def JsonOpts
  "Options of `to-json` and the result constructors."
  [:maybe [:map
           [:faithful? {:optional true} :boolean]
           [:escape-slash? {:optional true} :boolean]
           [:is-error? {:optional true} :boolean]]])

(def ^:private JsonScalar
  [:or :nil :string :int :boolean :keyword :qualified-keyword :qualified-symbol])

(def ^:private JsonValue
  "A value `to-json` writes: a scalar, or a vector or keyword-keyed map of
   scalars. Kept one level deep and non-recursive on purpose: the typed
   projection (hive-spi.schema.typed) does not follow a recursive :ref."
  [:or JsonScalar
   [:vector {:max 3} JsonScalar]
   [:map-of {:max 3} :keyword JsonScalar]])

(m/=> faithful-json-value [:=> [:cat :any] :any])
(tc/ann-op faithful-json-value)
(m/=> to-json [:function
               [:=> [:cat JsonValue] :string]
               [:=> [:cat JsonValue JsonOpts] :string]])
(tc/ann-op to-json)
(m/=> json-result [:function
                   [:=> [:cat JsonValue] McpTextContent]
                   [:=> [:cat JsonValue JsonOpts] McpTextContent]])
(tc/ann-op json-result)
(m/=> text-result [:function
                   [:=> [:cat JsonValue] McpTextContent]
                   [:=> [:cat JsonValue JsonOpts] McpTextContent]])
(tc/ann-op text-result)
(m/=> error-result [:function
                    [:=> [:cat JsonValue] McpTextContent]
                    [:=> [:cat JsonValue :any] McpTextContent]
                    [:=> [:cat JsonValue :any JsonOpts] McpTextContent]])
(tc/ann-op error-result)
