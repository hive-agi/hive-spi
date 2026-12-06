(ns hive-spi.wire.json
  "JSON text in, Clojure data out: the decoding half of the JSON helpers the
   fleet copies (from-json x4 in hive-knowledge, hive-cloak wiring, hive-git
   forge.api parse-json). The encoding half is hive-spi.mcp.content/to-json;
   it is not repeated here.

   `from-json` is total and answers nil for nothing usable, as every copy
   does: a non-string, a blank string and text that is not JSON all answer
   nil. Object keys become keywords by default (every copy asks for that);
   :key-fn replaces it."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

(defn from-json
  "The data the JSON text S holds, or nil. Never throws.
   OPTS :key-fn turns object keys (default `keyword`)."
  ([s] (from-json s nil))
  ([s {:keys [key-fn] :or {key-fn keyword}}]
   (when (and (string? s) (not (str/blank? s)))
     (try
       (json/read-str s :key-fn key-fn)
       (catch Exception _ nil)))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def FromJsonOpts
  "Options `from-json` reads."
  [:maybe [:map [:key-fn {:optional true} ifn?]]])

(m/=> from-json [:function
                 [:=> [:cat :any] :any]
                 [:=> [:cat :any FromJsonOpts] :any]])
(tc/ann-op from-json)
