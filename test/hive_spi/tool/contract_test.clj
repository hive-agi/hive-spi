(ns hive-spi.tool.contract-test
  "A tool's title and ToolAnnotations hints: what a tool map and a registered
   presentation give together, that nothing malformed reaches a client, that
   the multimethod extension point and a fixed table answer alike, that a
   root states only the hints every command holds, and that a result
   contract derives an object outputSchema.

   The golden cases, the oracle and the mutations were moved from hive-mcp
   branch feat/mcp-tool-hints (PR #784, test/hive_mcp/tools/presentation_test.clj).
   The oracle now states the rule for a hint given under both a string key
   and a keyword key: the keyword key's well-formed value wins."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-spi.tool.contract :as contract]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]))

;; SPDX-License-Identifier: MIT

(def ^:private table
  "A fixed table, so the golden snapshot does not move with any registration."
  {"fs"  {:title "Filesystem"
          :annotations {:destructiveHint true :openWorldHint false}}
   "web" {:title "Web fetch and search"
          :annotations {:destructiveHint false :openWorldHint true}}})

(defn presented-view
  "Subject: the presentation of `tool` under the fixed table, beside the tool."
  [tool]
  {:tool tool :presentation (contract/presentation table tool)})

(def ^:private hint-names
  #{:readOnlyHint :destructiveHint :idempotentHint :openWorldHint})

(defn- well-formed?
  [k v]
  (if (= :title k)
    (and (string? v) (seq (.trim ^String v)))
    (and (hint-names k) (boolean? v))))

(defn- well-formed-hints
  "The oracle's reading of an annotations value: for each hint and the
   title, the keyword key's value when it is well formed, else the string
   key's value when that is."
  [annotations]
  (when (map? annotations)
    (into {}
          (keep (fn [k]
                  (let [kv (get annotations k ::absent)
                        sv (get annotations (name k) ::absent)]
                    (cond
                      (well-formed? k kv) [k kv]
                      (well-formed? k sv) [k sv]))))
          (conj hint-names :title))))

(defn- presentation-oracle
  "The rule written out: the tool's own well-formed title, else the table's;
   the table's hints with the tool's own well-formed hints over them."
  [tool]
  (let [known (get table (:name tool))
        own-title (:title tool)
        title (if (and (string? own-title) (seq (.trim ^String own-title)))
                own-title
                (:title known))
        hints (merge (:annotations known) (well-formed-hints (:annotations tool)))]
    (cond-> {}
      title (assoc :title title)
      (seq hints) (assoc :annotations hints))))

(def ^:private gen-hint-value
  (gen/one-of [gen/boolean (gen/elements [nil "true" 1 :yes])]))

(def ^:private gen-annotations
  (gen/one-of
   [(gen/return nil)
    (gen/elements ["not a map" 7 []])
    (gen/map (gen/elements [:readOnlyHint :destructiveHint :idempotentHint :openWorldHint
                            "readOnlyHint" "openWorldHint" :title :madeUpHint])
             gen-hint-value
             {:max-elements 4})]))

(def ^:private gen-tool
  (gen/let [name (gen/elements ["fs" "web" "unknown_tool"])
            title (gen/elements [nil "" "  " "Own title" 42])
            annotations gen-annotations]
    (cond-> {:name name :description "d" :inputSchema {:type "object"}}
      (some? title) (assoc :title title)
      (some? annotations) (assoc :annotations annotations))))

(deftrifecta tool-presentation
  #'presented-view
  {:golden-path "test/golden/hive_spi/tool/presentation.edn"
   :cases {:known-root {:name "fs"}
           :another-known-root {:name "web"}
           :unknown-tool {:name "unknown_tool"}
           :own-title-wins {:name "fs" :title "Files"}
           :blank-own-title-yields {:name "fs" :title "  "}
           :own-hint-over-the-table {:name "fs" :annotations {:destructiveHint false}}
           :own-hint-added {:name "web" :annotations {:readOnlyHint true}}
           :string-keyed-hints {:name "unknown_tool" :annotations {"readOnlyHint" true}}
           :a-hint-that-is-not-boolean {:name "unknown_tool" :annotations {:readOnlyHint "true"}}
           :an-unknown-hint {:name "unknown_tool" :annotations {:madeUpHint true}}
           :annotations-not-a-map {:name "fs" :annotations "read only"}
           :an-addon-root-of-its-own {:name "observe" :title "Observability"
                                      :annotations {:readOnlyHint true :openWorldHint true}}}
   :gen gen-tool
   :pred (fn [{:keys [tool presentation]}]
           (and (m/validate contract/Presentation presentation)
                (= presentation (presentation-oracle tool))))
   :mutations [["the-table-wins-over-the-tool"
                (fn [tool]
                  {:tool tool
                   :presentation (contract/presentation
                                  table (merge tool (select-keys (get table (:name tool))
                                                                 [:title :annotations])))})]
               ["the-table-is-ignored"
                (fn [tool]
                  {:tool tool :presentation (contract/presentation {} tool)})]
               ["malformed-hints-pass-through"
                (fn [tool]
                  {:tool tool
                   :presentation (merge (contract/presentation table tool)
                                        (when (map? (:annotations tool))
                                          {:annotations (merge (get-in table [(:name tool) :annotations])
                                                               (:annotations tool))}))})]
               ["nothing-is-presented"
                (fn [tool] {:tool tool :presentation {}})]]})

(deftest a-hint-under-both-key-kinds-takes-the-keyword-key
  (testing "both well formed: the keyword key wins, whatever the map order"
    (is (= {:readOnlyHint true}
           (contract/hints (array-map :readOnlyHint true "readOnlyHint" false))
           (contract/hints (array-map "readOnlyHint" false :readOnlyHint true))))
    (is (= {:readOnlyHint true}
           (contract/hints (hash-map :readOnlyHint true "readOnlyHint" false)))))
  (testing "a malformed keyword value leaves the well-formed string value"
    (is (= {:openWorldHint false}
           (contract/hints {:openWorldHint "no" "openWorldHint" false})))))

(deftest presented-sets-or-removes-only-the-two-keys
  (testing "a known root gains its title and hints; every other key is untouched"
    (let [tool {:name "fs" :description "d" :inputSchema {:type "object"} :handler identity
                :outputSchema {:type "object"}}]
      (is (= (merge tool (get table "fs")) (contract/presented table tool)))))
  (testing "malformed keys are removed, not passed on"
    (is (= {:name "unknown_tool"}
           (contract/presented table {:name "unknown_tool" :title 42
                                      :annotations {:readOnlyHint "yes"}})))))

;; =============================================================================
;; The extension point
;; =============================================================================

(def ^:private registered
  "Roots this test registers through the multimethods, under names no real
   root uses, removed again after each test."
  {"contract-test/fs"  (get table "fs")
   "contract-test/web" (get table "web")})

(defn- with-registrations [f]
  (doseq [[tool-name p] registered]
    (defmethod contract/tool-presentation tool-name [_] p))
  (defmethod contract/result-contract ["contract-test/fs" "stat"] [_ _]
    [:map [:path :string] [:size :int]])
  (try (f)
       (finally
         (doseq [tool-name (keys registered)]
           (remove-method contract/tool-presentation tool-name))
         (remove-method contract/result-contract ["contract-test/fs" "stat"]))))

(use-fixtures :each with-registrations)

(deftest the-multimethod-answers-as-the-table-does
  (let [result (tc/quick-check
                200
                (prop/for-all [tool gen-tool]
                  (let [tool' (update tool :name #(str "contract-test/" %))]
                    (= (contract/presentation registered tool')
                       (contract/presentation tool')))))]
    (is (:pass? result) (pr-str (:shrunk result)))))

(deftest the-default-reads-only-the-tool-map
  (testing "an unregistered root presents exactly its own well-formed keys"
    (is (nil? (contract/tool-presentation "contract-test/none")))
    (is (= {:title "Observability" :annotations {:readOnlyHint true}}
           (contract/presentation {:name "contract-test/none" :title "Observability"
                                   :annotations {:readOnlyHint true :madeUpHint 1}}))))
  (testing "a registered root's hints are the base the tool map overrides"
    (is (= {:title "Filesystem" :annotations {:destructiveHint false :openWorldHint false}}
           (contract/presentation {:name "contract-test/fs"
                                   :annotations {:destructiveHint false}})))
    (is (= (merge {:name "contract-test/fs"} (get table "fs"))
           (contract/presented {:name "contract-test/fs"})))))

(deftest result-contract-dispatches-on-tool-and-command
  (is (nil? (contract/result-contract "contract-test/fs" "rm")) "default nil")
  (is (nil? (contract/output-schema "contract-test/fs" "rm")))
  (let [out (contract/output-schema "contract-test/fs" "stat")]
    (is (m/validate contract/ResultContract out))
    (is (= {:type "object"
            :properties {:path {:type "string"} :size {:type "integer"}}
            :required [:path :size]}
           out))))

;; =============================================================================
;; A root states only what every command holds
;; =============================================================================

(defn- root-oracle
  "Each hint whose well-formed value is the same boolean on every command."
  [commands]
  (let [hs (map #(or (well-formed-hints %) {}) commands)]
    (if (empty? hs)
      {}
      (into {}
            (keep (fn [k]
                    (let [vs (set (map #(get % k ::absent) hs))]
                      (when (and (= 1 (count vs)) (boolean? (first vs)))
                        [k (first vs)]))))
            hint-names))))

(deftrifecta root-annotations-hold-for-every-command
  hive-spi.tool.contract/root-annotations
  {:golden-path "test/golden/hive_spi/tool/root_annotations.edn"
   :cases {:no-commands []
           :one-read-only-command [{:readOnlyHint true :openWorldHint false}]
           :a-reader-and-a-writer [{:readOnlyHint true :destructiveHint false}
                                   {:readOnlyHint false :destructiveHint true}]
           :an-addon-command-says-nothing [{:readOnlyHint true :openWorldHint true}
                                           {:openWorldHint true}]
           :agreeing-commands [{:destructiveHint false :openWorldHint true}
                               {"destructiveHint" false :openWorldHint true}]
           :malformed-command [{:readOnlyHint true} "not a map"]}
   :gen (gen/vector (gen/one-of [gen-annotations
                                 (gen/map (gen/elements [:readOnlyHint :destructiveHint])
                                          gen/boolean)])
                    0 5)
   :pred (fn [out] (and (m/validate contract/ToolAnnotations out)
                        (not (contains? out :title))))
   :mutations [["first-command-speaks-for-the-root"
                (fn [cmds] (or (contract/hints (first cmds)) {}))]
               ["any-command-claims-read-only"
                (fn [cmds] (if (some #(true? (:readOnlyHint %)) cmds)
                             {:readOnlyHint true}
                             (contract/root-annotations cmds)))]
               ["nothing-is-stated"
                (fn [_] {})]]})

(deftest root-annotations-match-the-oracle
  (let [gen-cmds (gen/vector (gen/one-of [gen-annotations
                                          (gen/map (gen/elements [:readOnlyHint :destructiveHint
                                                                  "readOnlyHint"])
                                                   gen/boolean)])
                             0 5)
        result (tc/quick-check
                300
                (prop/for-all [cmds gen-cmds]
                  (let [out (contract/root-annotations cmds)]
                    (and (m/validate contract/ToolAnnotations out)
                         (= (root-oracle cmds) out)))))]
    (is (:pass? result) (pr-str (:shrunk result)))))
