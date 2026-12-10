(ns hive-spi.tool.conformance
  "Portable observations of a tool against hive-spi.tool.contract: does the
   presentation a client would receive validate, did the tool map declare
   anything malformed (dropped on the way out), and does a structured result
   conform to the contract its [tool command] declares.

   A structured result for a command that declares no contract does not
   conform: a client is only owed structuredContent the tool advertised."
  (:require [hive-spi.tool.contract :as contract]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

(defn- declared
  "The presentation keys `tool` declares itself, as given."
  [tool]
  (select-keys tool [:title :annotations]))

(defn observe-presentation
  "Observe the presentation of `tool` (through the registered
   `tool-presentation` methods): what a client receives, whether it
   validates, and whether the tool's own keys were already well formed."
  [tool]
  (let [p (contract/presentation tool)
        own (declared tool)
        own-clean (contract/presentation {} tool)]
    {:tool (:name tool)
     :presentation p
     :valid-presentation? (m/validate contract/Presentation p)
     :well-formed-declaration? (= own own-clean)}))

(defn observe-result
  "Observe a structured `result` of `command` on root `tool` against its
   `result-contract`. nil `result` (no structured value) always conforms."
  [tool command result]
  (let [schema (contract/result-contract tool command)
        out (contract/output-schema tool command)]
    {:tool tool
     :command command
     :declared? (some? schema)
     :valid-contract? (or (nil? out) (m/validate contract/ResultContract out))
     :conforms? (cond
                  (nil? result) true
                  (nil? schema) false
                  :else (m/validate schema result))}))

(defn observations
  "Observe each expectation {:tool tool-map :command string :result any}:
   the presentation of the tool map and, when :command is given, its result."
  [expectations]
  (mapv (fn [{:keys [tool command result]}]
          (cond-> (observe-presentation tool)
            command (assoc :result (observe-result (:name tool) command result))))
        expectations))

(defn conformant?
  "True when every observation presents validly and every observed result
   has a valid contract and conforms to it."
  [results]
  (every? (fn [{:keys [valid-presentation? result]}]
            (and valid-presentation?
                 (or (nil? result)
                     (and (:valid-contract? result) (:conforms? result)))))
          results))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ResultObservation
  [:map
   [:tool :string]
   [:command :string]
   [:declared? :boolean]
   [:valid-contract? :boolean]
   [:conforms? :boolean]])

(def PresentationObservation
  [:map
   [:tool :any]
   [:presentation contract/Presentation]
   [:valid-presentation? :boolean]
   [:well-formed-declaration? :boolean]
   [:result {:optional true} ResultObservation]])

(def Expectation
  [:map
   [:tool :map]
   [:command {:optional true} :string]
   [:result {:optional true} :any]])

(m/=> observe-presentation [:=> [:cat :map] PresentationObservation])
(tc/ann-op observe-presentation)
(m/=> observe-result [:=> [:cat :string :string :any] ResultObservation])
(tc/ann-op observe-result)
(m/=> observations [:=> [:cat [:sequential Expectation]] [:vector PresentationObservation]])
(tc/ann-op observations)
(m/=> conformant? [:=> [:cat [:sequential [:maybe :map]]] :boolean])
(tc/ann-op conformant?)
