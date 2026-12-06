(ns hive-spi.text-test
  "truncate and truncate-to-budget against the copies they replace:
   hive-agent context.core (string), hive-knowledge agent.budget (map),
   hive-knowledge crystal.prompt-format truncate, hive-agent bb-agentic and
   hive-mcp agent.error-summary (ellipsis)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-spi.text :as text]))

;; SPDX-License-Identifier: MIT

;; Verbatim copies, argument order as in their repositories.
(defn- ref-agent-budget [s token-budget]
  (let [max-chars (* token-budget 4)]
    (if (<= (count s) max-chars) s (subs s 0 max-chars))))

(defn- ref-knowledge-estimate [text]
  (if (and text (pos? (count text)))
    (long (Math/ceil (/ (double (count text)) 4)))
    0))

(defn- ref-knowledge-budget [text token-budget]
  (let [text (or text "")
        max-chars (* (long token-budget) 4)]
    (if (<= (count text) max-chars)
      {:content text :tokens (ref-knowledge-estimate text) :truncated? false}
      {:content (subs text 0 max-chars) :tokens token-budget :truncated? true})))

(defn- ref-prompt-format [s max-len]
  (let [s (str s)] (subs s 0 (min max-len (count s)))))

(defn- ref-error-summary [n s]
  (let [s (str s)] (if (<= (count s) n) s (str (subs s 0 n) "…"))))

(def ^:private samples
  [nil "" "a" "abcd" "abcde" "hello world, this is a longer text" (apply str (repeat 50 "xy"))])

(deftest estimate-tokens-matches-the-copies
  (doseq [s samples]
    (is (= (ref-knowledge-estimate s) (text/estimate-tokens s)) (pr-str s)))
  (is (= 3 (text/estimate-tokens "abcdef" 2))))

(deftest truncate-matches-the-copies
  (doseq [s samples, n [0 1 4 5 10]]
    (testing [s n]
      (is (= (ref-prompt-format s n) (text/truncate s n)))
      (is (= (ref-error-summary n s) (text/truncate s n {:ellipsis "…"}))))))

(deftest truncate-edges
  (is (= "" (text/truncate "abc" -3)) "a negative length is 0")
  (is (= "42" (text/truncate 42 5)) "a non-string is str'd")
  (is (= "ab..." (text/truncate "abcdef" 2 {:ellipsis "..."})))
  (is (= "ab" (text/truncate "ab" 2 {:ellipsis "..."})) "no marker when nothing was cut"))

(deftest truncate-to-budget-is-the-knowledge-shape
  (doseq [s samples, b [0 1 2 3 100]]
    (testing [s b]
      (is (= (ref-knowledge-budget s b) (text/truncate-to-budget s b))))))

(deftest truncate-to-budget-content-is-the-agent-string
  (doseq [s (remove nil? samples), b [0 1 2 3 100]]
    (is (= (ref-agent-budget s b) (:content (text/truncate-to-budget s b))))))

(deftest truncate-to-budget-options
  (is (= {:content "abcd…" :tokens 2 :truncated? true}
         (text/truncate-to-budget "abcdefgh" 2 {:chars-per-token 2 :ellipsis "…"}))))

(hst/deftrifecta-from-schema truncate-never-exceeds-n
  hive-spi.text/truncate
  {:in  [:cat :string [:int {:min 0 :max 40}]]
   :out :string
   :rel (fn [[s n] out]
          (and (<= (count out) n)
               (str/starts-with? s out)
               (= out (if (<= (count s) n) s (subs s 0 n)))))})

(hst/deftrifecta-from-schema truncate-to-budget-fits-the-budget
  hive-spi.text/truncate-to-budget
  {:in  [:cat :string [:int {:min 0 :max 20}]]
   :out text/Budgeted
   :rel (fn [[s b] {:keys [content truncated?]}]
          (and (<= (count content) (* 4 b))
               (= truncated? (> (count s) (* 4 b)))
               (str/starts-with? s content)))})
