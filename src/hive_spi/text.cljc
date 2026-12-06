(ns hive-spi.text
  "Cutting text to a length or a token budget: one definition for the
   truncate / truncate-str / truncate-to-budget copies across hive-agent,
   hive-knowledge and hive-mcp.

   Decisions, each taken from the copies:
   - The string comes FIRST: (truncate s n), as clojure.core/subs and three
     of the five truncate copies have it.
   - Anything is coerced with `str` first (nil -> \"\"), so the answer is
     always a string.
   - truncate appends nothing by default; {:ellipsis \"…\"} appends the
     marker AFTER the n kept characters, as the copies that mark do (the
     answer is then n + 1 characters long).
   - A token is estimated as 4 characters, rounded up (both copies of
     estimate-tokens); :chars-per-token overrides it.
   - truncate-to-budget answers ONE shape, the map the hive-knowledge copy
     answers: {:content string :tokens n :truncated? bool}. A caller that
     wanted the bare string (the hive-agent copy) takes :content."
  (:require [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

(def default-chars-per-token
  "Characters per token in the estimate: the common English-text heuristic."
  4)

(defn estimate-tokens
  "The estimated token count of S: its length divided by CHARS-PER-TOKEN
   (default 4), rounded up. nil and the empty string are 0."
  ([s] (estimate-tokens s default-chars-per-token))
  ([s chars-per-token]
   (let [n (count (str s))]
     (if (zero? n)
       0
       (long (Math/ceil (/ (double n) (double chars-per-token))))))))

(defn truncate
  "S (coerced with `str`) cut to its first N characters. When it was cut and
   OPTS has :ellipsis, that marker is appended after the N characters.
   A negative N is 0."
  ([s n] (truncate s n nil))
  ([s n {:keys [ellipsis]}]
   (let [s (str s)
         n (max 0 (long n))]
     (if (<= (count s) n)
       s
       (str (subs s 0 n) ellipsis)))))

(defn truncate-to-budget
  "S cut to fit TOKEN-BUDGET tokens (budget * chars-per-token characters).
   Answers {:content string :tokens n :truncated? bool}: :tokens is the
   estimate of an uncut S and the budget of a cut one.
   OPTS: :chars-per-token (default 4), :ellipsis (as in `truncate`)."
  ([s token-budget] (truncate-to-budget s token-budget nil))
  ([s token-budget {:keys [chars-per-token ellipsis]
                    :or   {chars-per-token default-chars-per-token}}]
   (let [s         (str s)
         budget    (max 0 (long token-budget))
         max-chars (* budget (long chars-per-token))]
     (if (<= (count s) max-chars)
       {:content s :tokens (estimate-tokens s chars-per-token) :truncated? false}
       {:content (truncate s max-chars {:ellipsis ellipsis})
        :tokens budget
        :truncated? true}))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def TruncateOpts
  "Options `truncate` reads."
  [:maybe [:map [:ellipsis {:optional true} [:maybe :string]]]])

(def BudgetOpts
  "Options `truncate-to-budget` reads."
  [:maybe [:map
           [:chars-per-token {:optional true} pos-int?]
           [:ellipsis {:optional true} [:maybe :string]]]])

(def Budgeted
  "What `truncate-to-budget` answers."
  [:map
   [:content :string]
   [:tokens nat-int?]
   [:truncated? :boolean]])

(m/=> estimate-tokens [:function
                       [:=> [:cat :any] nat-int?]
                       [:=> [:cat :any pos-int?] nat-int?]])
(tc/ann-op estimate-tokens)
(m/=> truncate [:function
                [:=> [:cat :any :int] :string]
                [:=> [:cat :any :int TruncateOpts] :string]])
(tc/ann-op truncate)
(m/=> truncate-to-budget [:function
                          [:=> [:cat :any :int] Budgeted]
                          [:=> [:cat :any :int BudgetOpts] Budgeted]])
(tc/ann-op truncate-to-budget)
