;; MIT License - Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-spi.guard.okf-test
  "OKF GuardRule profile: the rule <-> document trifecta (schema, generated
   round-trip, golden documents over real rule shapes) and the OKF tolerance
   obligations (unknown keys, unknown types, bare `verified`)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.properties :as prop]
            [hive-spi.guard.okf :as okf]
            [hive-spi.guard.rule :as r]
            [malli.generator :as mg]
            [clojure.walk :as walk]))

(defn- thrown-error [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo ex (:error (ex-data ex)))))

;;; ===========================================================================
;;; Property: every schema-generated GuardRule round-trips
;;; ===========================================================================

(defspec generated-rules-round-trip-through-okf 200
  (prop/for-all [rule (mg/generator r/GuardRule)]
                (let [doc (okf/rule->okf-doc rule "prose")]
                  (and (okf/valid-doc? doc)
                       (= (r/guard-rule rule) (okf/okf-doc->rule doc))))))

(defspec round-trip-survives-string-keyed-frontmatter 100
  (prop/for-all [rule (mg/generator r/GuardRule)]
                (let [doc (okf/rule->okf-doc rule)
                      fm  (clojure.walk/stringify-keys (:frontmatter doc))]
                  (= (r/guard-rule rule)
                     (okf/okf-doc->rule (assoc doc :frontmatter fm))))))

(defspec documents-are-idempotent 100
  (prop/for-all [rule (mg/generator r/GuardRule)]
                (let [doc (okf/rule->okf-doc rule "p")]
                  (= doc (okf/rule->okf-doc (okf/okf-doc->rule doc) "p")))))

;;; ===========================================================================
;;; Golden: real rule shapes
;;; ===========================================================================

(def ^:private no-ai-attribution
  {:rule/id      :guard/no-ai-attribution
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool          ["Bash" "mcp__hive__git"]
                  :match/input-pattern "(?i)Co-?Authored-?By:\\s*\\W?(Claude|AI)|Claude-Session:"}
   :rule/verdict :deny
   :rule/reason  "no AI attribution in commits or PRs. A session URL doxes a private session."
   :rule/citations ["20260101000000-0000000a"]})

(def ^:private silent-catch-form
  {:rule/id      :guard/silent-catch-form
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool ["mcp__hive__code"]
                  :match/pred :pred/input-kv-re
                  :match/input-kv-re {:new-body "(?s).*\\(catch\\s+[\\w.$]+\\s+_\\s*(nil|false)?\\s*\\).*"}}
   :rule/verdict :warn
   :rule/reason  "Anonymous catch that swallows the error."
   :rule/citations ["20260101000000-0000000b"]})

(def ^:private orphan-background
  {:rule/id      :guard/orphan-background-no-timeout
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool-pattern "(?i)^(bash|shell)$"
                  :match/pred :pred/shell-unbounded-background}
   :rule/verdict :deny
   :rule/examples {:fires  [{:tool/name "Bash" :tool/input {:command "sleep 600" :run_in_background true}}]
                   :passes [{:tool/name "Bash" :tool/input {:command "timeout 660 sleep 600" :run_in_background true}}]}
   :rule/reason  "this shell call backgrounds a child that no `timeout` wraps."
   :rule/citations ["20260101000000-0000000c"]
   :rule/harnesses #{:claude-code :hive-agent}})

(def ^:private session-reminder
  {:rule/id      :guard/carto-first-reminder
   :rule/phases  #{:session-start :subagent-start}
   :rule/match   {}
   :rule/verdict :warn
   :rule/reason  "carto is the interface for code questions"
   :rule/enabled? false})

(deftest golden-frontmatter
  (testing "a textual deny: no predicates, citation becomes a source"
    (is (= {:type        "GuardRule"
            :title       "guard/no-ai-attribution"
            :description "no AI attribution in commits or PRs."
            :tags        ["guard-rule"]
            :guard       {:id "guard/no-ai-attribution" :phases ["pre-tool"]
                          :verdict "deny" :requires_preds []}
            :sources     [{:id "20260101000000-0000000a"
                           :resource "hive-memory:20260101000000-0000000a"}]}
           (:frontmatter (okf/rule->okf-doc no-ai-attribution)))))
  (testing "a predicate rule names the predicate it requires"
    (is (= ["pred/input-kv-re"]
           (get-in (okf/rule->okf-doc silent-catch-form) [:frontmatter :guard :requires_preds]))))
  (testing "harnesses are listed sorted; examples results ride in verified"
    (let [ver {:by "process:guard-examples" :at "2026-10-15T00:00:00Z"
               :examples {:fires 1 :passes 1 :failures 0}}
          fm  (:frontmatter (okf/rule->okf-doc orphan-background
                                               {:verified ver :status "stable"
                                                :tags ["guard-rule" "shell"]}))]
      (is (= {:id "guard/orphan-background-no-timeout" :phases ["pre-tool"]
              :verdict "deny" :requires_preds ["pred/shell-unbounded-background"]
              :harnesses ["claude-code" "hive-agent"]}
             (:guard fm)))
      (is (= ver (:verified fm)))
      (is (= ["guard-rule" "shell"] (:tags fm)))))
  (testing "a phase-wide disabled rule: phases sorted, enabled false"
    (is (= {:id "guard/carto-first-reminder" :phases ["session-start" "subagent-start"]
            :verdict "warn" :requires_preds [] :enabled false}
           (get-in (okf/rule->okf-doc session-reminder) [:frontmatter :guard])))))

(deftest scope-and-ask-are-indexed-in-the-guard-block
  (let [rule (assoc no-ai-attribution
                    :rule/verdict :ask
                    :rule/projects #{"project-b" "project-a"}
                    :rule/agent-kinds #{:ling :coordinator})
        doc  (okf/rule->okf-doc rule)]
    (is (= {:id "guard/no-ai-attribution" :phases ["pre-tool"]
            :verdict "ask" :requires_preds []
            :projects ["project-a" "project-b"]
            :agent_kinds ["coordinator" "ling"]}
           (get-in doc [:frontmatter :guard])))
    (is (= (r/guard-rule rule) (okf/okf-doc->rule doc)))
    (testing "an index that hides or changes the scope is refused"
      (doseq [lie [#(dissoc % :projects)
                   #(assoc % :projects ["project-c"])
                   #(dissoc % :agent_kinds)
                   #(assoc % :agent_kinds ["ling"])]]
        (is (= :okf/guard-mismatch
               (thrown-error #(okf/okf-doc->rule
                               (update-in doc [:frontmatter :guard] lie)))))))))

(deftest golden-body
  (testing "canonical key order, defaults omitted"
    (is (= (str "Never attribute work to an AI.\n\n"
                "# Guard rule\n\n"
                "```guard-rule\n"
                "{:rule/id :guard/no-ai-attribution,\n"
                " :rule/phases #{:pre-tool},\n"
                " :rule/match\n"
                " {:match/input-pattern\n"
                "  \"(?i)Co-?Authored-?By:\\\\s*\\\\W?(Claude|AI)|Claude-Session:\",\n"
                "  :match/tool [\"Bash\" \"mcp__hive__git\"]},\n"
                " :rule/verdict :deny,\n"
                " :rule/reason\n"
                " \"no AI attribution in commits or PRs. A session URL doxes a private session.\",\n"
                " :rule/citations [\"20260101000000-0000000a\"]}\n"
                "```\n")
           (:body (okf/rule->okf-doc no-ai-attribution
                                     "Never attribute work to an AI.")))))
  (testing "harnesses and examples are kept, in canonical position"
    (let [edn-text (okf/extract-rule-edn (:body (okf/rule->okf-doc orphan-background)))]
      (is (< (str/index-of edn-text ":rule/harnesses")
             (str/index-of edn-text ":rule/match")
             (str/index-of edn-text ":rule/examples")
             (str/index-of edn-text ":rule/reason")))
      (is (not (str/includes? edn-text ":rule/enabled?")))))
  (testing "an explicit non-default value is written"
    (is (str/includes? (:body (okf/rule->okf-doc session-reminder))
                       ":rule/enabled? false"))))

(deftest golden-rules-round-trip-with-extension-keys
  (doseq [rule [no-ai-attribution silent-catch-form orphan-background session-reminder]]
    (let [doc (okf/rule->okf-doc rule "prose")]
      (is (okf/valid-doc? doc) (pr-str (:rule/id rule)))
      (is (= (r/guard-rule rule) (okf/okf-doc->rule doc)) (pr-str (:rule/id rule)))
      (is (= "prose" (okf/body-prose (:body doc)))))))

;;; ===========================================================================
;;; OKF tolerance and fail-loud reading
;;; ===========================================================================

(deftest unknown-frontmatter-keys-are-tolerated-and-preserved
  (let [doc (okf/rule->okf-doc no-ai-attribution
                               {:frontmatter {:x_vendor "kept" :generated {:by "human:author"}}})]
    (is (= "kept" (get-in doc [:frontmatter :x_vendor])))
    (is (= (r/guard-rule no-ai-attribution)
           (okf/okf-doc->rule (assoc-in doc [:frontmatter :guard :x_future] 1))))))

(deftest a-bare-verified-mapping-is-a-one-element-list
  (let [v {:by "human:author" :at "2026-10-15T00:00:00Z"}]
    (is (= [v] (okf/verified-list v)))
    (is (= [v] (okf/verified-list [v])))
    (is (= [] (okf/verified-list nil)))
    (is (okf/valid-doc? (okf/rule->okf-doc no-ai-attribution {:verified v})))
    (is (okf/valid-doc? (okf/rule->okf-doc no-ai-attribution {:verified [v v]})))))

(deftest other-concept-types-are-recognised-not-rejected
  (is (not (okf/guard-rule-concept? {:type "Playbook"})))
  (is (= :okf/not-a-guard-rule
         (thrown-error #(okf/okf-doc->rule {:frontmatter {:type "Playbook"} :body ""})))))

(deftest reading-is-fail-loud
  (let [doc (okf/rule->okf-doc silent-catch-form)]
    (testing "no fence"
      (is (= :okf/missing-rule (thrown-error #(okf/okf-doc->rule (assoc doc :body "# nothing"))))))
    (testing "a vector of rules is not one concept"
      (is (= :okf/multiple-rules
             (thrown-error #(okf/okf-doc->rule
                             (assoc doc :body (str "```guard-rule\n"
                                                   (pr-str [silent-catch-form silent-catch-form])
                                                   "\n```\n")))))))
    (testing "frontmatter that lies about the rule"
      (is (= :okf/guard-mismatch
             (thrown-error #(okf/okf-doc->rule (assoc-in doc [:frontmatter :guard :verdict] "deny")))))
      (is (= :okf/guard-mismatch
             (thrown-error #(okf/okf-doc->rule
                             (assoc-in doc [:frontmatter :guard :requires_preds] []))))))
    (testing "a missing guard block"
      (is (= :okf/invalid-doc
             (thrown-error #(okf/okf-doc->rule (update doc :frontmatter dissoc :guard))))))
    (testing "an invalid fenced rule"
      (is (= :guard/invalid-rule
             (thrown-error #(okf/okf-doc->rule
                             (assoc doc :body (str "```guard-rule\n"
                                                   (pr-str (assoc silent-catch-form :rule/reason ""))
                                                   "\n```\n")))))))
    (testing "an invalid rule is never exported"
      (is (= :guard/invalid-rule
             (thrown-error #(okf/rule->okf-doc (dissoc no-ai-attribution :rule/verdict))))))))

(defn- read-body [body]
  (okf/okf-doc->rule (assoc (okf/rule->okf-doc silent-catch-form) :body body)))

(defn- fence [& content]
  (str "```guard-rule\n" (str/join "\n" content) "\n```\n"))

(deftest a-second-fence-is-refused
  (let [one (fence (pr-str silent-catch-form))]
    (testing "a second fence, another rule or the same one"
      (is (= :okf/multiple-rules
             (thrown-error #(read-body (str one "\n" (fence (pr-str no-ai-attribution)))))))
      (is (= :okf/multiple-rules (thrown-error #(read-body (str one "\n" one))))))
    (testing "a second fence that is never closed"
      (is (= :okf/multiple-rules
             (thrown-error #(read-body (str one "\n```guard-rule\n"
                                            (pr-str no-ai-attribution) "\n"))))))))

(deftest a-second-form-in-the-fence-is-refused
  (let [rule (pr-str silent-catch-form)]
    (testing "a second map"
      (is (= :okf/multiple-rules
             (thrown-error #(read-body (fence rule (pr-str no-ai-attribution)))))))
    (testing "a second map behind a stray closing delimiter"
      (is (= :okf/multiple-rules
             (thrown-error #(read-body (fence rule "]" (pr-str no-ai-attribution)))))))
    (testing "no form at all"
      (is (= :okf/multiple-rules (thrown-error #(read-body (fence ";; nothing"))))))))

(deftest comments-around-the-fenced-rule-still-read
  (let [rule (pr-str silent-catch-form)]
    (is (= (r/guard-rule silent-catch-form)
           (read-body (fence rule ";; a trailing comment"))
           (read-body (fence (str rule " ; same line")))
           (read-body (fence ";; a leading comment" rule))))))

(deftest a-hand-authored-body-fence-is-found-after-free-prose
  (let [doc  (okf/rule->okf-doc session-reminder)
        body (str "# Why\n\nBecause.\n\n```clojure\n(not a rule)\n```\n\n"
                  "```guard-rule\n" (pr-str (r/guard-rule session-reminder)) "\n```\n")]
    (is (= (r/guard-rule session-reminder) (okf/okf-doc->rule (assoc doc :body body))))
    (is (str/starts-with? (okf/body-prose body) "# Why"))))

(deftest bundle-helpers
  (is (= "0.2" (:okf_version okf/index-frontmatter)))
  (is (= "guard/no-ai-attribution.md" (okf/rule-concept-path no-ai-attribution)))
  (is (= "guard/no-ai-attribution" (okf/concept-id "/guard/no-ai-attribution.md")))
  (is (= "* [guard/no-ai-attribution](/guard/no-ai-attribution.md) - no AI attribution in commits or PRs."
         (okf/index-entry "guard/no-ai-attribution.md" (okf/rule->okf-doc no-ai-attribution))))
  (is (= no-ai-attribution (edn/read-string (pr-str no-ai-attribution)))))
