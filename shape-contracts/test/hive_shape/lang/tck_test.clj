(ns hive-shape.lang.tck-test
  "The conformance kit, held to both halves of its job.

   The SUBJECT is `hive-shape.lang.reference`, the shipped reference tier.
   Nothing about the language under test is defined here: a conformance kit
   whose only passing subject lives in a test tree has no subject a consumer
   could ever run it against, and the reference tier would drift from the
   contract with nothing to notice.

   What this namespace owns is the NEGATIVE half. Each mutant below is a test
   double that breaks exactly one clause of the contract, built by delegating
   to the reference implementation and corrupting its answer, so a mutant can
   only diverge from the reference in the one way it names. A kit nobody has
   watched refuse has been claimed faithful rather than proven so."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.lang.reference :as ref]
            [hive-shape.lang.schema :as ls]
            [hive-shape.lang.tck :as tck]))

(def ^:private tier ref/descriptor)
(def ^:private fixture ref/fixture)

(defn- failed-laws
  "The ids of the laws that FAILED in `report`."
  [report]
  (into #{} (comp (remove :ok) (map :law)) (:runs report)))

(defn- ran-laws
  "The ids of the laws that RAN in `report`, passing or failing."
  [report]
  (into #{} (map :law) (:runs report)))

(defn- detail-of
  "The failure detail `report` recorded for `law`."
  [report law]
  (->> (:runs report) (filter #(= law (:law %))) first :detail str))

(defn- mutant
  "`tier` with the entry at `path` pointing at `sym` instead."
  [path sym]
  (assoc-in tier path sym))

;; =============================================================================
;; The kit passes the reference tier
;; =============================================================================

(deftest the-reference-tier-is-a-langtier
  (is (ls/valid-tier? tier)
      "the subject must be admissible before anything it proves means something")
  (is (ref/valid-descriptor?)
      "and the reference library must agree with the registry's own schema"))

(deftest the-reference-tier-conforms
  (let [r (tck/conform tier fixture)]
    (is (:ok r) (str/join "\n" (tck/explain r)))
    (is (= :reference (:tier r)))
    (is (zero? (get-in r [:rungs :rung/descriptor :failed])))
    (is (zero? (get-in r [:rungs :rung/behaviour :failed])))))

(deftest the-descriptor-rung-needs-no-fixture
  (let [r (tck/conform tier)]
    (is (:ok r))
    (is (pos? (get-in r [:rungs :rung/descriptor :ran])))
    (is (zero? (get-in r [:rungs :rung/module :ran]))
        "no module law may run against a tier given no root")))

;; =============================================================================
;; What did not run is never a pass
;; =============================================================================

(deftest an-absent-optional-entry-is-skipped-and-never-counted-as-a-pass
  (let [r (tck/conform tier fixture)
        skipped (into #{} (map :law) (:skips r))]
    (testing "the reference tier names no index, refs, check, pattern or imports"
      (is (contains? skipped :index/conforms-to-index-answer))
      (is (contains? skipped :refs/a-site-slice-is-exactly-the-name))
      (is (contains? skipped :imports/the-empty-edit-is-the-identity))
      (is (contains? skipped :check/conforms-to-check-answer)))
    (testing "a skipped law appears in neither the runs nor the pass count"
      (is (empty? (set/intersection skipped (ran-laws r)))))
    (testing "every skip states why, and what was missing"
      (is (every? #{:missing-entry :missing-input} (map :reason (:skips r))))
      (is (every? #(seq (:missing %)) (:skips r))
          "a skip that does not name what was missing is not actionable"))))

(deftest a-missing-fixture-input-skips-only-the-laws-that-read-it
  (let [r (tck/conform tier (dissoc fixture :new-text))
        skipped (into #{} (map :law) (:skips r))]
    (is (contains? skipped :edit/replace-lands-the-new-text-and-still-verifies))
    (is (contains? skipped :edit/insert-keeps-the-anchor-and-still-verifies))
    (is (contains? (ran-laws r) :edit/replacing-a-declaration-with-itself-is-identity)
        "a law that reads only :source and :decl-line still runs")))

;; =============================================================================
;; The mutants: one broken clause each
;; =============================================================================

(defn replace-decl-that-drifts
  "A replace that indents what it was handed, so replacing a declaration by its
   own text is not the identity.

   The drift must survive the tier's own normalisation to be a fixture at all:
   a TRAILING space would be trimmed back off by the reference `replace-decl`
   and the law would see an idempotent edit."
  ([source start-line new-text] (replace-decl-that-drifts source start-line new-text {}))
  ([source start-line new-text opts]
   (ref/replace-decl source start-line (str " " new-text) opts)))

(deftest a-non-idempotent-replace-is-caught
  (let [r (tck/conform (mutant [:edit :replace-decl]
                               'hive-shape.lang.tck-test/replace-decl-that-drifts)
                       fixture)]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :edit/replacing-a-declaration-with-itself-is-identity))))

(defn extent-that-clamps
  "An extent that silently clamps an out-of-range line instead of refusing it."
  ([source start-line] (extent-that-clamps source start-line {}))
  ([source start-line opts]
   (let [n (count (str/split-lines source))]
     (ref/extent source (max 1 (min n start-line)) opts))))

(deftest a-clamping-extent-is-caught
  (let [r (tck/conform (mutant [:extent] 'hive-shape.lang.tck-test/extent-that-clamps)
                       fixture)]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :extent/refuses-a-line-outside-the-source))))

(defn parse-that-drops-the-doc
  "A parser that discards doc comments, so render . parse deletes them."
  [source]
  (update (ref/parse source) :decls #(mapv (fn [d] (assoc d :doc [])) %)))

(deftest a-lossy-parser-is-caught
  (let [r (tck/conform (mutant [:parse] 'hive-shape.lang.tck-test/parse-that-drops-the-doc)
                       fixture)]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :render/parse-round-trips))
    (is (str/includes? (detail-of r :render/parse-round-trips) "line 1")
        "the detail must name the line that diverged, not a character offset")))

(deftest the-reference-parser-places-each-declaration-at-its-def-line
  (let [source-lines (str/split-lines ref/sample)]
    (doseq [{:keys [name line]} (:decls (ref/parse ref/sample))]
      (is (= (str "def " name) (nth source-lines (dec line)))))))

(defn parse-without-lines [source]
  (update (ref/parse source) :decls #(mapv (fn [d] (dissoc d :line)) %)))

(defn parse-with-lines-in-metadata [source]
  (update (ref/parse source) :decls
          #(mapv (fn [d] (with-meta (dissoc d :line) {:line (:line d)})) %)))

(defn parse-with-names-of-its-own [source]
  (update (ref/parse source) :decls
          #(mapv (fn [d] (set/rename-keys d {:name :my/name})) %)))

(defn parse-to-a-bare-vector [source]
  (:decls (ref/parse source)))

(deftest a-parse-without-decls-is-caught
  (is (str/includes? (detail-of (tck/conform (mutant [:parse] 'hive-shape.lang.tck-test/parse-to-a-bare-vector)
                                             fixture)
                                :parse/named-declarations-state-their-line)
                     "not a map with :decls")))

(deftest a-declaration-that-cannot-be-found-by-name-is-caught
  (let [law     :parse/named-declarations-state-their-line
        verdict (fn [sym] (tck/conform (mutant [:parse] sym) fixture))]
    (is (not (contains? (failed-laws (verdict 'hive-shape.lang.tck-test/parse-with-lines-in-metadata)) law)))
    (is (str/includes? (detail-of (verdict 'hive-shape.lang.tck-test/parse-without-lines) law)
                       "\"greet\""))
    (is (str/includes? (detail-of (verdict 'hive-shape.lang.tck-test/parse-with-names-of-its-own) law)
                       ":my/name"))))

(defn validate-that-accepts-everything
  "A validate that gates nothing."
  [_x]
  true)

(deftest a-permissive-validate-is-caught
  (let [r (tck/conform (mutant [:validate] 'hive-shape.lang.tck-test/validate-that-accepts-everything)
                       fixture)]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :validate/refuses-a-value-that-is-not-a-node))))

(defn delete-that-keeps-the-text
  "A delete that answers success without removing anything."
  ([source start-line] (delete-that-keeps-the-text source start-line {}))
  ([source _start-line _opts] {:ok true :source source :deleted-text ""}))

(deftest a-delete-that-deletes-nothing-is-caught
  (let [r (tck/conform (mutant [:edit :delete-decl]
                               'hive-shape.lang.tck-test/delete-that-keeps-the-text)
                       fixture)]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :edit/delete-removes-the-declaration-and-still-verifies))))

(defn insert-that-eats-the-anchor
  "An insert that REPLACES the declaration it was told to insert after."
  ([source start-line new-text] (insert-that-eats-the-anchor source start-line new-text {}))
  ([source start-line new-text opts]
   (ref/replace-decl source start-line new-text opts)))

(deftest an-insert-that-loses-the-anchor-is-caught
  (let [r (tck/conform (mutant [:edit :insert-decl-after]
                               'hive-shape.lang.tck-test/insert-that-eats-the-anchor)
                       fixture)]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :edit/insert-keeps-the-anchor-and-still-verifies))))

(defn verify-that-throws
  "An entry point that throws rather than answering a refusal."
  [_source]
  (throw (ex-info "the tier is on fire" {:where :verify})))

(deftest a-throwing-entry-point-fails-its-law-and-does-not-take-the-run-down
  (let [r (tck/conform (mutant [:verify] 'hive-shape.lang.tck-test/verify-that-throws)
                       fixture)]
    (is (not (:ok r)))
    (is (seq (:runs r)) "the run continued past the throw")
    (is (some #(str/includes? (str (:detail %)) "the tier is on fire")
              (remove :ok (:runs r)))
        "and the exception message reached the report")))

;; =============================================================================
;; Descriptor-rung mutants: no entry point is called at all
;; =============================================================================

(deftest an-unresolvable-entry-is-caught
  (let [r (tck/conform (mutant [:verify] 'hive-shape.lang.tck-test/no-such-function))]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :tier/every-entry-resolves))))

(deftest a-clojure-language-is-refused-as-a-foreign-tier
  (let [r (tck/conform (assoc tier :language :clj))]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :tier/language-is-foreign))))

(deftest an-extension-with-a-leading-dot-is-caught
  (let [r (tck/conform (assoc tier :extensions #{".ref"}))]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :tier/extensions-are-bare))))

(deftest a-var-in-a-descriptor-is-caught
  (let [r (tck/conform (assoc-in tier [:render :file] #'ref/render-file))]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :tier/carries-no-vars))))

(defn extent-of-one-argument
  "An extent spelled at an arity the contract does not have."
  [source]
  (ref/extent source 1))

(deftest an-entry-at-the-wrong-arity-is-caught
  (let [r (tck/conform (mutant [:extent] 'hive-shape.lang.tck-test/extent-of-one-argument))]
    (is (not (:ok r)))
    (is (contains? (failed-laws r) :tier/arities-match-the-contract))))

(deftest an-arity-read-from-a-plain-function-value-is-not-a-failure
  (testing "a def bound to a compiled validator carries no :arglists, and is measured by reflection"
    (let [r (tck/conform tier)]
      (is (not (contains? (failed-laws r) :tier/arities-match-the-contract))))))

;; =============================================================================
;; Module-rung mutants: an index a host could not use
;; =============================================================================

(defn- index-of
  "An IndexAnswer for a module of two declarations, labelled `labels`."
  [root labels]
  {:root     root
   :language :reference
   :packages [{:module "m" :dir "" :name "m" :files 1 :test-files 0}]
   :nodes    (vec (map-indexed
                   (fn [i label]
                     {:id (str "m/d" i) :label label :name (str "d" i) :module "m"
                      :file "m.ref" :line (inc i) :end-line (inc i)
                      :exported true :test false})
                   labels))
   :edges    [{:from "m/d0" :to "m/d1" :rel :calls}]
   :errors   []
   :stats    {}})

(defn- indexing
  "The report of the reference tier, indexing with the function at `sym`."
  [sym]
  (tck/conform (assoc tier :index sym) (assoc fixture :root "any")))

(defn index-with-good-labels [root opts]
  (if (:probe? opts) {:available? true} (index-of root ["Function" "Other"])))

(defn index-with-lower-case-labels [root opts]
  (if (:probe? opts) {:available? true} (index-of root ["function" "Class"])))

(defn index-of-nothing-but-other [root opts]
  (if (:probe? opts) {:available? true} (index-of root ["Other" "Other"])))

(defn index-without-edges [root opts]
  (cond-> (index-with-good-labels root opts)
    (not (:probe? opts)) (assoc :edges [])))

(defn index-with-malformed-imports [root opts]
  (cond-> (index-with-good-labels root opts)
    (not (:probe? opts)) (assoc :edges [{:from "m" :to "n" :kind :import}])))

(deftest a-module-without-edges-cannot-hide-malformed-ones
  (is (= #{:index/the-fixture-has-an-edge}
         (failed-laws (indexing 'hive-shape.lang.tck-test/index-without-edges))))
  (is (= #{:index/conforms-to-index-answer :index/edge-sources-resolve-to-nodes}
         (failed-laws (indexing 'hive-shape.lang.tck-test/index-with-malformed-imports)))))

(deftest an-index-in-the-vocabulary-conforms
  (let [r (indexing 'hive-shape.lang.tck-test/index-with-good-labels)]
    (is (:ok r) (str/join "\n" (tck/explain r)))
    (is (contains? (ran-laws r) :index/labels-are-in-the-vocabulary))))

(deftest a-label-outside-the-vocabulary-is-caught-by-name
  (let [r      (indexing 'hive-shape.lang.tck-test/index-with-lower-case-labels)
        detail (detail-of r :index/labels-are-in-the-vocabulary)]
    (is (contains? (failed-laws r) :index/conforms-to-index-answer))
    (is (str/includes? detail "[\"function\"]") "the wrong word is named, the right one is not")
    (is (str/includes? detail "\"Function\"") "and the accepted words are listed")))

(deftest an-index-without-one-definition-is-caught
  (is (= #{:index/labels-are-in-the-vocabulary}
         (failed-laws (indexing 'hive-shape.lang.tck-test/index-of-nothing-but-other)))))

;; =============================================================================
;; The law set is open
;; =============================================================================

(deftest a-registered-law-runs-beside-the-built-ins
  (try
    (tck/register-law! {:law/id :reference/names-are-lower-case
                        :law/rung :rung/behaviour
                        :law/inputs #{:source}
                        :law/summary "Reference declaration names are lower case."
                        :law/check (fn [{:keys [fixture]}]
                                     (let [names (map :name (:decls (ref/parse (:source fixture))))]
                                       (or (every? #(= % (str/lower-case %)) names)
                                           {:detail (pr-str (vec names))})))})
    (let [r (tck/conform tier fixture)]
      (is (contains? (ran-laws r) :reference/names-are-lower-case))
      (is (:ok r)))
    (finally (tck/unregister-law! :reference/names-are-lower-case))))

(deftest a-registered-law-may-replace-a-built-in-of-the-same-id
  (try
    (let [before (count (tck/laws))]
      (tck/register-law! {:law/id :tier/language-is-foreign
                          :law/rung :rung/descriptor
                          :law/summary "Replaced: this one always fails."
                          :law/check (fn [_] {:detail "replaced"})})
      (is (= before (count (tck/laws))) "replacing an id does not grow the set")
      (let [r (tck/conform tier)]
        (is (contains? (failed-laws r) :tier/language-is-foreign))))
    (finally (tck/unregister-law! :tier/language-is-foreign))))

(deftest a-value-that-is-not-a-law-is-refused
  (is (thrown? clojure.lang.ExceptionInfo
               (tck/register-law! {:law/id :bad/law :law/rung :rung/nope
                                   :law/summary "short" :law/check identity}))))

(deftest explain-names-every-failure-and-every-skip
  (let [r (tck/conform (mutant [:validate] 'hive-shape.lang.tck-test/validate-that-accepts-everything)
                       fixture)
        text (str/join "\n" (tck/explain r))]
    (is (str/includes? text "DOES NOT CONFORM"))
    (is (str/includes? text ":validate/refuses-a-value-that-is-not-a-node"))
    (is (str/includes? text "skipped:"))))

;; =============================================================================
;; The evidence laws refuse each way an :evidence entry can be wrong
;; =============================================================================

(defn contract-that-is-not-a-schema
  "A contract whose :schema malli cannot compile."
  [_decl]
  {:schema [:=> :nope] :unmapped [] :arity 2})

(defn contract-of-the-wrong-arity
  "A contract for one parameter on a declaration that lowers to two."
  [_decl]
  {:schema [:=> [:cat :int] :int] :unmapped [] :arity 1})

(defn lowering-that-leaks-a-symbol
  "A lowering whose body names a symbol it never bound."
  [decl]
  (let [l (ref/lower decl)]
    (if (:error l) l (assoc l :body (list '+ 'a 'unbound)))))

(defn lowering-that-proves-everything
  "A lowering that answers a fragment body for ANY declaration, so the
   unprovable fixture reads as provable."
  [_decl]
  {:name 'anything :params '[a] :body 'a})

(defn contract-for-everything
  "The partner of `lowering-that-proves-everything`."
  [_decl]
  {:schema [:=> [:cat :int] :int] :unmapped [] :arity 1})

(deftest the-evidence-laws-run-against-the-reference-tier
  (let [r (tck/conform tier fixture)
        ran (ran-laws r)]
    (doseq [law [:evidence/contract-is-a-malli-function-schema
                 :evidence/lowering-names-distinct-parameters
                 :evidence/contract-arity-matches-the-lowering
                 :evidence/the-provable-declaration-is-provable
                 :evidence/the-unprovable-declaration-is-refused-with-a-reason
                 :evidence/lift-answers-readable-kernel-forms]]
      (is (contains? ran law) (str law " did not run")))
    (is (:ok r) (str/join "\n" (tck/explain r)))))

(deftest a-tier-without-evidence-skips-every-evidence-law
  (let [r (tck/conform (dissoc tier :evidence) fixture)
        skipped (into #{} (map :law) (:skips r))]
    (is (:ok r))
    (is (contains? skipped :evidence/the-provable-declaration-is-provable))
    (is (not (contains? (ran-laws r) :evidence/the-provable-declaration-is-provable)))))

(deftest an-uncompilable-contract-is-caught
  (let [r (tck/conform (mutant [:evidence :contract] 'hive-shape.lang.tck-test/contract-that-is-not-a-schema)
                       fixture)]
    (is (contains? (failed-laws r) :evidence/contract-is-a-malli-function-schema))))

(deftest a-contract-at-the-wrong-arity-is-caught
  (let [r (tck/conform (mutant [:evidence :contract] 'hive-shape.lang.tck-test/contract-of-the-wrong-arity)
                       fixture)]
    (is (contains? (failed-laws r) :evidence/contract-arity-matches-the-lowering))
    (is (contains? (failed-laws r) :evidence/the-provable-declaration-is-provable))))

(deftest a-lowering-that-leaks-a-symbol-is-caught
  (let [r (tck/conform (mutant [:evidence :lower] 'hive-shape.lang.tck-test/lowering-that-leaks-a-symbol)
                       fixture)]
    (is (contains? (failed-laws r) :evidence/the-provable-declaration-is-provable))
    (is (str/includes? (detail-of r :evidence/the-provable-declaration-is-provable) ":free-symbol")
        "the refusal names the reason")))

(deftest a-judgement-that-proves-everything-is-caught
  (let [r (tck/conform (-> (mutant [:evidence :lower] 'hive-shape.lang.tck-test/lowering-that-proves-everything)
                           (assoc-in [:evidence :contract] 'hive-shape.lang.tck-test/contract-for-everything))
                       fixture)]
    (is (contains? (failed-laws r) :evidence/the-unprovable-declaration-is-refused-with-a-reason))))
