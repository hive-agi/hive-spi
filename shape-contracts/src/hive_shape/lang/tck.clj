(ns hive-shape.lang.tck
  "The tier conformance kit: what a foreign language tier must DO, executed.

   `hive-shape.lang.schema` says what a tier IS, as a value. That is a claim
   about shape only: a descriptor naming `identity` at every entry conforms to
   LangTier and edits nothing. This namespace discharges the other half, by
   running the tier against laws its answers must satisfy.

   Plain functions over plain data, on purpose. `conform` returns a report and
   asserts nothing, so a tier library drives it from clojure.test, from a
   REPL, or from a CI script, and needs no test framework on its classpath to
   do so. The only dependencies are malli and clojure.string, the same two the
   registry itself carries.

   Three rungs, weakest first, and a report names the rung every result came
   from:

     :rung/descriptor   static. The value, its symbols, their arities. No
                        entry point is called.
     :rung/behaviour    one source string. Round-trip, extent, edit and
                        import laws, run in memory.
     :rung/module       one module root on disk. Index, refs and check laws,
                        which shell out to the language's own toolchain.

   A law whose tier entry is absent, or whose fixture input was not supplied,
   is SKIPPED and itemised in `:skips` with the reason. It never counts as a
   pass. A tier that runs four descriptor laws and reports `:ok true` has been
   measured at the descriptor rung and nowhere else, and the report says so.

   Laws are an OPEN set: `register-law!` adds one, so a tier contributes the
   laws only its language can state without editing this namespace."
  (:require [clojure.string :as str]
            [hive-shape.lang.schema :as ls]
            [malli.core :as m]
            [hive-shape.lang.evidence :as ev]))

;; =============================================================================
;; What a law is
;; =============================================================================

(def Rung
  "The evidence rung a law is measured at."
  [:enum :rung/descriptor :rung/behaviour :rung/module])

(def Law
  "One conformance law.

   `:law/needs` names tier entry PATHS the law calls, so a law over an
   optional entry is skipped rather than failed when the tier omits it.
   `:law/inputs` names fixture keys the law reads, so a law needing a module
   root is skipped when only a source string was given.

   `:law/check` is `(fn [ctx] -> true | false | {:detail string})`. Throwing
   is a failure whose detail is the exception message: a law must never take
   the run down with it."
  [:map {:closed true}
   [:law/id      :qualified-keyword]
   [:law/rung    Rung]
   [:law/summary [:string {:min 8}]]
   [:law/needs   {:optional true} [:set [:sequential :keyword]]]
   [:law/inputs  {:optional true} [:set :keyword]]
   [:law/check   fn?]])

(def Fixture
  "What a caller supplies so the behaviour and module rungs can run.

   `:source` must be source the tier's own `:verify` accepts, since every
   edit law asserts that the edited output still passes it. `:decl-line` is
   the 1-based first line of a top-level declaration inside `:source`.

   `:new-text` is a replacement declaration, spelled in the tier's language.
   `:absent-import` is a dependency path the fixture certainly does NOT
   declare, which is what makes the remove-is-a-no-op law falsifiable.

   `:root` is a module directory the tier can index, and `:ref-id` an
   declaration id that `:index` minted for something in it.

   `:provable-decl` is a declaration VALUE, in the tier's own form data, that
   the kernel fragment carries: a function whose parameters and result are
   kernel-typed and whose body is arithmetic, comparison, `if` and recursion.
   `:unprovable-decl` is one it does not, so the refusal laws have something
   to refuse. Both are values rather than lines because the evidence entries
   take what `:parse` answers, and a law that parsed for itself would be
   measuring the parser twice."
  [:map {:closed false}
   [:source          {:optional true} :string]
   [:decl-line       {:optional true} pos-int?]
   [:new-text        {:optional true} :string]
   [:absent-import   {:optional true} :string]
   [:root            {:optional true} :string]
   [:ref-id          {:optional true} :string]
   [:provable-decl   {:optional true} :any]
   [:unprovable-decl {:optional true} :any]])

(def ^:private clojure-languages
  "Languages a Clojure host reads itself rather than through a tier."
  #{:clj :cljs :cljc :cljd :cljel :clojure :edn})

(def contract-arities
  "Entry path -> the argument counts the contract is spelled at.

   The published signature of every entry point, in one table, which is the
   only place it exists as data. A tier passes when it accepts the SMALLEST
   count listed; the larger ones are the opts-taking arities, optional
   because a caller with nothing to say should not have to say it."
  {[:render :file]            #{1}
   [:render :node]            #{1}
   [:extent]                  #{2 3}
   [:edit :replace-decl]      #{3 4}
   [:edit :replace-decl-with] #{3}
   [:edit :insert-decl-after] #{3 4}
   [:edit :delete-decl]       #{2 3}
   [:verify]                  #{1}
   [:validate]                #{1}
   [:parse]                   #{1 2}
   [:index]                   #{2}
   [:refs]                    #{3}
   [:check]                   #{3}
   [:pattern]                 #{2}
   [:imports]                 #{2}
   [:evidence :contract]      #{1 2}
   [:evidence :lower]         #{1 2}})

;; =============================================================================
;; Reading a tier
;; =============================================================================

(defn- entry-symbol
  "The symbol `tier` names at `path`, or nil."
  [tier path]
  (let [s (get-in tier path)]
    (when (symbol? s) s)))

(defn- resolver
  "A memoised `(fn [sym] var-or-nil)` over `requiring-resolve`.

   Resolution is deliberately the TCK's job and not the registry's: reading a
   tier costs one deref, and only a caller that intends to exercise an entry
   pays for loading the namespace behind it."
  []
  (memoize
   (fn [sym]
     (try (requiring-resolve sym)
          (catch Throwable _ nil)))))

(defn- fn-at
  "The function `ctx`'s tier names at `path`, resolved, or nil."
  [ctx path]
  (some-> (entry-symbol (:tier ctx) path) ((:resolve ctx))))

(defn- call
  "Call the entry at `path` with `args`. Throws when the entry is unresolvable,
   which the law runner reports as that law's failure."
  [ctx path & args]
  (if-let [f (fn-at ctx path)]
    (apply f args)
    (throw (ex-info (str "entry " path " does not resolve") {:path path}))))

(defn- failed?
  "True when `answer` is an entry point's refusal rather than its answer.

   One convention across every entry: a refusal carries `:error`."
  [answer]
  (boolean (and (map? answer) (:error answer))))

(defn- declared-arities
  "The argument counts `:arglists` claims, or nil when it claims none.

   Nil rather than empty on purpose: a `def` bound to a function value, such
   as a compiled malli validator, carries no `:arglists` at all, and that is
   not the same fact as a function declaring zero arities."
  [v]
  (when-let [als (seq (:arglists (meta v)))]
    (reduce (fn [acc al]
              (let [amp (.indexOf ^java.util.List (vec al) '&)]
                (if (neg? amp)
                  (update acc :fixed conj (count al))
                  (update acc :variadic-from (fnil min Long/MAX_VALUE) amp))))
            {:fixed #{} :variadic-from nil}
            als)))

(defn- reflected-arities
  "The argument counts the function OBJECT `f` implements.

   The fallback for a value with no `:arglists`. `invoke` methods give the
   fixed arities and a RestFn gives the variadic floor, so a validator bound
   by `def` is measured by what it can actually be called with rather than
   skipped for lacking metadata it was never going to carry."
  [f]
  {:fixed (into #{}
                (comp (filter #(= "invoke" (.getName ^java.lang.reflect.Method %)))
                      (map #(count (.getParameterTypes ^java.lang.reflect.Method %))))
                (.getDeclaredMethods (class f)))
   :variadic-from (when (instance? clojure.lang.RestFn f)
                    (.getRequiredArity ^clojure.lang.RestFn f))})

(defn- accepts?
  "True when the value of `v` can be called with `n` arguments."
  [v n]
  (let [{:keys [fixed variadic-from]} (or (declared-arities v)
                                          (reflected-arities @v))]
    (boolean (or (contains? fixed n)
                 (and variadic-from (>= n variadic-from))))))

;; =============================================================================
;; Source helpers, language-neutral
;; =============================================================================

(defn- lines
  "`source` split into a vector of lines, without terminators."
  [source]
  (vec (str/split-lines source)))

(defn- slice
  "Lines `start`..`end` of `source`, 1-based and both inclusive, rejoined."
  [source start end]
  (str/join "\n" (subvec (lines source) (dec start) end)))

(defn- extent-of
  "`(extent source decl-line)`, or nil when the tier refused."
  [ctx]
  (let [{:keys [source decl-line]} (:fixture ctx)
        e (call ctx [:extent] source decl-line)]
    (when-not (failed? e) e)))

;; =============================================================================
;; The laws
;; =============================================================================

(def descriptor-laws
  "Laws measurable from the value alone. Nothing is called."
  [{:law/id      :tier/conforms-to-langtier
    :law/rung    :rung/descriptor
    :law/summary "The descriptor is a LangTier, which is what the registry admits."
    :law/check   (fn [{:keys [tier]}]
                   (or (ls/valid-tier? tier)
                       {:detail (pr-str (mapv #(select-keys % [:path :value])
                                              (:errors (ls/explain-tier tier))))}))}

   {:law/id      :tier/language-is-foreign
    :law/rung    :rung/descriptor
    :law/summary "The tier's language is not Clojure, which a host reads itself."
    :law/check   (fn [{:keys [tier]}]
                   (or (not (contains? clojure-languages (:language tier)))
                       {:detail (str (:language tier) " is reached by direct call, "
                                     "not through the tier registry.")}))}

   {:law/id      :tier/extensions-are-bare
    :law/rung    :rung/descriptor
    :law/summary "Extensions are non-empty, carry no leading dot and no whitespace."
    :law/check   (fn [{:keys [tier]}]
                   (let [exts (:extensions tier)
                         bad (remove #(re-matches #"[^.\s][^\s]*" (str %)) exts)]
                     (cond
                       (empty? exts) {:detail "a tier claiming no extension can never be reached by path"}
                       (seq bad) {:detail (str "not bare: " (pr-str (vec bad)))}
                       :else true)))}

   {:law/id      :tier/carries-no-vars
    :law/rung    :rung/descriptor
    :law/summary "Entry points are symbols, never vars, so reading a tier loads nothing."
    :law/check   (fn [{:keys [tier]}]
                   (let [vars (filter var? (tree-seq coll? #(if (map? %) (vals %) (seq %)) tier))]
                     (or (empty? vars)
                         {:detail (str "vars in the descriptor: " (pr-str (vec vars))
                                       ". A var loads the namespace it points at when the "
                                       "descriptor is merely read.")})))}

   {:law/id      :tier/every-entry-resolves
    :law/rung    :rung/descriptor
    :law/summary "Every symbol the tier names resolves to something callable."
    :law/check   (fn [{:keys [tier resolve]}]
                   (let [bad (remove #(some-> (resolve %) deref ifn?)
                                     (ls/entry-symbols tier))]
                     (or (empty? bad)
                         {:detail (str "unresolvable or not callable: " (pr-str (vec bad)))})))}

   {:law/id      :tier/arities-match-the-contract
    :law/rung    :rung/descriptor
    :law/summary "Each entry accepts the argument count its contract is spelled at."
    :law/check   (fn [{:keys [tier resolve]}]
                   (let [bad (keep (fn [[path counts]]
                                     (when-let [sym (entry-symbol tier path)]
                                       (let [v (resolve sym)
                                             n (apply min counts)]
                                         (cond
                                           (nil? v) {:path path :why "does not resolve"}
                                           (not (accepts? v n))
                                           {:path path :sym sym :needs n
                                            :arglists (:arglists (meta v))}))))
                                   contract-arities)]
                     (or (empty? bad) {:detail (pr-str (vec bad))})))}])

(defn- decl-line
  "The line a parsed declaration states, on itself or in its metadata."
  [decl]
  (or (:line decl) (:line (meta decl))))

(defn- address-verdict
  "Whether a host can find `decls` by name, as a law's answer."
  [decls]
  (let [named    (filter :name decls)
        unplaced (remove (comp pos-int? decl-line) named)]
    (cond
      (empty? named)
      {:detail (str "no entry of :decls states a :name. A host finds a declaration "
                    "by :name and :line, and a member also by :container. Keys of "
                    "the first entry: " (pr-str (keys (first decls))))}

      (seq unplaced)
      {:detail (str "no positive :line on " (pr-str (mapv :name (take 5 unplaced)))
                    ", neither on the entry nor in its metadata")}

      :else true)))

(def behaviour-laws
  "Laws over one source string, run in memory."
  [{:law/id      :verify/accepts-the-fixture
    :law/rung    :rung/behaviour
    :law/inputs  #{:source}
    :law/summary "The tier's own verify accepts the fixture, which every edit law then re-asserts."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [a (call ctx [:verify] (:source fixture))]
                     (or (not (failed? a))
                         {:detail (str "verify refused the fixture itself: " (pr-str a)
                                       ". Every edit law downstream is measuring nothing.")})))}

   {:law/id      :extent/covers-the-declaration-line
    :law/rung    :rung/behaviour
    :law/inputs  #{:source :decl-line}
    :law/summary "An extent contains the line it was addressed by, and lies inside the source."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [source decl-line]} fixture
                         n (count (lines source))
                         {:keys [start-line end-line] :as e} (call ctx [:extent] source decl-line)]
                     (cond
                       (failed? e) {:detail (str "refused a valid line: " (pr-str e))}
                       (not (<= 1 start-line decl-line end-line n))
                       {:detail (str "extent " (pr-str e) " does not contain line " decl-line
                                     " inside a " n "-line source")}
                       :else true)))}

   {:law/id      :extent/refuses-a-line-outside-the-source
    :law/rung    :rung/behaviour
    :law/inputs  #{:source}
    :law/summary "An out-of-range address is refused as data, not thrown and not silently clamped."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [source (:source fixture)
                         n (count (lines source))
                         bad (remove #(failed? (call ctx [:extent] source %))
                                     [0 (+ n 1) (+ n 1000)])]
                     (or (empty? bad)
                         {:detail (str "accepted out-of-range start lines " (pr-str (vec bad))
                                       " in a " n "-line source")})))}

   {:law/id      :edit/replacing-a-declaration-with-itself-is-identity
    :law/rung    :rung/behaviour
    :law/inputs  #{:source :decl-line}
    :law/summary "Replacing a declaration by its own text returns the source unchanged."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [source decl-line]} fixture
                         {:keys [start-line end-line]} (extent-of ctx)
                         own (slice source start-line end-line)
                         a (call ctx [:edit :replace-decl] source decl-line own)]
                     (cond
                       (failed? a) {:detail (pr-str a)}
                       (not= source (:source a))
                       {:detail (str "a no-op replace changed the source. "
                                     "An edit that is not idempotent cannot be retried.")}
                       :else true)))}

   {:law/id      :edit/replace-lands-the-new-text-and-still-verifies
    :law/rung    :rung/behaviour
    :law/inputs  #{:source :decl-line :new-text}
    :law/summary "A replacement is present in the output, and the output still passes verify."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [source decl-line new-text]} fixture
                         a (call ctx [:edit :replace-decl] source decl-line new-text)]
                     (cond
                       (failed? a) {:detail (pr-str a)}
                       (not (str/includes? (:source a) (str/trim new-text)))
                       {:detail "the replacement text is absent from the edited source"}
                       (failed? (call ctx [:verify] (:source a)))
                       {:detail (str "verify refuses the tier's own edit output: "
                                     (pr-str (call ctx [:verify] (:source a))))}
                       :else true)))}

   {:law/id      :edit/refuses-an-address-outside-the-source
    :law/rung    :rung/behaviour
    :law/inputs  #{:source :new-text}
    :law/summary "An edit at an out-of-range line is refused as data rather than thrown."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [source new-text]} fixture
                         n (count (lines source))
                         a (call ctx [:edit :replace-decl] source (+ n 1000) new-text)]
                     (or (failed? a)
                         {:detail (str "an edit 1000 lines past the end was accepted: " (pr-str a))})))}

   {:law/id      :edit/insert-keeps-the-anchor-and-still-verifies
    :law/rung    :rung/behaviour
    :law/inputs  #{:source :decl-line :new-text}
    :law/summary "Inserting after a declaration adds the new text without removing the anchor."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [source decl-line new-text]} fixture
                         {:keys [start-line end-line]} (extent-of ctx)
                         anchor (slice source start-line end-line)
                         a (call ctx [:edit :insert-decl-after] source decl-line new-text)]
                     (cond
                       (failed? a) {:detail (pr-str a)}
                       (not (str/includes? (:source a) anchor))
                       {:detail "the anchor declaration did not survive the insert"}
                       (not (str/includes? (:source a) (str/trim new-text)))
                       {:detail "the inserted text is absent from the output"}
                       (failed? (call ctx [:verify] (:source a)))
                       {:detail (str "verify refuses the insert output: "
                                     (pr-str (call ctx [:verify] (:source a))))}
                       :else true)))}

   {:law/id      :edit/delete-removes-the-declaration-and-still-verifies
    :law/rung    :rung/behaviour
    :law/needs   #{[:edit :delete-decl]}
    :law/inputs  #{:source :decl-line}
    :law/summary "Deleting a declaration removes its text and leaves output the tier still accepts."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [source decl-line]} fixture
                         {:keys [start-line end-line]} (extent-of ctx)
                         own (slice source start-line end-line)
                         a (call ctx [:edit :delete-decl] source decl-line)]
                     (cond
                       (failed? a) {:detail (pr-str a)}
                       (str/includes? (:source a) own)
                       {:detail "the deleted declaration is still present in the output"}
                       (failed? (call ctx [:verify] (:source a)))
                       {:detail (str "verify refuses the delete output: "
                                     (pr-str (call ctx [:verify] (:source a))))}
                       :else true)))}

   {:law/id      :render/parse-round-trips
    :law/rung    :rung/behaviour
    :law/needs   #{[:parse] [:render :file]}
    :law/inputs  #{:source}
    :law/summary "Rendering what parse produced returns the source it was given."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [source (:source fixture)
                         parsed (call ctx [:parse] source)]
                     (if (failed? parsed)
                       {:detail (str "parse refused the fixture: " (pr-str parsed))}
                       (let [back (call ctx [:render :file] parsed)]
                         (or (= (str/trimr source) (str/trimr back))
                             {:detail (let [[i a b] (or (first (keep-indexed
                                                                (fn [i [a b]] (when (not= a b) [i a b]))
                                                                (map vector (lines source) (lines back))))
                                                        [(count (lines source)) nil nil])]
                                        (str "render . parse is not the identity, first at line "
                                             (inc i) ". source: " (pr-str a) " render: " (pr-str b)
                                             ". Anything the parser drops is deleted by the next "
                                             "rewrite that passes through it."))})))))}

   {:law/id      :parse/named-declarations-state-their-line
    :law/rung    :rung/behaviour
    :law/needs   #{[:parse]}
    :law/inputs  #{:source}
    :law/summary "parse answers :decls whose named entries carry :name and :line, so a declaration is found by name."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [parsed (call ctx [:parse] (:source fixture))]
                     (cond
                       (failed? parsed)
                       {:detail (str "parse refused the fixture: " (pr-str parsed))}

                       (not (and (map? parsed) (contains? parsed :decls)))
                       {:detail (str "parse answered a " (.getSimpleName (class parsed))
                                     ", not a map with :decls")}

                       :else (address-verdict (:decls parsed)))))}

   {:law/id      :validate/refuses-a-value-that-is-not-a-node
    :law/rung    :rung/behaviour
    :law/summary "validate answers false for a value from no form vocabulary at all."
    :law/check   (fn [ctx]
                   (let [bad (remove #(false? (boolean (call ctx [:validate] %)))
                                     [::not-a-node 42 "" nil [::nope]])]
                     (or (empty? bad)
                         {:detail (str "validate accepted " (pr-str (vec bad))
                                       ". A validate that accepts everything gates nothing.")})))}

   {:law/id      :imports/the-empty-edit-is-the-identity
    :law/rung    :rung/behaviour
    :law/needs   #{[:imports]}
    :law/inputs  #{:source}
    :law/summary "`{}` changes no dependency declaration."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [source (:source fixture)
                         a (call ctx [:imports] source {})]
                     (cond
                       (failed? a) {:detail (pr-str a)}
                       (not= source (:ok a))
                       {:detail "the empty import edit rewrote the source"}
                       :else true)))}

   {:law/id      :imports/removing-an-absent-path-is-a-no-op
    :law/rung    :rung/behaviour
    :law/needs   #{[:imports]}
    :law/inputs  #{:source :absent-import}
    :law/summary "Removing a dependency the file never declared succeeds and changes nothing."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [source absent-import]} fixture
                         a (call ctx [:imports] source {:remove [absent-import]})]
                     (cond
                       (failed? a) {:detail (str "refused a removal whose intent already holds: "
                                                 (pr-str a))}
                       (not= source (:ok a)) {:detail "removing an absent path rewrote the source"}
                       :else true)))}

   {:law/id      :imports/refuses-ops-that-are-not-import-ops
    :law/rung    :rung/behaviour
    :law/needs   #{[:imports]}
    :law/inputs  #{:source}
    :law/summary "A malformed ops map is refused by name rather than half-applied."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [source (:source fixture)
                         bad (remove #(failed? (call ctx [:imports] source %))
                                     [{:bogus ["x"]} {:add "not-a-sequence"} {:remove [""]}])]
                     (or (empty? bad)
                         {:detail (str "accepted non-ImportOps " (pr-str (vec bad)))})))}])

(defn- label-verdict
  "Whether a host can index nodes carrying `labels`, as a law's answer."
  [labels]
  (let [unknown (remove (set ls/index-labels) labels)]
    (cond
      (seq unknown)
      {:detail (str "unknown labels " (pr-str (vec (sort-by str (distinct unknown))))
                    ". A host drops every row whose label is not one of "
                    (pr-str ls/index-labels) ", spelled exactly so.")}

      (and (seq labels) (every? #{"Other"} labels))
      {:detail (str "all " (count labels) " nodes are labelled \"Other\", so the "
                    "index holds no definition.")}

      :else true)))

(def module-laws
  "Laws over one module root on disk. These shell out to the language's own tools."
  [{:law/id      :index/probe-answers-without-indexing
    :law/rung    :rung/module
    :law/needs   #{[:index]}
    :law/inputs  #{:root}
    :law/summary "`{:probe? true}` answers availability and does not walk the module."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [a (call ctx [:index] (:root fixture) {:probe? true})]
                     (cond
                       (not (map? a)) {:detail (str "a probe answered " (pr-str a))}
                       (not (boolean? (:available? a)))
                       {:detail "a probe must answer {:available? bool}"}
                       (contains? a :nodes)
                       {:detail "a probe answered with nodes, so it indexed the module anyway"}
                       :else true)))}

   {:law/id      :index/conforms-to-index-answer
    :law/rung    :rung/module
    :law/needs   #{[:index]}
    :law/inputs  #{:root}
    :law/summary "The indexer's answer is an IndexAnswer."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [a (call ctx [:index] (:root fixture) {})]
                     (if (failed? a)
                       {:detail (str "index refused the root: " (pr-str a))}
                       (or (ls/valid-index-answer? a)
                           {:detail (pr-str (mapv #(select-keys % [:path :value])
                                                  (:errors (ls/explain-index-answer a))))}))))}

   {:law/id      :index/labels-are-in-the-vocabulary
    :law/rung    :rung/module
    :law/needs   #{[:index]}
    :law/inputs  #{:root}
    :law/summary "Every node's label is a word hosts know, and some node is a definition."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (label-verdict (map :label (:nodes (call ctx [:index] (:root fixture) {})))))}

   {:law/id      :index/node-ids-are-unique
    :law/rung    :rung/module
    :law/needs   #{[:index]}
    :law/inputs  #{:root}
    :law/summary "Every node carries a distinct id, since the id is what every edge resolves through."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [nodes (:nodes (call ctx [:index] (:root fixture) {}))
                         dupes (->> nodes (map :id) frequencies (filter #(> (val %) 1)) (map key))]
                     (or (empty? dupes)
                         {:detail (str "duplicate node ids: " (pr-str (vec (take 5 dupes))))})))}

   {:law/id      :index/the-fixture-has-an-edge
    :law/rung    :rung/module
    :law/needs   #{[:index]}
    :law/inputs  #{:root}
    :law/summary "The fixture module yields at least one edge, so the edge laws measure something."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (or (boolean (seq (:edges (call ctx [:index] (:root fixture) {}))))
                       {:detail (str "the index answered no edge. Point :root at a module where "
                                     "one file imports another, or one declaration uses another.")}))}

   {:law/id      :index/edge-sources-resolve-to-nodes
    :law/rung    :rung/module
    :law/needs   #{[:index]}
    :law/inputs  #{:root}
    :law/summary "Every edge's :from is a node the same answer reported."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [nodes edges]} (call ctx [:index] (:root fixture) {})
                         ids (into #{} (map :id) nodes)
                         orphans (into #{} (comp (map :from) (remove ids)) edges)]
                     (or (empty? orphans)
                         {:detail (str (count orphans) " edges leave from an unreported node, e.g. "
                                       (pr-str (vec (take 3 orphans)))
                                       ". An edge's :to may be external; its :from may not.")})))}

   {:law/id      :index/files-are-relative-to-the-root
    :law/rung    :rung/module
    :law/needs   #{[:index]}
    :law/inputs  #{:root}
    :law/summary "Node files are relative paths, so an answer survives being moved or cached."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [root (:root fixture)
                         nodes (:nodes (call ctx [:index] root {}))
                         absolute (filter #(or (str/starts-with? (:file %) "/")
                                               (str/includes? (:file %) root))
                                          nodes)]
                     (or (empty? absolute)
                         {:detail (str (count absolute) " node files are absolute or embed the root, e.g. "
                                       (pr-str (:file (first absolute))))})))}

   {:law/id      :index/answers-in-the-tier-s-own-language
    :law/rung    :rung/module
    :law/needs   #{[:index]}
    :law/inputs  #{:root}
    :law/summary "The answer's :language is the language the tier registered under."
    :law/check   (fn [{:keys [tier fixture] :as ctx}]
                   (let [a (call ctx [:index] (:root fixture) {})]
                     (or (= (:language tier) (:language a))
                         {:detail (str "tier is " (:language tier)
                                       " but its index answered " (:language a))})))}

   {:law/id      :refs/conforms-to-refs-answer
    :law/rung    :rung/module
    :law/needs   #{[:refs]}
    :law/inputs  #{:root :ref-id}
    :law/summary "The refs answer is a RefsAnswer."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [root ref-id]} fixture
                         a (call ctx [:refs] root ref-id {})]
                     (if (failed? a)
                       {:detail (str "refs refused " ref-id ": " (pr-str a))}
                       (or (ls/valid-refs-answer? a)
                           {:detail (pr-str (mapv #(select-keys % [:path :value])
                                                  (:errors (ls/explain-refs-answer a))))}))))}

   {:law/id      :refs/reports-exactly-one-definition-site
    :law/rung    :rung/module
    :law/needs   #{[:refs]}
    :law/inputs  #{:root :ref-id}
    :law/summary "One declaration has one definition, and refs includes it among the uses."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [root ref-id]} fixture
                         defs (filter #(= :def (:kind %))
                                      (:sites (call ctx [:refs] root ref-id {})))]
                     (or (= 1 (count defs))
                         {:detail (str (count defs) " sites are marked :def. A rename that "
                                       "cannot tell the definition from a use renames the wrong "
                                       "thing first.")})))}

   {:law/id      :refs/a-site-slice-is-exactly-the-name
    :law/rung    :rung/module
    :law/needs   #{[:refs]}
    :law/inputs  #{:root :ref-id}
    :law/summary "Each site's [col, end-col) on its line is the declaration's name, which is what a rename splices."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [{:keys [root ref-id]} fixture
                         {:keys [sites name]} (call ctx [:refs] root ref-id {})
                         read-line (memoize
                                    (fn [f] (lines (slurp (str root "/" f)))))
                         wrong (keep (fn [{:keys [file line col end-col] :as s}]
                                       (let [ls (read-line file)
                                             l (get ls (dec line))
                                             sliced (when (and l (<= end-col (inc (count l))))
                                                      (subs l (dec col) (dec end-col)))]
                                         (when-not (= name sliced)
                                           (assoc (select-keys s [:file :line :col :end-col])
                                                  :sliced sliced))))
                                     sites)]
                     (or (empty? wrong)
                         {:detail (str (count wrong) " of " (count sites)
                                       " sites do not slice to " (pr-str name) ", e.g. "
                                       (pr-str (first wrong))
                                       ". :end-col is END-EXCLUSIVE.")})))}

   {:law/id      :check/conforms-to-check-answer
    :law/rung    :rung/module
    :law/needs   #{[:check]}
    :law/inputs  #{:root}
    :law/summary "The module gate answers a CheckAnswer naming every run it made."
    :law/check   (fn [{:keys [fixture] :as ctx}]
                   (let [a (call ctx [:check] (:root fixture) [] {:skip-tests? true})]
                     (cond
                       (failed? a) {:detail (str "check refused the root: " (pr-str a))}
                       (not (ls/valid-check-answer? a)) {:detail (pr-str a)}
                       (empty? (:runs a)) {:detail "a passing check that names no run has gated nothing"}
                       :else true)))}])

;; =============================================================================
;; The open law set
;; =============================================================================

(def evidence-laws
  "Laws over the `:evidence` entry, run in memory over fixture declarations.

   The judgement itself lives in `hive-shape.lang.evidence`; these laws hold
   a tier to the CONTRACT of its two primitives and to the two declarations
   the fixture names. Every one of them skips when the tier omits `:evidence`,
   because a tier at the structural rung is not a tier that failed to prove."
  [{:law/id      :evidence/contract-is-a-malli-function-schema
    :law/rung    :rung/behaviour
    :law/needs   #{[:evidence :contract]}
    :law/inputs  #{:provable-decl}
    :law/summary "The contract of the provable declaration is a Contract whose schema malli compiles as a function schema."
    :law/check   (fn [{:keys [tier fixture]}]
                   (let [c (ev/contract tier (:provable-decl fixture))]
                     (cond
                       (nil? c) {:detail "the tier states no contract for the fixture's provable declaration"}
                       (:error c) {:detail (pr-str c)}
                       (not (ls/valid-contract? c)) {:detail (pr-str c)}
                       :else
                       (let [s (try (m/schema (:schema c)) (catch Throwable t t))]
                         (cond
                           (instance? Throwable s) {:detail (str "malli refuses the schema: " (ex-message s))}
                           (not= :=> (m/type s)) {:detail (str "contract schema is a " (m/type s) ", not :=>")}
                           :else true)))))}

   {:law/id      :evidence/lowering-names-distinct-parameters
    :law/rung    :rung/behaviour
    :law/needs   #{[:evidence :lower]}
    :law/inputs  #{:provable-decl}
    :law/summary "The lowering of the provable declaration is a Lowering whose parameters are distinct symbols."
    :law/check   (fn [{:keys [tier fixture]}]
                   (let [l (ev/lower tier (:provable-decl fixture))]
                     (cond
                       (:error l) {:detail (pr-str l)}
                       (not (ls/valid-lowering? l)) {:detail (pr-str l)}
                       (not= (count (:params l)) (count (distinct (:params l))))
                       {:detail (str "repeated parameter in " (pr-str (:params l)))}
                       :else true)))}

   {:law/id      :evidence/contract-arity-matches-the-lowering
    :law/rung    :rung/behaviour
    :law/needs   #{[:evidence :contract] [:evidence :lower]}
    :law/inputs  #{:provable-decl}
    :law/summary "The contract's :arity, its :cat count and the lowering's parameter count agree."
    :law/check   (fn [{:keys [tier fixture]}]
                   (let [d (:provable-decl fixture)
                         c (ev/contract tier d)
                         l (ev/lower tier d)]
                     (cond
                       (or (nil? c) (:error c)) {:detail (str "no contract: " (pr-str c))}
                       (:error l) {:detail (str "no lowering: " (pr-str l))}
                       :else
                       (let [cat-n (some-> (:schema c) second rest count)
                             n (count (:params l))]
                         (or (= n cat-n (:arity c))
                             {:detail (str "lowering params " n ", contract :cat " cat-n
                                           ", contract :arity " (:arity c))})))))}

   {:law/id      :evidence/the-provable-declaration-is-provable
    :law/rung    :rung/behaviour
    :law/needs   #{[:evidence :contract] [:evidence :lower]}
    :law/inputs  #{:provable-decl}
    :law/summary "The fixture's provable declaration is judged provable, with no reasons."
    :law/check   (fn [{:keys [tier fixture]}]
                   (let [p (ev/provable tier (:provable-decl fixture))]
                     (cond
                       (not (ls/valid-provable-answer? p)) {:detail (pr-str p)}
                       (not (:provable? p)) {:detail (str "judged unprovable: " (pr-str (:details p)))}
                       (seq (:reasons p)) {:detail "provable, yet reasons were reported"}
                       :else true)))}

   {:law/id      :evidence/the-unprovable-declaration-is-refused-with-a-reason
    :law/rung    :rung/behaviour
    :law/needs   #{[:evidence :contract] [:evidence :lower]}
    :law/inputs  #{:unprovable-decl}
    :law/summary "The fixture's unprovable declaration is judged unprovable, names a reason, and lift refuses it."
    :law/check   (fn [{:keys [tier fixture]}]
                   (let [d (:unprovable-decl fixture)
                         p (ev/provable tier d)
                         l (ev/lift tier d)]
                     (cond
                       (:provable? p) {:detail "the unprovable declaration was judged provable. Either the fixture is wrong or the judgement gates nothing."}
                       (empty? (:reasons p)) {:detail "unprovable, yet no reason was named"}
                       (not (:error l)) {:detail "lift answered forms for an unprovable declaration"}
                       :else true)))}

   {:law/id      :evidence/lift-answers-readable-kernel-forms
    :law/rung    :rung/behaviour
    :law/needs   #{[:evidence :contract] [:evidence :lower]}
    :law/inputs  #{:provable-decl}
    :law/summary "lift answers a LiftAnswer whose forms read back as the same data, so a kernel session can be handed them as text."
    :law/check   (fn [{:keys [tier fixture]}]
                   (let [a (ev/lift tier (:provable-decl fixture))]
                     (cond
                       (:error a) {:detail (pr-str a)}
                       (not (ls/valid-lift-answer? a)) {:detail (pr-str a)}
                       (not= 2 (count (:forms a))) {:detail (str (count (:forms a)) " forms; expected the m/=> and the a/defn")}
                       (not= (:forms a) (read-string (str "[" (str/join " " (map pr-str (:forms a))) "]")))
                       {:detail "the forms do not survive pr-str/read-string"}
                       :else true)))}])

(def ^:private extra-laws
  "Laws registered beyond the built-in set."
  (atom []))

(def valid-law?
  "True iff `l` conforms to Law."
  (m/validator Law))

(defn register-law!
  "Add `l` to the law set every later `conform` runs. Returns `l`.

   Refuses a value that is not a Law. Re-registering the same `:law/id`
   replaces the earlier one, so a tier may sharpen a built-in law rather than
   run beside it."
  [l]
  (when-not (valid-law? l)
    (throw (ex-info "not a Law" {:law l})))
  (swap! extra-laws (fn [ls] (conj (vec (remove #(= (:law/id %) (:law/id l)) ls)) l)))
  l)

(defn unregister-law!
  "Remove the registered law with `id`. Returns nil."
  [id]
  (swap! extra-laws (fn [ls] (vec (remove #(= (:law/id %) id) ls))))
  nil)

(defn laws
  "Every law `conform` will consider, built-in first."
  []
  (let [extra @extra-laws
        ids (into #{} (map :law/id) extra)]
    (into (vec (remove #(ids (:law/id %))
                       (concat descriptor-laws behaviour-laws evidence-laws module-laws)))
          extra)))

;; =============================================================================
;; Running them
;; =============================================================================

(defn- skip-reason
  "Why `law` cannot run against `ctx`, or nil when it can."
  [{:keys [tier fixture]} law]
  (or (when-let [missing (seq (remove #(entry-symbol tier %) (:law/needs law)))]
        {:reason :missing-entry :missing (vec missing)})
      (when-let [missing (seq (remove #(some? (get fixture %)) (:law/inputs law)))]
        {:reason :missing-input :missing (vec missing)})))

(defn- run-law
  "Run one law against `ctx`, answering a result row. Never throws."
  [ctx {:keys [law/id law/rung law/check] :as law}]
  (let [t0 (System/nanoTime)
        outcome (try
                  (let [v (check ctx)]
                    (cond
                      (true? v) {:ok true}
                      (map? v) {:ok false :detail (:detail v)}
                      :else {:ok false :detail (str "law answered " (pr-str v))}))
                  (catch Throwable t
                    {:ok false
                     :detail (str (.getSimpleName (class t)) ": " (ex-message t)
                                  (when-let [d (ex-data t)] (str " " (pr-str d))))}))]
    (merge {:law id :rung rung :summary (:law/summary law)
            :ms (long (/ (- (System/nanoTime) t0) 1000000))}
           outcome)))

(defn conform
  "Run every applicable law against `tier` and answer a report.

   Asserts nothing. `:ok` is true when no law FAILED, which is not the same as
   every law having run: read `:skips` and `:rungs` before believing a green
   report. A tier given no fixture is measured at :rung/descriptor only.

   fixture: see `Fixture`.

   Answers
     {:tier      keyword
      :ok        boolean
      :rungs     {rung {:ran n :passed n :failed n :skipped n}}
      :runs      [{:law :rung :ok :detail :ms :summary}]
      :skips     [{:law :rung :reason :missing}]}"
  ([tier] (conform tier {}))
  ([tier fixture]
   (let [ctx {:tier tier :fixture fixture :resolve (resolver)}
         all (laws)
         {:keys [runs skips]}
         (reduce (fn [acc law]
                   (if-let [why (skip-reason ctx law)]
                     (update acc :skips conj (merge {:law (:law/id law) :rung (:law/rung law)} why))
                     (update acc :runs conj (run-law ctx law))))
                 {:runs [] :skips []}
                 all)
         by-rung (fn [rung]
                   (let [rs (filter #(= rung (:rung %)) runs)
                         sk (filter #(= rung (:rung %)) skips)]
                     {:ran (count rs)
                      :passed (count (filter :ok rs))
                      :failed (count (remove :ok rs))
                      :skipped (count sk)}))]
     {:tier (:language tier)
      :ok (every? :ok runs)
      :rungs (into {} (map (juxt identity by-rung)) [:rung/descriptor :rung/behaviour :rung/module])
      :runs runs
      :skips skips})))

(defn explain
  "A human-readable rendering of a `conform` report, as a seq of lines.

   Failures first, then the rung tally, then what was skipped and why. Written
   for a CI log, where the thing a reader needs is the failing law's own
   sentence and not a stack trace."
  [{:keys [tier ok rungs runs skips]}]
  (let [failed (remove :ok runs)]
    (concat
     [(str "tier " tier ": " (if ok "conforms" "DOES NOT CONFORM"))]
     (when (seq failed) [""])
     (mapcat (fn [{:keys [law summary detail]}]
               [(str "  FAIL " law) (str "       " summary) (str "       " detail)])
             failed)
     [""]
     (map (fn [[rung {:keys [ran passed failed skipped]}]]
            (format "  %-18s %d/%d passed, %d skipped"
                    (name rung) passed ran skipped))
          rungs)
     (when (seq skips) ["" "  skipped:"])
     (map (fn [{:keys [law reason missing]}]
            (str "    " law " (" (name reason) " " (pr-str missing) ")"))
          skips))))

(m/=> valid-law? [:=> [:cat :any] :boolean])
(m/=> register-law! [:=> [:cat Law] Law])
(m/=> unregister-law! [:=> [:cat :qualified-keyword] :nil])
(m/=> laws [:=> [:cat] [:vector Law]])
(m/=> conform [:function
               [:=> [:cat ls/LangTier] :map]
               [:=> [:cat ls/LangTier Fixture] :map]])
(m/=> explain [:=> [:cat :map] [:sequential :string]])
