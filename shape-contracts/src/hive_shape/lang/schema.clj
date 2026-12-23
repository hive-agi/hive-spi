(ns hive-shape.lang.schema
  "What a FOREIGN language tier is, as a malli value object.

   A tier names its entry points as SYMBOLS, not vars: a var would load the
   namespace it points at, so reading a tier costs one deref and resolution
   happens at call time, in the consumer.

   `:parse` and `:formatter` are nilable. Every other entry either names a
   symbol that resolves or the tier is wrong.

   THE SINGLE DEFINITION. A tier library validates its own descriptor against
   this schema; the registry admits nothing that fails it."
  (:require [malli.core :as m]
            [clojure.string :as str]))

(def Extension
  "A source-file extension as stored: no leading dot, matched case-sensitively."
  [:and :string [:re #"^[^.\s][^\s]*$"]])

(def Comment
  "How a language spells comments. `:block` is [open close], and is OPTIONAL
   because not every language has one: Zig's tokenizer knows only
   `line_comment`, `doc_comment` and `container_doc_comment`, and `zig
   ast-check` rejects `/* */` outright. A tier for such a language states the
   absence by omitting the key rather than inventing a delimiter pair its
   compiler would refuse."
  [:map {:closed true}
   [:line :string]
   [:block {:optional true} [:tuple :string :string]]])

(def Render
  "Entry points that turn tier data back into source text."
  [:map {:closed true}
   [:file :symbol]
   [:node :symbol]])

(def Edit
  "Entry points that replace or insert a top-level declaration.

   `:delete-decl` is OPTIONAL: a tier that can only replace still edits, and
   a consumer asks `contains?` before offering the verb."
  [:map {:closed true}
   [:replace-decl      :symbol]
   [:replace-decl-with :symbol]
   [:insert-decl-after :symbol]
   [:delete-decl       {:optional true} :symbol]])

(def Formatter
  "An external formatter and the role it plays. `:oracle` means the tier is
   verified against it but does not call it to produce output."
  [:map {:closed true}
   [:command :string]
   [:role [:enum :oracle]]])

(def ImportPath
  "One dependency, spelled the way the language spells it in a file header:
   a Go import path, a Clojure namespace, a Python module."
  [:and :string [:fn {:error/message "must not be blank"}
                 (complement str/blank?)]])

(def ImportOps
  "What to change about a file's dependency declarations.

   Both keys are optional and a missing one means `do nothing`, so `{}` is the
   identity edit. `:remove` names paths to drop; a path that is not there is
   not an error, because the caller asking for an absent import to be gone
   already has what it wants. `:add` names paths to introduce, and a path
   already present is likewise a no-op. A tier applies `:remove` before
   `:add`, so naming a path in both is a re-spelling rather than a race."
  [:map {:closed true}
   [:remove {:optional true} [:sequential ImportPath]]
   [:add    {:optional true} [:sequential ImportPath]]])

(def valid-import-ops?
  "Predicate form of ImportOps, for a tier gating its own input."
  (m/validator ImportOps))

(def Evidence
  "Entry points that state what a declaration's TYPES and BODY are, in the
   two shapes every verification projection derives from.

   `:contract` answers the declaration's own signature as ONE malli function
   schema, `(f decl [opts]) -> Contract | nil`. `:lower` answers the body in
   the Clojure-shaped kernel surface, `(f decl [opts]) -> Lowering | {:error
   :reason}`. `hive-shape.lang.evidence` derives `provable?` and `lift` from
   the pair; a tier never judges provability itself."
  [:map {:closed true}
   [:contract :symbol]
   [:lower    :symbol]])

(def LangTier
  "A language tier: what it can do, and by which name.

   `:index` and `:refs` are the OPTIONAL entries. A tier that can enumerate
   a whole module's declarations and relations names `:index`, and a
   consumer that indexes code plugs the tier in as an analyzer; it answers
   `(f root opts) -> IndexAnswer | {:error :reason}`, and with
   `{:probe? true}` answers `{:available? bool}` without indexing. A tier
   that can find every reference to one declaration names `:refs`, which
   answers `(f root id opts) -> RefsAnswer | {:error :reason}`, and is what
   a rename is planned from.

   `:imports` edits a file's DEPENDENCY DECLARATIONS, the header naming what
   the file may refer to: `(f source ImportOps) -> source | {:error :reason}`.
   It is separate from `:edit` because those declarations are not top-level
   declarations addressable by qn, and it is a tier entry rather than a
   consumer's string surgery because what the header looks like, and whether
   an unused entry is fatal, is the language's business: an orphaned import
   fails a Go build where an unused Clojure require only lints.

   `:evidence` is OPTIONAL and is how a tier reaches the verification
   ladder: its `:contract` states a declaration's own signature as one malli
   function schema and its `:lower` states the body in the kernel surface.
   `hive-shape.lang.evidence` derives `provable?` and `lift` from the pair.
   A tier that omits it is a tier whose declarations stand at the structural
   rung and no higher, which is a stated limit and not a failure."
  [:map {:closed true}
   [:language   :keyword]
   [:extensions [:set Extension]]
   [:comment    Comment]
   [:render     Render]
   [:extent     :symbol]
   [:edit       Edit]
   [:verify     :symbol]
   [:validate   :symbol]
   [:formatter  [:maybe Formatter]]
   [:parse      [:maybe :symbol]]
   [:index      {:optional true} [:maybe :symbol]]
   [:refs       {:optional true} [:maybe :symbol]]
   [:check      {:optional true} [:maybe :symbol]]
   [:pattern    {:optional true} [:maybe :symbol]]
   [:imports    {:optional true} [:maybe :symbol]]
   [:evidence   {:optional true} [:maybe Evidence]]])

(def PatternAnswer
  "What a `:pattern` entry answers for one source snippet: the snippet as the
   tier's own form data with HOLES where the snippet named placeholders, so
   `hive-shape.lang.unify` can match and substitute it against parsed
   declarations. `:role` says what the snippet was read as. `(f snippet opts)
   -> PatternAnswer | {:error :reason}`."
  [:map
   [:node  :some]
   [:role  [:enum :expr :stmt :decl]]
   [:holes [:set :keyword]]])

(def valid-pattern-answer?
  "True iff `a` conforms to PatternAnswer."
  (m/validator PatternAnswer))

(def Contract
  "What a `:contract` entry answers for one declaration: its own type
   signature as ONE malli function schema, `[:=> [:cat p1 p2] ret]`.

   `:schema` is a malli form, not a compiled schema, so a consumer can print
   it, register it with `m/=>`, project it with `hive-spi.schema.typed`, or
   hand it to ansatz, all from the same value.

   `:unmapped` names every type spelling the tier could not map, each of
   which became `:any` in `:schema`. It is REQUIRED, empty when nothing was
   lost, because `[:cat :any]` generates and catches nothing and a consumer
   must be able to tell a total contract from one with holes in it.

   `:arity` is the parameter count, so a consumer holding only the contract
   can check it against a lowering."
  [:map {:closed false}
   [:schema   :any]
   [:unmapped [:vector :string]]
   [:arity    nat-int?]])

(def Lowering
  "What a `:lower` entry answers for one declaration: its body in the
   Clojure-shaped kernel surface, over its own parameter names.

   `:body` is a form built from the kernel fragment, `(+ a b)`, `(if (< a b)
   a b)`, a call of `:name` for recursion. `hive-shape.lang.evidence.kernel`
   judges whether it stays inside the fragment; a tier that cannot lower a
   body answers `{:error :reason}` instead and never a partial form."
  [:map {:closed false}
   [:name   :symbol]
   [:params [:vector :symbol]]
   [:body   :any]])

(def ProvableAnswer
  "The kernel-eligibility judgement for one declaration.

   `:provable?` true means the contract and the lowering are both inside
   the kernel fragment. It is an ELIGIBILITY claim: the kernel has not
   elaborated anything yet, and no theorem has been proven. `:reasons` is
   empty exactly when `:provable?` is true, and `:details` carries each
   problem with what it saw."
  [:map {:closed false}
   [:provable? :boolean]
   [:reasons   [:vector :keyword]]
   [:details   [:vector :map]]])

(def LiftAnswer
  "The kernel forms for one provable declaration.

   `:forms` are the two plain lists a kernel session evals in order: the
   `m/=>` registration and the `a/defn`. Data, so a consumer with the kernel
   on its classpath evals them and this library carries no such dependency."
  [:map {:closed false}
   [:name     :symbol]
   [:params   [:vector :symbol]]
   [:body     :any]
   [:contract Contract]
   [:forms    [:vector :any]]])

(def valid-contract?
  "True iff `a` conforms to Contract."
  (m/validator Contract))

(def valid-lowering?
  "True iff `a` conforms to Lowering."
  (m/validator Lowering))

(def valid-provable-answer?
  "True iff `a` conforms to ProvableAnswer."
  (m/validator ProvableAnswer))

(def valid-lift-answer?
  "True iff `a` conforms to LiftAnswer."
  (m/validator LiftAnswer))

(def CheckAnswer
  "What a `:check` entry answers for one module root after an edit landed:
   the language's own module-level gate (a formatter sweep, a vet, a build,
   the tests), each run named with its verdict, so a refusal says WHICH gate
   and quotes what it printed. `(f root files opts) -> CheckAnswer |
   {:error :reason}`; a tier may take `:skip-tests?` in opts."
  [:map
   [:ok   :boolean]
   [:runs [:sequential
           [:map
            [:gate   :string]
            [:ok     :boolean]
            [:output {:optional true} :string]]]]])

(def valid-check-answer?
  "True iff `a` conforms to CheckAnswer."
  (m/validator CheckAnswer))

;; =============================================================================
;; What an :index entry answers
;; =============================================================================

(def index-labels
  "The words an IndexNode's `:label` is chosen from, spelled exactly so.

   A label names the KIND of a declaration, never its name. `Other` is for a
   declaration that is none of the kinds, such as an import: a host does not
   index it as a definition, and the tier says so instead of guessing."
  ["Function" "Method" "Struct" "Interface" "Type" "Class" "Variable"
   "Constant" "Module" "Other"])

(def IndexLabel
  "One of `index-labels`. Closed: a host maps each word onto its own kinds and
   drops a row whose word it does not know."
  (into [:enum] index-labels))

(def IndexNode
  "One addressable declaration a tier's indexer found.

   `:id` is the address every edge is spelled in, and `:module` is the
   namespace half of it, so a consumer keys its own store by the same value
   the edges resolve through. `:file` is RELATIVE to the indexed root."
  [:map
   [:id          :string]
   [:label       IndexLabel]
   [:name        :string]
   [:module      :string]
   [:file        :string]
   [:line        pos-int?]
   [:end-line    pos-int?]
   [:exported    :boolean]
   [:test        :boolean]
   [:doc         {:optional true} :string]
   [:signature   {:optional true} :string]
   [:return-type {:optional true} :string]
   [:parent      {:optional true} :string]
   [:receiver    {:optional true} :string]])

(def IndexRelation
  "The relations a tier may report. Closed: each names ONE kind of edge with
   a language-neutral meaning, and a consumer maps them onto its own graph
   vocabulary by name."
  [:enum :calls :usage :inherits :defines-method :imports :tests :writes :raises])

(def IndexEdge
  "One relation between two `IndexNode` ids."
  [:map
   [:from       :string]
   [:to         :string]
   [:rel        IndexRelation]
   [:line       {:optional true} pos-int?]
   [:confidence {:optional true} number?]])

(def IndexPackage
  "One compilation unit the indexer walked, and whether it checked cleanly.
   `:errors` is present only when the unit had some: an empty vector would
   claim a check that may not have run."
  [:map
   [:module      :string]
   [:dir         :string]
   [:name        :string]
   [:import-path {:optional true} :string]
   [:files       nat-int?]
   [:test-files  nat-int?]
   [:errors      {:optional true} [:sequential :string]]])

(def IndexAnswer
  "What a tier's `:index` entry answers for one module root.

   `:errors` are module-level failures that cost coverage, not correctness:
   a package that did not type-check still yields its declarations, and the
   answer says which one it was rather than staying silent."
  [:map
   [:root     :string]
   [:language :keyword]
   [:module   {:optional true} [:maybe :string]]
   [:packages [:sequential IndexPackage]]
   [:nodes    [:sequential IndexNode]]
   [:edges    [:sequential IndexEdge]]
   [:errors   [:sequential :string]]
   [:stats    [:map-of :keyword :int]]])

(def valid-index-answer?
  "True iff `a` conforms to IndexAnswer."
  (m/validator IndexAnswer))

;; =============================================================================
;; What a :refs entry answers
;; =============================================================================

(def RefSite
  "One occurrence of a declaration's NAME in source: the definition itself or
   a use of it. Coordinates are 1-based line and column of the identifier's
   first character, and `:end-col` is END-EXCLUSIVE, so the identifier is
   exactly `[col, end-col)` on that line and a rename splices that range.
   `:file` is RELATIVE to the indexed root.

   `:confidence` is OPTIONAL and says how sure the tier is that this site
   denotes the declaration the id names, on the same 0.0-1.0 scale
   `IndexEdge` already uses. A tier that resolves names by SCOPE reports it;
   a purely lexical tier omits it, and omission reads as `unknown`, never as
   1.0. It exists because a rename is planned from this answer: a site the
   tier believes at 0.3 is one a human should see before it is spliced, and a
   scan that cannot tell 1.0 from 0.3 must review every site or none."
  [:map
   [:file    :string]
   [:line    pos-int?]
   [:col     pos-int?]
   [:end-col pos-int?]
   [:kind    [:enum :def :use]]
   [:text    :string]
   [:confidence {:optional true} number?]])

(def RefsAnswer
  "Every site of one declaration, addressed by the same id an IndexAnswer
   node carries. `:sites` includes the definition. `:errors` are
   module-level failures that may have cost sites, never silence."
  [:map
   [:root   :string]
   [:id     :string]
   [:name   :string]
   [:sites  [:sequential RefSite]]
   [:errors [:sequential :string]]])

(def valid-refs-answer?
  "True iff `a` conforms to RefsAnswer."
  (m/validator RefsAnswer))

(defn explain-refs-answer
  "malli explanation of why `a` is not a RefsAnswer, or nil when it is."
  [a]
  (m/explain RefsAnswer a))

(defn explain-index-answer
  "malli explanation of why `a` is not an IndexAnswer, or nil when it is."
  [a]
  (m/explain IndexAnswer a))

(def valid-tier?
  "True iff `t` conforms to LangTier."
  (m/validator LangTier))

(defn explain-tier
  "malli explanation of why `t` is not a LangTier, or nil when it is."
  [t]
  (m/explain LangTier t))

(defn entry-symbols
  "Every symbol `t` names, in one flat vector. Pure.

   Derived by walking the tier, so an entry point added to LangTier is
   enumerated without editing this fn. Consumers probe availability by
   resolving these."
  [t]
  (->> (tree-seq coll? #(if (map? %) (vals %) (seq %)) t)
       (filter symbol?)
       distinct
       vec))

(m/=> explain-tier [:=> [:cat :any] [:maybe :map]])

(m/=> valid-tier? [:=> [:cat :any] :boolean])

(m/=> explain-index-answer [:=> [:cat :any] [:maybe :map]])

(m/=> valid-index-answer? [:=> [:cat :any] :boolean])

(m/=> explain-refs-answer [:=> [:cat :any] [:maybe :map]])

(m/=> valid-refs-answer? [:=> [:cat :any] :boolean])

(m/=> valid-check-answer? [:=> [:cat :any] :boolean])

(m/=> valid-pattern-answer? [:=> [:cat :any] :boolean])

(m/=> valid-contract? [:=> [:cat :any] :boolean])
(m/=> entry-symbols [:=> [:cat [:maybe :map]] [:vector :symbol]])
