(ns hive-shape.lang.reference
  "A complete language tier, for a language small enough to read in one sitting.

   The contract in `hive-shape.lang.schema` is a set of malli value objects
   and prose. This namespace is the same contract as WORKING CODE: every entry
   point LangTier names, implemented once, over a grammar with two constructs.
   It is what `hive-shape.lang.tck` is proven against, and what a tier author
   reads before opening a real tier.

   It ships in the artifact rather than living in the test tree on purpose. A
   reference implementation nobody can `:require` is documentation that cannot
   be executed, and a conformance kit whose only passing subject sits in a
   test tree has no subject a consumer can check it against.

   The language, in full:

       # a doc line
       def name
         a body line

   Declarations are separated by exactly one blank line and a file ends with a
   newline. `verify` states that as a FIXPOINT of render . parse rather than as
   a formatter, which is what a language with no gofmt of its own can do.

   Pure. clojure.string is the only dependency, so requiring this costs a tier
   author nothing they were not already paying for the registry."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-shape.lang.schema :as ls]
            [hive-shape.lang.evidence.infix :as infix]))

;; =============================================================================
;; Parse and render: the two halves of the round-trip law
;; =============================================================================

(defn- blocks
  "The declarations of `source` as `[start-line lines]`, in order."
  [source]
  (let [blocks (map str/split-lines (str/split (str/trimr source) #"\n\n"))
        starts (reductions + 1 (map (comp inc count) blocks))]
    (remove (fn [[_ lines]] (every? str/blank? lines))
            (map vector starts blocks))))

(defn- block->decl
  "One `[start-line lines]` as a declaration. `:line` is the line of its
   `def`, below the doc block."
  [[start lines]]
  (let [doc (vec (take-while #(str/starts-with? % "#") lines))
        [head & body] (drop (count doc) lines)]
    {:doc  doc
     :name (str/trim (subs head 4))
     :line (+ start (count doc))
     :body (mapv #(subs % 2) body)}))

(defn parse
  "Reference source -> {:decls [{:doc [line] :name string :line n :body [line]}]}.

   The inverse of `render-file`. Every byte of the input reaches the answer:
   a parser that drops a doc comment is a parser whose next round-trip deletes
   it, which is the failure `:render/parse-round-trips` exists to catch."
  [source]
  {:decls (mapv block->decl (blocks source))})

(defn render
  "One declaration -> source text, without a trailing newline."
  [{:keys [doc name body]}]
  (str/join "\n" (concat doc [(str "def " name)] (map #(str "  " %) body))))

(defn render-file
  "A File -> source text, newline-terminated."
  [{:keys [decls]}]
  (str (str/join "\n\n" (map render decls)) "\n"))

;; =============================================================================
;; Verify and validate: the gates
;; =============================================================================

(defn verify
  "{:ok source} when `source` is already canonical, {:error ...} otherwise.

   Canonical means `source` is what render . parse answers for it. Stating the
   format as a fixpoint is what lets a tier keep exact line extents without an
   external formatter to appeal to: an edit whose output is not canonical is
   refused, so the next edit against the same file still addresses accurately."
  [source]
  (let [canonical (render-file (parse source))]
    (if (= canonical source)
      {:ok source}
      {:error "source is not canonical" :reason :not-formatted :formatted canonical})))

(defn node?
  "True iff `x` is a declaration of this language."
  [x]
  (and (map? x)
       (string? (:name x))
       (vector? (:body x))))

;; =============================================================================
;; Addressing: extent
;; =============================================================================

(defn- line-vec
  "`source` as a vector of lines, without terminators."
  [source]
  (vec (str/split-lines source)))

(defn extent
  "The line extent of the declaration starting at 1-based `start-line`.

   Returns {:start-line n :end-line n}, both inclusive, or {:error ... :reason ...}.

   With :with-doc? true (the default) the extent grows UPWARD over the
   declaration's doc block, so replacing a declaration also replaces the
   comment describing it. A stale doc comment left on a rewritten declaration
   is a confident, wrong description.

   An out-of-range address is REFUSED rather than clamped. Clamping turns a
   caller's bug into an edit at a line the caller never named."
  ([source start-line] (extent source start-line {}))
  ([source start-line {:keys [with-doc?] :or {with-doc? true}}]
   (let [ls (line-vec source)
         n (count ls)
         i (dec start-line)]
     (cond
       (not (integer? start-line))
       {:error "start-line must be an integer" :reason :invalid-address}

       (or (neg? i) (>= i n))
       {:error (str "start-line " start-line " is outside a " n "-line source")
        :reason :invalid-address :line-count n}

       :else
       (let [end (loop [j i]
                   (if (or (>= j n) (str/blank? (nth ls j))) j (recur (inc j))))
             start (if-not with-doc?
                     start-line
                     (loop [k (dec i)]
                       (if (and (>= k 0) (str/starts-with? (nth ls k) "#"))
                         (recur (dec k))
                         (+ k 2))))]
         {:start-line start :end-line end})))))

;; =============================================================================
;; Editing
;; =============================================================================

(defn- splice
  "Replace lines `from`..`to` of `source` (1-based, inclusive) with `text`.

   `from` greater than `to` is an INSERT at that position rather than an
   error, which is what `insert-decl-after` needs and what keeps the two
   operations one function."
  [source from to text]
  (let [ls (line-vec source)
        head (subvec ls 0 (dec from))
        tail (subvec ls to)
        mid (if (str/blank? text) [] (str/split-lines text))]
    (str (str/join "\n" (concat head mid tail)) "\n")))

(defn replace-decl
  "Replace the declaration at `start-line` with `new-text`.

   Returns {:ok true :source ... :deleted-text ...} or {:error ...}. Pure: the
   caller decides whether the result is ever written."
  ([source start-line new-text] (replace-decl source start-line new-text {}))
  ([source start-line new-text opts]
   (let [{:keys [start-line end-line] :as e} (extent source start-line opts)]
     (if (:error e)
       e
       {:ok true
        :source (splice source start-line end-line (str/trimr new-text))
        :deleted-text (str/join "\n" (subvec (line-vec source) (dec start-line) end-line))}))))

(defn replace-decl-with
  "Render `node` and splice it over the declaration at `start-line`.

   The composition the edit entry exists for: form data in, edited source out,
   with the node never becoming text in the caller."
  [source start-line node]
  (replace-decl source start-line (render node)))

(defn insert-decl-after
  "Insert `new-text` as a declaration after the one at `start-line`,
   separated by exactly one blank line."
  ([source start-line new-text] (insert-decl-after source start-line new-text {}))
  ([source start-line new-text opts]
   (let [{:keys [end-line] :as e} (extent source start-line opts)]
     (if (:error e)
       e
       {:ok true
        :source (splice source (inc end-line) end-line
                        (str "\n" (str/trimr new-text)))}))))

(defn delete-decl
  "Remove the declaration at `start-line`, with one adjacent blank line.

   The following blank line goes with the declaration when there is one, the
   preceding one otherwise. Taking both would fuse two declarations the author
   separated; taking neither leaves a double blank that `verify` refuses."
  ([source start-line] (delete-decl source start-line {}))
  ([source start-line opts]
   (let [{:keys [start-line end-line] :as e} (extent source start-line opts)]
     (if (:error e)
       e
       (let [ls (line-vec source)
             n (count ls)
             text (str/join "\n" (subvec ls (dec start-line) end-line))
             follows? (and (< end-line n) (str/blank? (nth ls end-line)))]
         {:ok true
          :source (splice source
                          (if (or follows? (= 1 start-line)) start-line (dec start-line))
                          (if follows? (inc end-line) end-line)
                          "")
          :deleted-text text})))))

;; =============================================================================
;; The descriptor
;; =============================================================================

;; =============================================================================
;; Evidence: the signature and the body, in the two shapes the ladder reads
;; =============================================================================

(def type-spellings
  "The reference language's type words -> the malli schema each means.
   Four words, because the kernel fragment carries four scalars. `nat` is
   `[:int {:min 0}]`: malli has no `:nat-int` keyword, and a lower bound of
   zero is what ansatz reads as definitionally Nat."
  {"nat" [:int {:min 0}] "int" :int "bool" :boolean "str" :string})

(defn- body-line
  "The rest of the first body line of `decl` starting with `prefix` and a
   space, or nil."
  [decl prefix]
  (some (fn [l] (when (str/starts-with? l (str prefix " ")) (subs l (inc (count prefix)))))
        (:body decl)))

(defn- signature
  "`sig a:nat b:nat -> nat` -> {:params [[\"a\" \"nat\"] ...] :ret \"nat\"}, or nil."
  [decl]
  (when-let [sig (body-line decl "sig")]
    (let [[ps ret] (map str/trim (str/split sig #"->" 2))]
      (when (and ret (not (str/blank? ret)))
        {:params (mapv #(let [[n t] (str/split % #":" 2)] [n (or t "")])
                       (remove str/blank? (str/split ps #"\s+")))
         :ret ret}))))

(defn contract
  "The reference declaration's signature as ONE malli function schema.

   A declaration states its types on a `sig` body line, `sig a:nat b:nat ->
   nat`. A type word outside `type-spellings` becomes `:any` and is named in
   `:unmapped`. A declaration with no `sig` line has no contract: nil."
  ([decl] (contract decl nil))
  ([decl _opts]
   (when-let [{:keys [params ret]} (signature decl)]
     (let [spelled (conj (mapv second params) ret)
           mapped (mapv #(get type-spellings % :any) spelled)]
       {:schema [:=> (into [:cat] (pop mapped)) (peek mapped)]
        :unmapped (vec (remove type-spellings spelled))
        :arity (count params)}))))

(defn lower
  "The reference declaration's body in the kernel surface.

   The body is the expression on a `ret` body line, read by the shared
   infix reader: `ret a + b` -> `(+ a b)`. A declaration with no `sig` line
   cannot name its parameters and one with no `ret` line has no expression;
   both are refusals with a reason, never a partial form."
  ([decl] (lower decl nil))
  ([decl _opts]
   (let [sig (signature decl)
         ret (body-line decl "ret")]
     (cond
       (nil? sig) {:error :no-signature}
       (nil? ret) {:error :no-return}
       :else
       (let [r (infix/read-expr ret)]
         (if (:error r)
           {:error :unsupported-construct :cause (:error r) :at (:at r)}
           {:name (symbol (:name decl))
            :params (mapv (comp symbol first) (:params sig))
            :body (:form r)}))))))

(def descriptor
  "The reference tier, as data.

   Names every REQUIRED LangTier entry and, of the optional ones, only
   `:evidence`. `:formatter` is nil because the format is a fixpoint of this
   library's own render rather than an external command, and `:parse` is
   named because the round-trip law is the point of the example.

   The other optional entries are absent rather than nil where LangTier
   allows it, so `hive-shape.lang.tck` demonstrates SKIPPING against a real
   subject: a tier that cannot index a module is not a tier that fails the
   index laws. `:evidence` is present because the evidence laws need one
   subject that passes them, and a language of two constructs is the
   smallest one that can."
  {:language   :reference
   :extensions #{"ref"}
   :comment    {:line "#" :block ["#|" "|#"]}
   :render     {:file 'hive-shape.lang.reference/render-file
                :node 'hive-shape.lang.reference/render}
   :extent     'hive-shape.lang.reference/extent
   :edit       {:replace-decl      'hive-shape.lang.reference/replace-decl
                :replace-decl-with 'hive-shape.lang.reference/replace-decl-with
                :insert-decl-after 'hive-shape.lang.reference/insert-decl-after
                :delete-decl       'hive-shape.lang.reference/delete-decl}
   :verify     'hive-shape.lang.reference/verify
   :validate   'hive-shape.lang.reference/node?
   :formatter  nil
   :parse      'hive-shape.lang.reference/parse
   :evidence   {:contract 'hive-shape.lang.reference/contract
                :lower    'hive-shape.lang.reference/lower}})

(def sample
  "Canonical source in the reference language, for driving the behaviour rung.

   Three declarations: one documented, so an extent that ignores doc comments
   and one that honours them give different answers; and one carrying a
   `sig` and a `ret` line, so the evidence laws have a declaration the kernel
   fragment carries."
  (str "# greet is the entry point.\n"
       "def greet\n"
       "  print hello\n"
       "\n"
       "def farewell\n"
       "  print bye\n"
       "\n"
       "def add\n"
       "  sig a:nat b:nat -> nat\n"
       "  ret a + b\n"))

(def fixture
  "A `hive-shape.lang.tck` Fixture over `sample`, ready to pass to `conform`.

   `:decl-line` addresses `def greet`, whose doc comment sits above it, and
   `:absent-import` names a path the sample certainly does not declare.
   `:provable-decl` is `add` as `parse` answers it, and `:unprovable-decl`
   is `greet`, which states no signature."
  {:source          sample
   :decl-line       2
   :new-text        "def greet\n  print HELLO"
   :absent-import   "nowhere/at/all"
   :provable-decl   (nth (:decls (parse sample)) 2)
   :unprovable-decl (nth (:decls (parse sample)) 0)})

(defn valid-descriptor?
  "True iff `descriptor` is still a LangTier.

   The schema is the registry's, not a copy: a reference tier that drifted
   from what the registry admits would be teaching the wrong shape."
  []
  (ls/valid-tier? descriptor))

(m/=> parse [:=> [:cat :string] [:map [:decls [:vector :map]]]])
(m/=> render [:=> [:cat :map] :string])
(m/=> render-file [:=> [:cat :map] :string])
(m/=> verify [:=> [:cat :string] :map])
(m/=> node? [:=> [:cat :any] :boolean])
(m/=> extent [:function
              [:=> [:cat :string :any] :map]
              [:=> [:cat :string :any :map] :map]])
(m/=> replace-decl-with [:=> [:cat :string :any :map] :map])
(m/=> valid-descriptor? [:=> [:cat] :boolean])

(m/=> contract [:function
                [:=> [:cat :map] [:maybe :map]]
                [:=> [:cat :map :any] [:maybe :map]]])
(m/=> lower [:function
             [:=> [:cat :map] :map]
             [:=> [:cat :map :any] :map]])

(m/=> replace-decl [:function
                    [:=> [:cat :string :any :string] :map]
                    [:=> [:cat :string :any :string :map] :map]])

(m/=> insert-decl-after [:function
                         [:=> [:cat :string :any :string] :map]
                         [:=> [:cat :string :any :string :map] :map]])

(m/=> delete-decl [:function
                   [:=> [:cat :string :any] :map]
                   [:=> [:cat :string :any :map] :map]])
