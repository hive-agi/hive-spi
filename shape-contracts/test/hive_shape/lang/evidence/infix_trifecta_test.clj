(ns hive-shape.lang.evidence.infix-trifecta-test
  "Golden + property + mutation over the shared infix reader.

   The property is the one a reader owes: printing a form back in the
   reader's own grammar and reading it again is the identity. `unparse`
   lives here rather than in the library because nothing in the library
   needs source text back from a form; the test does, to generate inputs
   from the grammar instead of from a fixed list.

   Every mutant answers WITHOUT calling the fn it replaces, so a surviving
   mutant means the assertions are decorative."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape.lang.evidence.infix :as infix]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; A generator over the grammar, and the unparser that closes the loop
;; =============================================================================

(def ^:private head->op
  '{+ "+" - "-" * "*" quot "/" rem "%"
    < "<" <= "<=" > ">" >= ">=" == "==" != "!="})

(def ^:private precedence
  '{== 1 != 1 < 2 <= 2 > 2 >= 2 + 3 - 3 * 4 quot 4 rem 4})

(defn- unparse
  "A form from the fragment -> source text that reads back to it.

   Parenthesises a child whenever its precedence is not strictly higher
   than its parent's on the right, or lower on the left, which is exactly
   what left-associativity at C precedence demands."
  [form]
  (cond
    (symbol? form) (name form)
    (integer? form) (str form)
    (seq? form)
    (let [[h a b] form]
      (if-let [op (head->op h)]
        (let [p (precedence h)
              wrap (fn [x right?]
                     (let [s (unparse x)]
                       (if (and (seq? x) (head->op (first x))
                                (let [q (precedence (first x))]
                                  (if right? (<= q p) (< q p))))
                         (str "(" s ")")
                         s)))]
          (str (wrap a false) " " op " " (wrap b true)))
        (str (name h) "(" (str/join ", " (map unparse (rest form))) ")")))))

(def gen-ident
  (gen/elements '[a b n x y acc count_ total]))

(def gen-form
  (gen/recursive-gen
   (fn [inner]
     (gen/one-of
      [(gen/let [h (gen/elements (keys head->op)) a inner b inner] (list h a b))
       (gen/let [f (gen/elements '[f g self]) args (gen/vector inner 0 3)] (list* f args))]))
   (gen/one-of [gen-ident (gen/choose 0 99)])))

(defspec unparse-then-read-is-the-identity 200
  (prop/for-all [form gen-form]
    (= {:form form} (infix/read-expr (unparse form)))))

;; =============================================================================
;; Golden + mutation
;; =============================================================================

(deftrifecta read-expr-trifecta hive-shape.lang.evidence.infix/read-expr
  {:golden-path "test/golden/structural/infix-read-expr.edn"
   :cases {:sum "a + b"
           :precedence "a + b * 2"
           :left-assoc "a - b - c"
           :parens "(a + b) * c"
           :comparison "a <= b"
           :call "f(a, b + 1)"
           :nullary-call "f()"
           :nested-call "f(g(a), 2)"
           :division-is-quot "a / b"
           :modulo-is-rem "a % b"
           :inequality-reads-faithfully "a != b"
           :empty ""
           :trailing "a b"
           :unary-minus "-a"
           :float "1.5"
           :member-access "o.x"
           :string "\"s\""
           :unbalanced "(a + b"}
   :gen (gen/fmap unparse gen-form)
   :num-tests 150
   :mutations [["always-empty-error" (fn [_] {:error :empty :at 0})]
               ["single-symbol" (fn [s] {:form (symbol (str/trim (str s)))})]
               ["right-assoc"
                (fn [s]
                  (let [parts (str/split (str/trim (str s)) #"\s*\+\s*")]
                    {:form (reduce (fn [acc p] (list '+ (symbol p) acc))
                                   (symbol (last parts)) (reverse (butlast parts)))}))]
               ["flat-precedence"
                (fn [s]
                  (let [toks (str/split (str/trim (str s)) #"\s+")]
                    (if (= 1 (count toks))
                      {:form (symbol (first toks))}
                      {:form (reduce (fn [acc [op x]] (list ({"+" '+ "*" '*} op '+) acc (symbol x)))
                                     (symbol (first toks))
                                     (partition 2 (rest toks)))})))]]})

(deftest a-refusal-names-where
  (testing "every error carries the index it stopped at"
    (doseq [s ["-a" "a b" "(a" "o.x" "1.5" "a + "]]
      (let [r (infix/read-expr s)]
        (is (:error r) s)
        (is (nat-int? (:at r)) s)))))
