(ns hive-shape.lang.evidence.infix
  "C-like infix expression text -> a Clojure form. Pure.

   The one piece of body lowering every foreign tier shares. Go, Zig, Rust,
   Elm and Python all spell arithmetic and comparison the same way inside an
   expression; what differs between them is the statement around it, and the
   tier keeps that. A tier hands this reader the text of one expression and
   receives the form the kernel surface reads: `a + b * 2` is `(+ a (* b 2))`.

   The grammar is deliberately the KERNEL FRAGMENT and nothing wider:
   identifiers, natural-number literals, `+ - * / %`, the six comparisons,
   parentheses and calls `f(a, b)`. `/` reads as `quot` and `%` as `rem`,
   because the kernel's division is floor division and Clojure's `/` on
   integers is a Ratio; lowering `/` to `/` would make a verified definition
   mean something other than the source it came from.

   Total: an answer is `{:form f}` or `{:error kw :at n}`, and nothing here
   throws. A member access, a string, a float or a unary minus is a NAMED
   refusal, so a tier can report why a body was not lowered rather than that
   it was not."
  (:require [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Tokens
;; =============================================================================

(def ^:private two-char-ops #{"<=" ">=" "==" "!="})
(def ^:private one-char-ops #{"+" "-" "*" "/" "%" "<" ">"})

(defn- ident-start? [c] (or (Character/isLetter ^char c) (= \_ c)))
(defn- ident-part? [c] (or (Character/isLetterOrDigit ^char c) (= \_ c)))
(defn- digit? [c] (Character/isDigit ^char c))

(defn- token-at
  "The token starting at index `i` of `s`, as `[token next-index]`, or an
   error map. `s` is known to have a non-blank char at `i`."
  [^String s i]
  (let [c (.charAt s i)
        n (count s)]
    (cond
      (ident-start? c)
      (let [j (loop [j (inc i)] (if (and (< j n) (ident-part? (.charAt s j))) (recur (inc j)) j))]
        [{:t :ident :v (subs s i j) :at i} j])

      (digit? c)
      (let [j (loop [j (inc i)] (if (and (< j n) (digit? (.charAt s j))) (recur (inc j)) j))]
        (if (and (< j n) (or (= \. (.charAt s j)) (ident-part? (.charAt s j))))
          {:error :unsupported-literal :at i}
          [{:t :nat :v (Long/parseLong (subs s i j)) :at i} j]))

      (and (< (inc i) n) (two-char-ops (subs s i (+ i 2))))
      [{:t :op :v (subs s i (+ i 2)) :at i} (+ i 2)]

      (one-char-ops (str c)) [{:t :op :v (str c) :at i} (inc i)]
      (= \( c)               [{:t :lparen :at i} (inc i)]
      (= \) c)               [{:t :rparen :at i} (inc i)]
      (= \, c)               [{:t :comma :at i} (inc i)]
      :else                  {:error :unexpected-char :at i :char (str c)})))

(defn tokenize
  "`s` -> `{:tokens [...]}` or `{:error kw :at n}`. Pure."
  [s]
  (let [s (str s) n (count s)]
    (loop [i 0 acc []]
      (cond
        (>= i n) {:tokens acc}
        (Character/isWhitespace (.charAt s i)) (recur (inc i) acc)
        :else (let [r (token-at s i)]
                (if (map? r)
                  r
                  (recur (second r) (conj acc (first r)))))))))

;; =============================================================================
;; Pratt parsing
;; =============================================================================

(def ^:private binding-power
  "Operator -> left binding power. Higher binds tighter. All left-associative."
  {"==" 1 "!=" 1
   "<" 2 "<=" 2 ">" 2 ">=" 2
   "+" 3 "-" 3
   "*" 4 "/" 4 "%" 4})

(def ^:private op->head
  "Operator spelling -> the head symbol the kernel surface reads."
  {"+" '+ "-" '- "*" '* "/" 'quot "%" 'rem
   "<" '< "<=" '<= ">" '> ">=" '>= "==" '== "!=" '!=})

(declare parse-expr)

(defn- peek-tok [st] (get (:tokens st) (:pos st)))
(defn- advance [st] (update st :pos inc))
(defn- fail [st reason & [extra]]
  (merge {:error reason :at (or (:at (peek-tok st)) (count (:src st)))} extra))

(defn- parse-args
  "After `(` of a call: zero or more comma-separated expressions up to `)`.
   Answers `[args st]` or an error map."
  [st]
  (if (= :rparen (:t (peek-tok st)))
    [[] (advance st)]
    (loop [st st args []]
      (let [r (parse-expr st 0)]
        (if (map? r)
          r
          (let [[e st] r
                args (conj args e)
                t (peek-tok st)]
            (case (:t t)
              :comma  (recur (advance st) args)
              :rparen [args (advance st)]
              (fail st :expected-comma-or-rparen))))))))

(defn- parse-primary
  "An identifier, a call, a literal or a parenthesised expression."
  [st]
  (let [t (peek-tok st)]
    (case (:t t)
      :nat   [(:v t) (advance st)]
      :ident (let [st (advance st)]
               (if (= :lparen (:t (peek-tok st)))
                 (let [r (parse-args (advance st))]
                   (if (map? r)
                     r
                     (let [[args st] r] [(list* (symbol (:v t)) args) st])))
                 [(symbol (:v t)) st]))
      :lparen (let [r (parse-expr (advance st) 0)]
                (if (map? r)
                  r
                  (let [[e st] r]
                    (if (= :rparen (:t (peek-tok st)))
                      [e (advance st)]
                      (fail st :expected-rparen)))))
      :op    (if (= "-" (:v t)) (fail st :unary-minus) (fail st :unexpected-operator))
      nil    (fail st :unexpected-end)
      (fail st :unexpected-token))))

(defn- parse-expr
  "Precedence climbing from `min-bp`. Answers `[form st]` or an error map."
  [st min-bp]
  (let [r (parse-primary st)]
    (if (map? r)
      r
      (loop [[lhs st] r]
        (let [t (peek-tok st)]
          (if-let [bp (and (= :op (:t t)) (binding-power (:v t)))]
            (if (> bp min-bp)
              (let [r (parse-expr (advance st) bp)]
                (if (map? r)
                  r
                  (let [[rhs st] r]
                    (recur [(list (op->head (:v t)) lhs rhs) st]))))
              [lhs st])
            [lhs st]))))))

(defn read-expr
  "`s` -> `{:form f}` or `{:error kw :at n}`. Pure and total.

   Binary operators are left-associative at the usual C precedence, so the
   form nests exactly as the source would evaluate. The reader is FAITHFUL:
   `>` reads as `>` and `!=` as `!=`; deciding what the kernel accepts is
   `hive-shape.lang.evidence.kernel`'s job, not the reader's."
  [s]
  (try
    (let [tk (tokenize s)]
      (if (:error tk)
        tk
        (let [st {:tokens (:tokens tk) :pos 0 :src (str s)}]
          (if (empty? (:tokens tk))
            {:error :empty :at 0}
            (let [r (parse-expr st 0)]
              (cond
                (map? r) r
                (peek-tok (second r)) (fail (second r) :trailing-input)
                :else {:form (first r)}))))))
    (catch Throwable t
      {:error :reader-fault :at 0 :detail (ex-message t)})))

(m/=> tokenize [:=> [:cat :any] :map])
(m/=> read-expr [:=> [:cat :any] :map])
