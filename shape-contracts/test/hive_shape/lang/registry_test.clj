(ns hive-shape.lang.registry-test
  "The tier registry's admission rules and its lookup laws."
  (:require [clojure.test :refer [deftest is testing use-fixtures are]]
            [hive-shape.lang.registry :as reg]
            [hive-shape.lang.schema :as ls]))

(defn- clean-registry [f]
  (reg/clear!)
  (try (f) (finally (reg/clear!))))

(use-fixtures :each clean-registry)

(def ^:private go-tier
  {:language   :go
   :extensions #{"go"}
   :comment    {:line "//" :block ["/*" "*/"]}
   :render     {:file 'acme.go.render/render-file
                :node 'acme.go.render/render}
   :extent     'acme.go.edit/decl-extent
   :edit       {:replace-decl      'acme.go.edit/replace-decl
                :replace-decl-with 'acme.go.edit/replace-decl-with
                :insert-decl-after 'acme.go.edit/insert-decl-after}
   :verify     'acme.go.edit/verify
   :validate   'acme.go.schema/node?
   :formatter  {:command "gofmt" :role :oracle}
   :parse      nil})

(def ^:private rust-tier
  (assoc go-tier
         :language :rust
         :extensions #{"rs"}
         :formatter {:command "rustfmt" :role :oracle}
         :parse 'acme.rust.parse/parse))

;; =============================================================================
;; Schema
;; =============================================================================

(deftest a-tier-with-every-entry-is-valid
  (is (ls/valid-tier? go-tier))
  (is (nil? (ls/explain-tier go-tier))))

(deftest formatter-and-parse-are-the-only-nilable-entries
  (is (ls/valid-tier? (assoc go-tier :formatter nil)))
  (is (ls/valid-tier? (assoc go-tier :parse nil)))
  (testing "a missing key is not the same as a nil one"
    (is (not (ls/valid-tier? (dissoc go-tier :verify))))
    (is (not (ls/valid-tier? (assoc go-tier :verify nil))))))

(deftest a-tier-is-closed
  (is (not (ls/valid-tier? (assoc go-tier :extra 1)))))

(deftest index-and-refs-are-the-optional-entries
  (testing "absent, nil, or a symbol are all a valid tier"
    (is (ls/valid-tier? go-tier))
    (is (ls/valid-tier? (assoc go-tier :index nil :refs nil)))
    (is (ls/valid-tier? (assoc go-tier
                               :index 'acme.go.index/index-module
                               :refs  'acme.go.refs/refs))))
  (testing "but they are still entry points, so a var is refused"
    (is (not (ls/valid-tier? (assoc go-tier :index #'clojure.core/identity))))
    (is (not (ls/valid-tier? (assoc go-tier :refs #'clojure.core/identity)))))
  (testing "and a named indexer is enumerated with every other entry"
    (is (contains? (set (ls/entry-symbols (assoc go-tier :index 'acme.go.index/index-module)))
                   'acme.go.index/index-module))))

(deftest check-is-optional-and-answers-named-gates
  (is (ls/valid-tier? (assoc go-tier :check 'acme.go.edit/check-module)))
  (is (ls/valid-tier? (assoc go-tier :check nil)))
  (is (ls/valid-check-answer? {:ok false :runs [{:gate "gofmt -l" :ok true}
                                                {:gate "go build ./..." :ok false
                                                 :output "undefined: validate"}]}))
  (is (not (ls/valid-check-answer? {:ok true :runs [{:gate "go vet"}]}))
      "a run without a verdict is not a run"))

(deftest pattern-is-optional-and-answers-a-node-with-holes
  (is (ls/valid-tier? (assoc go-tier :pattern 'acme.go.rewrite/pattern)))
  (is (ls/valid-pattern-answer? {:node '{:go/kind :go/binary :op "==" :left ?x} :role :expr :holes #{:x}}))
  (is (not (ls/valid-pattern-answer? {:node {} :role :snippet :holes #{}}))))

(deftest delete-decl-is-the-optional-edit-entry
  (is (ls/valid-tier? (assoc-in go-tier [:edit :delete-decl] 'acme.go.edit/delete-decl)))
  (testing "the edit map stays closed otherwise"
    (is (not (ls/valid-tier? (assoc-in go-tier [:edit :other] 'acme.go.edit/other))))))

(deftest a-refs-answer-names-every-site-with-an-end-exclusive-column
  (let [answer {:root "/src/acme" :id "internal.store/Memory.Save" :name "Save"
                :sites [{:file "internal/store/store.go" :line 46 :col 18 :end-col 22
                         :kind :def :text "Save"}
                        {:file "internal/order/service.go" :line 67 :col 22 :end-col 26
                         :kind :use :text "Save"}]
                :errors []}]
    (is (ls/valid-refs-answer? answer))
    (is (nil? (ls/explain-refs-answer answer)))
    (is (not (ls/valid-refs-answer? (assoc-in answer [:sites 0 :kind] :maybe))))
    (is (not (ls/valid-refs-answer? (dissoc answer :errors))))))

(def ^:private index-answer
  {:root     "/src/acme"
   :language :go
   :module   "acme.test/acme"
   :packages [{:module "internal.store" :dir "internal/store" :name "store"
               :import-path "acme.test/acme/internal/store" :files 2 :test-files 0}]
   :nodes    [{:id "internal.store/Store" :label "Interface" :name "Store"
               :module "internal.store" :file "internal/store/store.go"
               :line 15 :end-line 18 :exported true :test false}
              {:id "internal.store/Memory.Save" :label "Method" :name "Memory.Save"
               :module "internal.store" :file "internal/store/store.go"
               :line 46 :end-line 54 :exported true :test false
               :parent "Memory" :receiver "*Memory"
               :signature "func (*Memory).Save(o domain.Order) error"
               :return-type "error"}]
   :edges    [{:from "internal.store/Memory.Save" :to "internal.store/Store.Save"
               :rel :inherits :line 46}]
   :errors   []
   :stats    {:packages 1 :nodes 2 :edges 1}})

(deftest an-index-answer-is-rows-with-one-address-vocabulary
  (is (ls/valid-index-answer? index-answer))
  (is (nil? (ls/explain-index-answer index-answer)))
  (testing "a relation outside the closed set is refused"
    (is (not (ls/valid-index-answer?
              (assoc-in index-answer [:edges 0 :rel] :vibes)))))
  (testing "a node without its module half is refused: edges resolve through it"
    (is (not (ls/valid-index-answer?
              (update-in index-answer [:nodes 0] dissoc :module)))))
  (testing "a label is a word of the vocabulary, in its own spelling"
    (are [valid? label] (= valid? (ls/valid-index-answer?
                                   (assoc-in index-answer [:nodes 0 :label] label)))
      true  "Class"
      true  "Other"
      false "class"
      false "Store"))
  (testing "errors are stated, never omitted"
    (is (not (ls/valid-index-answer? (dissoc index-answer :errors))))))

(deftest an-entry-point-must-be-a-symbol-not-a-var
  (is (not (ls/valid-tier? (assoc go-tier :verify #'clojure.core/identity)))))

(deftest entry-symbols-enumerates-every-symbol-once
  (let [syms (ls/entry-symbols go-tier)]
    (is (= (count syms) (count (distinct syms))))
    (is (every? symbol? syms))
    (is (contains? (set syms) 'acme.go.edit/verify))
    (is (contains? (set syms) 'acme.go.render/render-file))
    (testing "a nil entry contributes nothing"
      (is (not-any? nil? syms)))))

;; =============================================================================
;; Admission
;; =============================================================================

(deftest register-returns-the-tier-and-keys-it-by-language
  (is (= go-tier (reg/register! go-tier)))
  (is (= go-tier (reg/tier :go)))
  (is (= #{:go} (reg/languages))))

(deftest re-registering-an-identical-tier-is-idempotent
  (reg/register! go-tier)
  (is (= go-tier (reg/register! go-tier)))
  (is (= 1 (count (reg/tiers)))))

(deftest a-different-tier-for-one-language-is-refused
  (reg/register! go-tier)
  (is (thrown? clojure.lang.ExceptionInfo
               (reg/register! (assoc go-tier :extent 'other/extent))))
  (testing "and the first registration still stands"
    (is (= go-tier (reg/tier :go)))))

(deftest replace-lifts-the-refusal
  (reg/register! go-tier)
  (let [replacement (assoc go-tier :extent 'other/extent)]
    (is (= replacement (reg/register! replacement {:replace? true})))
    (is (= replacement (reg/tier :go)))))

(deftest a-value-that-is-not-a-tier-is-refused
  (is (thrown? clojure.lang.ExceptionInfo (reg/register! {:language :go})))
  (is (empty? (reg/tiers))))

(deftest a-key-disagreeing-with-the-tier-language-cannot-arise
  (testing "the key IS the tier's own :language, so the two can never diverge"
    (reg/register! rust-tier)
    (is (= rust-tier (reg/tier :rust)))
    (is (nil? (reg/tier :go)))))

;; =============================================================================
;; Lookup
;; =============================================================================

(deftest lookup-by-extension-and-by-path
  (reg/register! go-tier)
  (reg/register! rust-tier)
  (is (= go-tier (reg/tier-for-extension "go")))
  (is (= rust-tier (reg/tier-for-extension "rs")))
  (is (nil? (reg/tier-for-extension "clj")))
  (is (= go-tier (reg/tier-for-path "/src/acme/main.go")))
  (is (nil? (reg/tier-for-path "/src/acme/core.clj")))
  (testing "extension matching is case-sensitive, as stored"
    (is (nil? (reg/tier-for-extension "GO")))))

(deftest a-contested-extension-resolves-by-lowest-language-name
  (let [also-go (assoc rust-tier :extensions #{"go" "rs"})]
    (reg/register! go-tier)
    (reg/register! also-go)
    (is (= go-tier (reg/tier-for-extension "go"))
        "sorted by language key, :go precedes :rust regardless of insert order"))
  (reg/clear!)
  (let [also-go (assoc rust-tier :extensions #{"go" "rs"})]
    (reg/register! also-go)
    (reg/register! go-tier)
    (is (= go-tier (reg/tier-for-extension "go")))))

(deftest entry-answers-a-symbol-and-never-resolves-it
  (reg/register! go-tier)
  (is (= 'acme.go.edit/verify (reg/entry :go [:verify])))
  (is (= 'acme.go.render/render-file (reg/entry :go [:render :file])))
  (is (nil? (reg/entry :go [:parse])))
  (is (nil? (reg/entry :nowhere [:verify]))))

(deftest unregister-and-clear
  (reg/register! go-tier)
  (reg/register! rust-tier)
  (is (= go-tier (reg/unregister! :go)))
  (is (nil? (reg/unregister! :go)))
  (is (= #{:rust} (reg/languages)))
  (reg/clear!)
  (is (empty? (reg/tiers))))

(deftest a-path-extension-is-read-from-the-last-segment
  (are [ext path] (= ext (reg/path-extension path))
    "go" "/src/acme/main.go"
    "go" "main.go"
    "gz" "a.tar.gz"
    "GO" "x.GO"
    "go" "C:\\src\\main.go"
    nil  "/home/x.y/Makefile"
    nil  "C:\\x.y\\Makefile"
    nil  ".bashrc"
    nil  "/etc/.bashrc"
    nil  "trailing."
    nil  "noext"
    nil  ""
    nil  nil))
