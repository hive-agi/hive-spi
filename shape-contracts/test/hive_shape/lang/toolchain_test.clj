(ns hive-shape.lang.toolchain-test
  "The precedence ladder, exercised at every rung.

   No tier is required and no real toolchain is touched: the derivers are an
   open registry, so a test registers its own and gets a complete ladder with
   nothing installed. That is the point of the registry being open."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-shape.lang.toolchain :as tc]
            [hive-shape.lang.toolchain.config :as config]))

(def ^:private probe-tool :hive-shape-test-tool)

(defn- clean-registry [f]
  (let [before @tc/derivers]
    (try (f) (finally (reset! tc/derivers before)))))

(defn- own-config
  "Run `f` against an empty config held in memory, whatever the process has
   installed."
  [f]
  (binding [config/*config* (config/in-memory)] (f)))

(use-fixtures :each clean-registry own-config)

(def ^:private broken-config
  "A store whose every operation throws."
  (reify config/ToolConfig
    (read-value [_ _path] (throw (ex-info "unreadable" {})))
    (write-value! [_ _path _value] (throw (ex-info "unwritable" {})))))

(defn- an-executable
  "A real executable path, for the rungs that check `:executable?`."
  []
  (first (filter #(.canExecute (io/file %))
                 ["/bin/sh" "/usr/bin/env" "/bin/cat"])))

;; =============================================================================
;; The registry
;; =============================================================================

(deftest a-deriver-is-registered-and-retracted
  (is (not (contains? (tc/registered) probe-tool)))
  (tc/register-deriver! probe-tool (constantly "/nowhere"))
  (is (contains? (tc/registered) probe-tool))
  (tc/unregister-deriver! probe-tool)
  (is (not (contains? (tc/registered) probe-tool))))

(deftest a-deriver-that-throws-is-the-same-as-one-that-found-nothing
  (tc/register-deriver! probe-tool (fn [] (throw (ex-info "boom" {}))))
  (is (nil? (tc/derive-binary probe-tool))
      "a deriver that cannot look must not take the resolution down with it"))

(deftest deriving-an-unregistered-tool-is-nil-not-an-error
  (is (nil? (tc/derive-binary :nothing-registered-for-this))))

;; =============================================================================
;; Precedence
;; =============================================================================

(deftest the-default-rung-answers-when-nothing-else-does
  (let [r (tc/resolve-binary probe-tool {:env "HIVE_SHAPE_TEST_ABSENT_VAR"
                                         :default "some-command"})]
    (is (= :default (:source r)))
    (is (= "some-command" (:binary r)))))

(deftest the-default-rung-falls-back-to-the-tool-name
  (is (= (name probe-tool)
         (:binary (tc/resolve-binary probe-tool {:env "HIVE_SHAPE_TEST_ABSENT_VAR"})))))

(deftest a-deriver-outranks-the-default
  (let [exe (an-executable)]
    (tc/register-deriver! probe-tool (constantly exe))
    (let [r (tc/resolve-binary probe-tool {:env "HIVE_SHAPE_TEST_ABSENT_VAR"
                                           :default "some-command"})]
      (is (= :derived (:source r)))
      (is (= exe (:binary r)))
      (is (:executable? r)))))

(deftest the-env-var-outranks-the-deriver
  (tc/register-deriver! probe-tool (constantly "/derived/path"))
  (let [var-name (first (filter #(not-empty (System/getenv %))
                                ["HOME" "PATH" "USER"]))
        r (tc/resolve-binary probe-tool {:env var-name :default "some-command"})]
    (is (= :env (:source r)))
    (is (= (System/getenv var-name) (:binary r))
        "an env answer must not be silently overridden by a search")))

(deftest resolution-always-answers-a-shape-a-caller-can-report
  (testing "every rung carries the source, so an error message can name it"
    (doseq [opts [{} {:default "x"} {:env "HIVE_SHAPE_TEST_ABSENT_VAR"}]]
      (let [r (tc/resolve-binary probe-tool opts)]
        (is (string? (:binary r)))
        (is (keyword? (:source r)))
        (is (boolean? (:executable? r)))))))

;; =============================================================================
;; Probing
;; =============================================================================

(deftest executable-answers-for-a-path-and-for-a-bare-name
  (is (tc/executable? (an-executable)) "an absolute path is checked on disk")
  (is (tc/executable? "sh") "a bare name is resolved through PATH")
  (is (not (tc/executable? "/definitely/not/a/binary/anywhere")))
  (is (not (tc/executable? "definitely-not-a-command-anywhere-xyzzy")))
  (is (not (tc/executable? nil)))
  (is (not (tc/executable? ""))))

(deftest first-executable-skips-what-it-cannot-run
  (is (= (an-executable)
         (tc/first-executable [nil "/no/such/thing" "" (an-executable) "/bin/sh"]))
      "nils and misses are skipped rather than throwing"))

(deftest search-upward-finds-a-file-above-the-starting-point
  (let [found (tc/search-upward "/usr/share/doc" "bin/sh")]
    (is (= "/usr/bin/sh" found)
        "the walk must reach an ancestor, not only the starting directory"))
  (is (nil? (tc/search-upward "/tmp" "no/such/relative/path"))))

;; =============================================================================
;; Config
;; =============================================================================

(deftest the-config-path-mirrors-the-runtimes-shape
  (is (= [:formatters :zig :binary] (tc/config-path :zig)))
  (is (= [:formatters :elm-format :binary] (tc/config-path :elm-format))))

(deftest a-store-that-refuses-or-throws-is-reported-and-never-thrown
  (doseq [store [(config/->NoConfig) broken-config]]
    (binding [config/*config* store]
      (is (nil? (tc/config-value (tc/config-path probe-tool))))
      (is (false? (tc/set-config! (tc/config-path probe-tool) "/x")))
      (is (= :default (:source (tc/resolve-binary probe-tool)))))))

(deftest a-write-lands-and-keeps-every-other-key
  (binding [config/*config* (config/in-memory {:other {:kept 1}})]
    (is (true? (tc/set-config! (tc/config-path probe-tool) "/x")))
    (is (= "/x" (tc/config-value (tc/config-path probe-tool))))
    (is (= 1 (tc/config-value [:other :kept])))))

(deftest a-config-answer-outranks-the-env-var
  (tc/set-config! (tc/config-path probe-tool) "/configured")
  (is (= {:binary "/configured" :source :config :executable? false}
         (tc/resolve-binary probe-tool {:env "PATH"}))))

(deftest an-installed-config-is-the-process-default-until-restored
  (let [ours   (config/in-memory)
        former (config/install! ours)]
    (is (identical? ours (config/install! former)))))

(deftest a-config-made-before-a-reload-answers-after-it
  (let [before (config/in-memory {:k 1})]
    (require 'hive-shape.lang.toolchain.config :reload)
    (doseq [store [before (config/in-memory {:k 1})]]
      (is (config/config? store))
      (is (= 1 (binding [config/*config* store] (tc/config-value [:k])))))))

(deftest persist-records-a-derived-answer
  (let [exe (an-executable)]
    (tc/register-deriver! probe-tool (constantly exe))
    (is (true? (:persisted? (tc/persist! probe-tool))))
    (is (= :config (:source (tc/resolve-binary probe-tool))))))

(deftest persist-only-records-a-DERIVED-answer
  (testing "a default answer is not knowledge worth writing to an operator's file"
    (let [r (tc/persist! probe-tool {:env "HIVE_SHAPE_TEST_ABSENT_VAR"
                                     :default "some-command"})]
      (is (= :default (:source r)))
      (is (false? (:persisted? r))))))

;; =============================================================================
;; Compiled helpers
;; =============================================================================

(deftest a-helper-key-covers-the-toolchain-not-only-the-source
  (let [texts ["package main" "func main() {}"]]
    (testing "the same source under a moved compiler is a different binary"
      (is (not= (tc/helper-key texts "go version go1.26.2 linux/amd64")
                (tc/helper-key texts "go version go1.27.1 linux/amd64"))))
    (testing "and a changed source under the same compiler is too"
      (is (not= (tc/helper-key texts "go1")
                (tc/helper-key (conj texts "// edited") "go1"))))
    (testing "deterministic, and the unknown-toolchain case is a value"
      (is (= (tc/helper-key texts "v") (tc/helper-key texts "v")))
      (is (= (tc/helper-key texts nil) (tc/helper-key texts ""))))
    (testing "the file separator is unambiguous: joining cannot alias two lists"
      (is (not= (tc/helper-key ["ab" "c"] "v") (tc/helper-key ["a" "bc"] "v"))))
    (testing ":length keeps a prefix, in bytes"
      (is (= 12 (count (tc/helper-key texts "v" {:length 6}))))
      (is (= 64 (count (tc/helper-key texts "v")))))))

(deftest version-of-answers-a-banner-or-nil-and-never-throws
  (is (= "v1.2 here" (tc/version-of "sh" "-c" "echo 'v1.2 here'; echo second")))
  (is (nil? (tc/version-of "sh" "-c" "exit 3")) "a refused ask is nil, not a banner")
  (is (nil? (tc/version-of "/definitely/not/a/binary/anywhere" "--version"))))

(deftest unrunnable-tells-an-absent-binary-from-a-host-that-cannot-spawn
  (testing "a binary that is not there is a configuration answer"
    (let [a (tc/unrunnable :zig {:binary "/no/such/zig" :source :config :executable? false})]
      (is (= :zig/no-toolchain (:error a)))
      (is (re-find #"config\.edn" (:reason a)))
      (is (re-find #"from config" (:reason a)) "the rung that decided is named")))
  (testing "a binary that IS there and still threw is a host answer, not a config one"
    (let [a (tc/unrunnable :zig {:binary (an-executable) :source :derived :executable? true})]
      (is (= :zig/host-cannot-spawn (:error a)))
      (is (re-find #"restart" (:reason a)))
      (is (not (re-find #"set \[:formatters" (:reason a)))
          "the reader must not be sent to config.edn for a host fault"))))
