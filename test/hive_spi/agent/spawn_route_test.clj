(ns hive-spi.agent.spawn-route-test
  "The spawn-route port: the Noop and the stub both pass the conformance
   suite, the registry resolves at call time, and the facade keeps a
   misbehaving router inside the Result vocabulary. No with-redefs anywhere:
   the stub is the seam."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-spi.agent.spawn-route :as sr]
            [hive-spi.agent.spawn-route.registry :as r]
            [hive-spi.agent.spawn-route.stub :as stub]))

;; SPDX-License-Identifier: MIT

(use-fixtures :each (fn [f] (r/clear-router!) (try (f) (finally (r/clear-router!)))))

(defn- all-ok? [report]
  (every? :ok? report))

;; =============================================================================
;; The port
;; =============================================================================

(deftest a-request-names-raw-strings
  (testing "provider and model are raw strings, agent-type and spawn-mode optional"
    (is (sr/valid-request? {}))
    (is (sr/valid-request? {:provider "gemini" :model "gemini-4-hydrogen"
                            :agent-type :ling :spawn-mode "headless"}))
    (is (not (sr/valid-request? {:provider 7})))))

(deftest a-result-is-ok-routed-or-err-refusal
  (testing "the ok side is a Routed value"
    (is (sr/valid-result? {:ok {:provider "stub" :model "stub-model"
                                :requested-model? true
                                :available-models? ["stub-model"]}}))
    (is (sr/valid-result? {:ok {}})))
  (testing "the err side carries :error :message and :fix"
    (is (sr/valid-result? {:error :spawn-route/unknown-route
                           :message "no route" :fix "name a provider"}))
    (is (not (sr/valid-result? {:error :spawn-route/unknown-route :message "no route"}))
        ":fix is required"))
  (testing "a bare map is not a Result"
    (is (not (sr/valid-result? {})))
    (is (not (sr/valid-result? {:ok {:provider 7}})))))

(deftest refusal-builds-the-err-side
  (let [x (sr/refusal :spawn-route/unknown-route "no route for that" "name a provider")]
    (is (sr/err? x))
    (is (= :spawn-route/unknown-route (:error x)))
    (is (= "no route for that" (:message x)))
    (is (= "name a provider" (:fix x)))))

;; =============================================================================
;; The Noop
;; =============================================================================

(deftest degrades-to-passthrough-without-a-router
  (is (not (r/router-set?)))
  (is (r/noop? (r/get-router)))
  (testing "provider and model pass through, nothing is refused"
    (is (= {:ok {:provider "gemini" :model "gemini-4-hydrogen"}}
           (r/route-spawn {:provider "gemini" :model "gemini-4-hydrogen"}))))
  (testing "a nil request still answers a Result"
    (is (= {:ok {}} (r/route-spawn nil))))
  (testing "nothing is preflighted and there are no docs"
    (is (nil? (r/preflight "gemini")))
    (is (nil? (r/param-docs)))))

(deftest the-noop-passes-conformance
  (let [report (sr/conformance r/noop-router)]
    (is (all-ok? report) (pr-str (remove :ok? report)))))

;; =============================================================================
;; The stub
;; =============================================================================

(deftest the-stub-passes-conformance
  (let [{:keys [router ok-request refused-request preflight-provider]} (stub/harness)
        report (sr/conformance router {:ok-request ok-request
                                       :refused-request refused-request
                                       :preflight-provider preflight-provider})]
    (is (all-ok? report) (pr-str (remove :ok? report)))))

(deftest the-stub-routes-from-its-table-and-refuses-the-rest
  (let [s (stub/make-router {{:provider "stub" :model "m"}
                             {:provider "stub" :model "m" :available-models? ["m" "n"]}})]
    (let [ok (sr/route-spawn s {:provider "stub" :model "m"})]
      (is (sr/ok? ok))
      (is (= "m" (get-in ok [:ok :model])))
      (is (true? (get-in ok [:ok :requested-model?])))
      (is (= ["m" "n"] (get-in ok [:ok :available-models?]))))
    (let [err (sr/route-spawn s {:provider "stub" :model "other"})]
      (is (sr/err? err))
      (is (= :spawn-route/unknown-route (:error err))))
    (testing "a request with no model of its own is not requested-model?"
      (let [ok (sr/route-spawn (stub/make-router {{:provider "p" :model nil}
                                                  {:provider "p" :model "default"}})
                               {:provider "p"})]
        (is (sr/ok? ok))
        (is (false? (get-in ok [:ok :requested-model?])))))
    (testing "every request is recorded"
      (is (= 2 (count (stub/calls s)))))))

(deftest the-stub-preflight-and-docs-are-settable
  (let [s (stub/make-router {} {:preflight {:error :spawn-route/no-credit
                                            :message "no credit" :fix "top up"}
                                :docs {:model "m" :provider "p"}})]
    (is (sr/valid-refusal? (sr/preflight s "p")))
    (is (sr/valid-param-docs? (sr/param-docs s)))
    (stub/set-preflight! s nil)
    (is (nil? (sr/preflight s "p")))))

;; =============================================================================
;; The registry
;; =============================================================================

(deftest an-installed-router-answers-and-clearing-degrades-again
  (let [a (stub/make-router {{:provider "x" :model "y"} {:provider "x" :model "y"}})]
    (is (identical? a (r/set-router! a)))
    (is (r/router-set?))
    (is (sr/ok? (r/route-spawn {:provider "x" :model "y"})))
    (is (nil? (r/clear-router!)))
    (is (= {:ok {:provider "x" :model "y"}} (r/route-spawn {:provider "x" :model "y"}))
        "the Noop passes through again")))

(deftest a-later-installation-wins-at-call-time
  (r/set-router! (stub/make-router {{:provider "a" :model "b"} {:provider "a" :model "b"}}))
  (is (sr/ok? (r/route-spawn {:provider "a" :model "b"})))
  (r/set-router! (stub/make-router {}))
  (is (sr/err? (r/route-spawn {:provider "a" :model "b"}))
      "the facade reads the slot on every call, never a captured router"))

(deftest set-router-rejects-a-non-adapter
  (is (thrown? Throwable (r/set-router! {:not "a router"})))
  (is (not (r/router-set?))))

(deftest the-facade-keeps-a-misbehaving-router-in-the-vocabulary
  (r/set-router! (reify sr/ISpawnRouter
                   (route-spawn [_ request]
                     (case (:provider request)
                       "boom" (throw (ex-info "router failure" {}))
                       "garbage" {:not "a result"}
                       {:ok request}))))
  (testing "a throw becomes a refusal, never an escaping exception"
    (let [err (r/route-spawn {:provider "boom"})]
      (is (sr/err? err))
      (is (= :spawn-route/adapter-failure (:error err)))
      (is (string? (:fix err)))))
  (testing "an answer outside the Result vocabulary becomes a refusal"
    (let [err (r/route-spawn {:provider "garbage"})]
      (is (sr/err? err))
      (is (= :spawn-route/adapter-failure (:error err)))))
  (testing "a well-behaved answer passes through"
    (is (sr/ok? (r/route-spawn {:provider "ok"})))))

(deftest preflight-and-docs-are-optional-on-the-adapter
  (testing "a router offering neither answers nil for both"
    (r/set-router! (reify sr/ISpawnRouter
                     (route-spawn [_ request] {:ok request})))
    (is (nil? (r/preflight "any")))
    (is (nil? (r/param-docs))))
  (testing "a throwing preflight becomes a refusal"
    (r/set-router! (reify
                     sr/ISpawnRouter
                     (route-spawn [_ request] {:ok request})
                     sr/ISpawnPreflight
                     (preflight [_ _] (throw (ex-info "down" {})))))
    (is (sr/err? (r/preflight "any")))))

;; =============================================================================
;; The dependency direction
;; =============================================================================

(defn- required-namespaces
  "The namespaces the ns form of the source file at `path` requires: the
   bracketed `hive-spi.*` symbols of its :require clause."
  [path]
  (let [text (slurp (io/file path))
        ns-form (subs text 0 (or (str/index-of text "\n;; SPDX") (count text)))]
    (->> (re-seq #"\[(hive-spi\.[^\]\s]+)" ns-form)
         (mapv (comp symbol second)))))

(deftest hive-spi-does-not-require-a-host
  (testing "no source namespace requires hive-mcp or hive-agent"
    (doseq [path ["src/hive_spi/agent/spawn_route.cljc"
                  "src/hive_spi/agent/spawn_route/registry.cljc"
                  "src/hive_spi/agent/spawn_route/stub.cljc"]]
      (let [required (set (required-namespaces path))]
        (is (not-any? #(or (str/starts-with? (str %) "hive-mcp")
                           (str/starts-with? (str %) "hive-agent"))
                      required)
            (str path " requires " (pr-str required)))))))
