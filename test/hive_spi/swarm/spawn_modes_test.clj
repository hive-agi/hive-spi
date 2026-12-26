(ns hive-spi.swarm.spawn-modes-test
  "Spawn modes: core modes baked in, addon modes registered at runtime. The
   trifectas relate each contracted lookup to the registry value; the golden
   pins what an addon registration changes and what deregistration restores."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-schemas.test :as hst]
            [hive-test.golden :refer [deftest-golden]]
            [hive-spi.swarm.spawn-modes :as sm]))

;; SPDX-License-Identifier: MIT

(def ^:private probe-modes [:tmux :ghost])

(use-fixtures :each
  (fn [f]
    (run! sm/deregister-mode! probe-modes)
    (try (f) (finally (run! sm/deregister-mode! probe-modes)))))

(hst/deftrifecta-from-schema valid-mode-contract
  hive-spi.swarm.spawn-modes/valid-mode?
  {:in          sm/ModeRef
   :out         :boolean
   :rel         (fn [m out]
                  (= out (contains? (sm/registry) (if (keyword? m) m (keyword m)))))
   :golden-path "test/golden/hive_spi/swarm/spawn_modes/valid-mode.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema capabilities-contract
  hive-spi.swarm.spawn-modes/capabilities
  {:in          sm/ModeRef
   :out         [:set :keyword]
   :rel         (fn [m out] (= out (get-in (sm/registry) [m :capabilities] #{})))
   :golden-path "test/golden/hive_spi/swarm/spawn_modes/capabilities.edn"
   :num-tests   200})

(hst/deftrifecta-from-schema requires-vessel-contract
  hive-spi.swarm.spawn-modes/requires-vessel?
  {:in          sm/ModeRef
   :out         :boolean
   ;; the contract exercises BOTH spellings: the canonical question, the
   ;; deprecated alias, and the raw legacy key a pre-rename reader of the
   ;; registry map still reads
   :rel         (fn [m out]
                  (and (= out (contains? sm/vessel-modes m))
                       (= out (sm/requires-emacs? m))
                       ;; the lookup takes the mode as given, exactly as
                       ;; requires-vessel? does, so a string spelling is
                       ;; compared on the same terms as the function
                       (= out (boolean (get-in (sm/registry) [m :requires-emacs?])))))
   :golden-path "test/golden/hive_spi/swarm/spawn_modes/requires-vessel.edn"
   :num-tests   200})

(deftest vessel-names-are-the-truth-and-emacs-names-still-answer-test
  (testing "the canonical view is vessel-modes"
    (is (= #{:claude :vterm} sm/vessel-modes)))
  (testing "the deprecated emacs-modes is the same set, not a copy that can drift"
    (is (= sm/vessel-modes sm/emacs-modes)))
  (testing "requires-vessel? and its deprecated alias agree for every core mode"
    (doseq [m sm/all-modes]
      (is (= (sm/requires-vessel? m) (sm/requires-emacs? m)) (pr-str m))))
  (testing "a mode spec written with only the legacy key still answers"
    (sm/register-mode! :ghost {:description "legacy spec" :requires-emacs? true
                               :io-model :buffer :slot-limit nil :mcp? false
                               :capabilities #{:kill}})
    (try
      (is (true? (sm/requires-vessel? :ghost))
          "a legacy :requires-emacs? spec is read through the canonical question")
      (finally (sm/deregister-mode! :ghost))))
  (testing "the vessel-visible capability answers under both spellings"
    (is (sm/has-capability? :claude :vessel-visible))
    (is (sm/has-capability? :claude :emacs-visible)
        "the deprecated capability name is normalized, never a silent false")
    (is (not (sm/has-capability? :headless :vessel-visible)))
    (is (not (sm/has-capability? :headless :emacs-visible)))))

(deftest vessel-capability-set-carries-both-spellings-test
  (testing "a reader of the SET gets both names for the vessel-bound core modes"
    (doseq [m [:claude :vterm]]
      (is (contains? (sm/capabilities m) :vessel-visible) (pr-str m))
      (is (contains? (sm/capabilities m) :emacs-visible)
          (str "the legacy spelling stays in the set for the deprecation window: " m))))
  (testing "a vessel-free mode carries neither spelling"
    (doseq [m [:headless :agent-sdk]]
      (is (not (contains? (sm/capabilities m) :vessel-visible)) (pr-str m))
      (is (not (contains? (sm/capabilities m) :emacs-visible)) (pr-str m)))))

(deftest register-mode-mirrors-the-renamed-keys-test
  (testing "an addon spec written with only :requires-vessel? reads under the legacy key"
    (sm/register-mode! :tmux {:description "vessel-mode spec" :requires-vessel? true
                              :io-model :buffer :slot-limit 3 :mcp? false
                              :capabilities #{:kill :vessel-visible}})
    (try
      (let [spec (get (sm/registry) :tmux)]
        (is (true? (:requires-emacs? spec))
            "a raw reader of the legacy key must not see the mode as editor-free")
        (is (true? (:requires-vessel? spec)))
        (is (contains? (:capabilities spec) :emacs-visible)))
      (finally (sm/deregister-mode! :tmux))))
  (testing "an addon spec written with only :requires-emacs? reads under the canonical key"
    (sm/register-mode! :tmux {:description "legacy spec" :requires-emacs? true
                              :io-model :buffer :slot-limit 3 :mcp? false
                              :capabilities #{:kill :emacs-visible}})
    (try
      (let [spec (get (sm/registry) :tmux)]
        (is (true? (:requires-vessel? spec)))
        (is (true? (:requires-emacs? spec)))
        (is (contains? (:capabilities spec) :vessel-visible)))
      (finally (sm/deregister-mode! :tmux))))
  (testing "a spec declaring neither key is stored untouched"
    (sm/register-mode! :tmux {:description "silent spec" :io-model :buffer})
    (try
      (let [spec (get (sm/registry) :tmux)]
        (is (not (contains? spec :requires-vessel?)))
        (is (not (contains? spec :requires-emacs?))))
      (finally (sm/deregister-mode! :tmux)))))

(deftest-golden addon-registration-golden
  "test/golden/hive_spi/swarm/spawn_modes/addon-registration.edn"
  (let [spec {:description "tmux pane" :requires-emacs? false :io-model :buffer
              :slot-limit 3 :mcp? true :capabilities #{:kill :dispatch}}
        before {:valid? (sm/valid-mode? :tmux) :enum (sm/mcp-enum)}
        ret    (sm/register-mode! :tmux spec)
        during {:valid?     (sm/valid-mode? "tmux")
                :slot-limit (sm/slot-limit :tmux)
                :io-model   (sm/io-model :tmux)
                :caps       (vec (sort (sm/capabilities :tmux)))
                :kill?      (sm/has-capability? :tmux :kill)
                :enum       (sm/mcp-enum)}
        gone   (sm/deregister-mode! :tmux)]
    {:before before :returned ret :during during :deregistered gone
     :after {:valid? (sm/valid-mode? :tmux) :enum (sm/mcp-enum)}}))

(deftest core-modes-are-not-aliases-test
  (testing ":headless is abstract: resolve-alias leaves it alone"
    (is (= :headless (sm/resolve-alias :headless)))
    (is (= :anything (sm/resolve-alias :anything))))
  (is (= 6 (sm/slot-limit :claude)))
  (is (nil? (sm/slot-limit :headless))))

(deftest deregistering-a-core-mode-is-a-no-op-test
  (is (= :claude (sm/deregister-mode! :claude)))
  (is (sm/valid-mode? :claude)))
