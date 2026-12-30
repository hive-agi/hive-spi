(ns hive-shape.lang.addon-test
  "The registry addon, mounted from its manifest beside a tier that needs it."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.mount :as mount]
            [hive-addon.mount.port :as port]
            [hive-addon.protocol :as proto]
            [hive-shape.lang.addon :as addon]
            [hive-shape.lang.reference :as reference]
            [hive-shape.lang.registry :as registry]))

(use-fixtures :each (fn [f] (registry/clear!) (try (f) (finally (registry/clear!)))))

(defn reference-tier-addon
  "A tier library's addon, reduced to the one thing it must do."
  [_config]
  (reify proto/IAddon
    (addon-id [_] "test.reference")
    (addon-type [_] :native)
    (capabilities [_] #{:shape/lang-tier})
    (initialize! [_ _] (registry/register! reference/descriptor) {:success? true})
    (shutdown! [_] (registry/unregister! :reference) nil)
    (tools [_] [])
    (excluded-tools [_] #{})
    (schema-extensions [_] {})
    (health [_] {:status :ok})
    (hooks [_] {})))

(def tier-spec
  {:addon/id "test.reference" :addon/type :native
   :addon/init-ns "hive-shape.lang.addon-test" :addon/init-fn "reference-tier-addon"
   :addon/requires-capabilities #{:shape/lang-tiers}
   :addon/capabilities #{:shape/lang-tier}})

(defn- shipped-spec []
  (first (filter #(= "hive.shape.contracts" (:addon/id %))
                 (:specs (mount/discover-specs)))))

(deftest a-tier-mounts-after-the-registry-it-needs
  (let [plan   (mount/solve [tier-spec (shipped-spec)])
        host   (mount/atom-mount-host)
        report (mount/mount! plan host)
        ask    (proto/hooks (port/registered host "hive.shape.contracts"))]
    (is (= {} (:unmet-capabilities plan)))
    (is (= ["hive.shape.contracts" "test.reference"] (:order report)))
    (is (:ok? report) (pr-str (:mounted report)))
    (is (= {:reference reference/descriptor} ((:shape/lang-tiers ask))))
    (is (= reference/descriptor ((:shape/lang-tier ask) :reference)))
    (is (= reference/descriptor ((:shape/lang-tier-for-path ask) "notes/hello.ref")))))

(deftest the-lifecycle-is-idempotent-and-keeps-the-tiers-of-others
  (let [a (addon/addon-ctor {})]
    (is (= :down (:status (proto/health a))))
    (is (not (:already-initialized? (proto/initialize! a {}))))
    (is (:already-initialized? (proto/initialize! a {})))
    (is (= :ok (:status (proto/health a))))
    (registry/register! reference/descriptor)
    (proto/shutdown! a)
    (is (= :down (:status (proto/health a))))
    (testing "a tier belongs to the library that registered it"
      (is (= reference/descriptor (registry/tier :reference))))))
