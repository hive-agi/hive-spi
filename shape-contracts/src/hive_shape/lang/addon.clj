(ns hive-shape.lang.addon
  "The tier registry as a hive-addon, for a host that mounts its parts from the
   classpath.

   It offers `:shape/lang-tiers`, the capability a tier's manifest requires,
   and answers the registry through hooks. It contributes no tool and
   registers no tier.

   Only a hive-addon host loads this namespace, so hive-addon is the host's
   dependency and not this library's."
  (:require [hive-addon.protocol :as proto]
            [hive-shape.lang.registry :as registry]))

(def hooks
  "What a host may ask, by hook. Each reads the registry when it is called."
  {:shape/lang-tiers         (fn [] (registry/tiers))
   :shape/lang-tier          (fn [language] (registry/tier language))
   :shape/lang-tier-for-path (fn [path] (registry/tier-for-path path))})

(defrecord RegistryAddon [initialized?]
  proto/IAddon
  (addon-id [_] "hive.shape.contracts")
  (addon-type [_] :native)
  (capabilities [_] #{:shape/lang-tiers :health-reporting})
  (initialize! [_ _config]
    (let [[before _] (reset-vals! initialized? true)]
      (cond-> {:success? true :errors [] :metadata {:languages (registry/languages)}}
        before (assoc :already-initialized? true))))
  ;; The registry keeps its entries: each belongs to the tier that made it.
  (shutdown! [_] (reset! initialized? false) nil)
  (tools [_] [])
  (excluded-tools [_] #{})
  (schema-extensions [_] {})
  (health [_]
    (if @initialized?
      {:status :ok :details {:languages (registry/languages)}}
      {:status :down :details {:reason "not initialized"}}))
  (hooks [_] hooks))

(defn addon-ctor
  "Manifest constructor: config -> IAddon. The host owns its lifecycle."
  [_config]
  (->RegistryAddon (atom false)))
