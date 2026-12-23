(ns hive-shape.lang.toolchain.config
  "Where an operator's answer about a tool is kept, as a port.

   `hive-shape.lang.toolchain` asks this port first and never names a file or
   a host. The default holds nothing, so on a machine with no host the env
   var, the derivers and PATH decide. A host installs its own store once with
   `install!`; a test binds `*config*` around the code it exercises."
  (:require [malli.core :as m]))

;; Defined once per process, so a config installed before a :reload still
;; answers after it. The eval matters: a bare defprotocol inside defonce mints
;; a new interface whenever the file is compiled, and records defined after a
;; reload would then implement a protocol nobody calls.
(defonce ^:private protocol-once
  (eval
   '(defprotocol ToolConfig
      "A store of values addressed by a key path."
      (read-value [config path]
        "The value at `path`, or nil.")
      (write-value! [config path value]
        "Keep `value` at `path`. True when it landed, false when it did not."))))

(defrecord NoConfig []
  ToolConfig
  (read-value [_ _path] nil)
  (write-value! [_ _path _value] false))

(defrecord MemoryConfig [state]
  ToolConfig
  (read-value [_ path] (get-in @state path))
  (write-value! [_ path value] (swap! state assoc-in path value) true))

(defn in-memory
  "A config held in this process, starting as the map `values`."
  ([] (in-memory {}))
  ([values] (->MemoryConfig (atom values))))

(defn config?
  "True iff `x` implements ToolConfig."
  [x]
  (satisfies? ToolConfig x))

(defonce ^{:dynamic true
           :doc "The ToolConfig in force. Rebind it in a test; `install!` it in a host.
   A binding reaches futures and agents, not a thread started by hand."}
  *config*
  (->NoConfig))

(defn install!
  "Make `config` the process-wide default. Returns the one it replaced."
  [config]
  (let [former (.getRawRoot #'*config*)]
    (alter-var-root #'*config* (constantly config))
    former))

(def Config
  "A value implementing ToolConfig."
  [:fn {:error/message "must implement ToolConfig"} config?])

(m/=> in-memory [:function
                 [:=> [:cat] Config]
                 [:=> [:cat [:maybe :map]] Config]])
(m/=> config? [:=> [:cat :any] :boolean])
(m/=> install! [:=> [:cat Config] Config])
