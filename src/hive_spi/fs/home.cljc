(ns hive-spi.fs.home
  "The user's home directory, the XDG base directories under it, and `~`
   expansion: one definition for the inline (System/getProperty \"user.home\")
   reads and the five expand-home copies across the fleet.

   Decisions, each taken from the copies:
   - home-dir reads the JVM property user.home, as every copy does (not
     $HOME).
   - config-dir, data-dir and state-dir follow the XDG base directory spec:
     $XDG_CONFIG_HOME, $XDG_DATA_HOME, $XDG_STATE_HOME when set to an
     ABSOLUTE path, else ~/.config, ~/.local/share, ~/.local/state. A blank
     or relative value is ignored, as the spec says. Extra PARTS are joined
     under the base with \"/\". Every answer is a string.
   - expand-home takes the path FIRST and the home second (optional):
     (expand-home path) or (expand-home path home). It expands exactly \"~\"
     and a leading \"~/\"; \"~user\" is left alone (a shell would look that
     user up, and pasting the home in front of \"user\" is wrong). A trailing
     \"/\" on HOME is dropped. A value that is not a string (nil included) is
     returned unchanged.

   Off the JVM there is no user.home: home-dir answers nil there and the
   directory fns answer nil too."
  (:require [clojure.string :as str]
            [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

(defn- getenv
  "The environment variable VAR-NAME, or nil. A seam the tests redefine."
  [var-name]
  #?(:clj  (System/getenv ^String var-name)
     :default (when false var-name)))

(defn home-dir
  "The user's home directory: the JVM property user.home. nil off the JVM."
  []
  #?(:clj  (System/getProperty "user.home")
     :default nil))

(defn- strip-trailing-slash
  "S without trailing \"/\" characters, but never down to the empty string."
  [s]
  (if (and (> (count s) 1) (str/ends-with? s "/"))
    (recur (subs s 0 (dec (count s))))
    s))

(defn- join
  "BASE with PARTS appended, separated by single slashes."
  [base parts]
  (when base
    (reduce (fn [acc p] (str (strip-trailing-slash acc) "/" p)) base (map str parts))))

(defn- xdg-base
  "$VAR when it holds an absolute path, else home + FALLBACK."
  [var fallback]
  (let [v (getenv var)]
    (if (and (string? v) (= \/ (first v)))
      v
      (some-> (home-dir) (join [fallback])))))

(defn config-dir
  "$XDG_CONFIG_HOME (when absolute), else ~/.config, with PARTS joined under
   it. (config-dir \"hive-mcp\" \"config.edn\")."
  [& parts]
  (join (xdg-base "XDG_CONFIG_HOME" ".config") parts))

(defn data-dir
  "$XDG_DATA_HOME (when absolute), else ~/.local/share, with PARTS joined
   under it."
  [& parts]
  (join (xdg-base "XDG_DATA_HOME" ".local/share") parts))

(defn state-dir
  "$XDG_STATE_HOME (when absolute), else ~/.local/state, with PARTS joined
   under it."
  [& parts]
  (join (xdg-base "XDG_STATE_HOME" ".local/state") parts))

(defn expand-home
  "PATH with \"~\" or a leading \"~/\" replaced by HOME (default `home-dir`).
   Anything else, a non-string included, is returned unchanged."
  ([path] (expand-home path (home-dir)))
  ([path home]
   (if (and (string? path) (string? home))
     (let [home (strip-trailing-slash home)]
       (cond
         (= "~" path)                 home
         (str/starts-with? path "~/") (str home (subs path 1))
         :else                        path))
     path)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Parts
  [:cat [:* :string]])

(m/=> home-dir [:=> [:cat] [:maybe :string]])
(tc/ann-op home-dir)
(m/=> config-dir [:=> Parts [:maybe :string]])
(tc/ann-op config-dir)
(m/=> data-dir [:=> Parts [:maybe :string]])
(tc/ann-op data-dir)
(m/=> state-dir [:=> Parts [:maybe :string]])
(tc/ann-op state-dir)
(m/=> expand-home [:function
                   [:=> [:cat :any] :any]
                   [:=> [:cat :any [:maybe :string]] :any]])
(tc/ann-op expand-home)
