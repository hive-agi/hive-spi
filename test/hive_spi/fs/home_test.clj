(ns hive-spi.fs.home-test
  "Home directory, XDG base directories and `~` expansion. The expand-home
   cases replay the five copies it replaces (hive-cloak enclave-files,
   hive-addon runtime.plan, hive-ingestor offload.domain, hive-knowledge
   guard.pred project-scope and umbrella-worktree) on the inputs where they
   agree, and pin the decision where they do not."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-schemas.test :as hst]
            [hive-spi.fs.home :as home]))

;; SPDX-License-Identifier: MIT

(defmacro ^:private with-env
  "Run BODY with the environment ENV (a map) in place of the real one."
  [env & body]
  `(with-redefs [home/getenv (fn [k#] (get ~env k#))]
     ~@body))

(deftest home-dir-is-user-home
  (is (= (System/getProperty "user.home") (home/home-dir))))

(deftest xdg-dirs-read-their-variable-when-absolute
  (with-env {"XDG_CONFIG_HOME" "/x/config"
             "XDG_DATA_HOME"   "/x/data"
             "XDG_STATE_HOME"  "/x/state"}
    (is (= "/x/config" (home/config-dir)))
    (is (= "/x/config/hive-mcp/config.edn" (home/config-dir "hive-mcp" "config.edn")))
    (is (= "/x/data/hive-assay/usage" (home/data-dir "hive-assay" "usage")))
    (is (= "/x/state/hive-git/ci-state.edn" (home/state-dir "hive-git" "ci-state.edn")))))

(deftest xdg-dirs-fall-back-under-home
  (let [h (System/getProperty "user.home")]
    (doseq [env [{} {"XDG_CONFIG_HOME" "" "XDG_DATA_HOME" "" "XDG_STATE_HOME" ""}
                 {"XDG_CONFIG_HOME" "rel/cfg" "XDG_DATA_HOME" "rel" "XDG_STATE_HOME" "~/s"}]]
      (testing (pr-str env)
        (with-env env
          (is (= (str h "/.config") (home/config-dir)))
          (is (= (str h "/.config/hive-mcp") (home/config-dir "hive-mcp")))
          (is (= (str h "/.local/share/hive-seal/work-keys") (home/data-dir "hive-seal" "work-keys")))
          (is (= (str h "/.local/state") (home/state-dir))))))))

(deftest a-trailing-slash-on-the-base-is-not-doubled
  (with-env {"XDG_CONFIG_HOME" "/x/config/"}
    (is (= "/x/config/a" (home/config-dir "a")))))

;; -----------------------------------------------------------------------------
;; expand-home
;; -----------------------------------------------------------------------------

(defn- ref-cloak [p home]
  (if (and (string? p) (str/starts-with? p "~")) (str home (subs p 1)) p))
(defn- ref-addon [path home]
  (if (str/starts-with? path "~/") (str (str/replace home #"/+$" "") (subs path 1)) path))
(defn- ref-ingestor [home path]
  (if (str/starts-with? (str path) "~") (str home (subs path 1)) (str path)))
(defn- ref-knowledge [p home]
  (cond (= "~" p) home (str/starts-with? p "~/") (str home (subs p 1)) :else p))

(deftest expand-home-agrees-with-every-copy-on-shared-inputs
  (doseq [p ["~/a/b" "/abs/path" "rel/path" "" "~/"]]
    (testing p
      (let [ours (home/expand-home p "/h")]
        (is (= ours (ref-cloak p "/h")))
        (is (= ours (ref-addon p "/h")))
        (is (= ours (ref-ingestor "/h" p)))
        (is (= ours (ref-knowledge p "/h")))))))

(deftest expand-home-decisions-where-the-copies-disagree
  (testing "bare ~ is the home (knowledge, cloak, ingestor; addon left it)"
    (is (= "/h" (home/expand-home "~" "/h"))))
  (testing "~user is left alone (cloak and ingestor pasted home in front)"
    (is (= "~bob/x" (home/expand-home "~bob/x" "/h"))))
  (testing "a trailing slash on home is dropped (addon did, the others did not)"
    (is (= "/h/a" (home/expand-home "~/a" "/h/")))
    (is (= "/" (home/expand-home "~" "/"))))
  (testing "a non-string is returned unchanged (cloak; ingestor str'd it)"
    (is (nil? (home/expand-home nil "/h")))
    (is (= 42 (home/expand-home 42 "/h"))))
  (testing "a nil home leaves the path alone"
    (is (= "~/a" (home/expand-home "~/a" nil)))))

(deftest expand-home-defaults-to-user-home
  (is (= (str (System/getProperty "user.home") "/x") (home/expand-home "~/x"))))

(hst/deftrifecta-from-schema expand-home-only-rewrites-a-tilde-prefix
  hive-spi.fs.home/expand-home
  {:in  [:cat [:or :string :nil] [:enum "/h" "/home/u/"]]
   :out [:maybe :string]
   :rel (fn [[p h] out]
          (if (and (string? p) (or (= "~" p) (str/starts-with? p "~/")))
            (str/starts-with? out (str/replace h #"/+$" ""))
            (= p out)))})
