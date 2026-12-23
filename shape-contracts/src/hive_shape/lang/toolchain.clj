(ns hive-shape.lang.toolchain
  "Where a language tier's external executable lives, resolved once for every
   tier rather than once per tier.

   ## Precedence

       config      [:formatters <tool> :binary]     operator's answer
       env var     whatever the tier names           machine's answer
       DERIVER     a registered search               the tier's answer
       default     the bare command name             PATH's answer

   The config is the port `hive-shape.lang.toolchain.config`. With no host
   to install one it is empty, and the env var is the first to answer. The
   DERIVER rung is there because a formatter is very often installed
   somewhere a package manager chose, and the tier knows where to look for
   its own even when the operator has not said.

   ## Derivers are an open registry, not a cond

   Every tier registers how to find its own tool. The set of tools grows with
   the set of tiers, which is open by construction, so this is a registry and
   not a case analysis anyone has to edit."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [hive-shape.lang.toolchain.config :as config]
            [malli.core :as m]))

(def ^:const config-root
  "The config key every tool's path is kept under."
  :formatters)

;; =============================================================================
;; The config seam
;; =============================================================================

(defn config-value
  "The operator's value at `path`, or nil. Never throws: a config that cannot
   be read must not fail the resolution that asked it."
  [path]
  (try (config/read-value config/*config* path)
       (catch Throwable _unreadable nil)))

(defn set-config!
  "Keep `v` at `path` in the operator's config. True when it landed.

   False rather than a throw otherwise: recording a derived path is a
   convenience, and failing to record it must not fail the resolution that
   produced it."
  [path v]
  (try (boolean (config/write-value! config/*config* path v))
       (catch Throwable _not-kept false)))

(defn config-path
  "The config key path a tool's binary is kept at."
  [tool]
  [config-root (keyword (name tool)) :binary])

;; =============================================================================
;; The deriver registry
;; =============================================================================

(defonce ^{:doc "tool keyword -> a 0-arg fn answering a path or nil."}
  derivers
  (atom {}))

(defn register-deriver!
  "Register how to find `tool` when nothing else says where it is.

   `f` takes no arguments and answers an absolute path or nil. It must not
   throw: a deriver that cannot look is the same as one that found nothing."
  [tool f]
  (swap! derivers assoc (keyword (name tool)) f)
  tool)

(defn unregister-deriver!
  [tool]
  (swap! derivers dissoc (keyword (name tool)))
  tool)

(defn registered
  "Every tool a deriver is registered for."
  []
  (set (keys @derivers)))

;; =============================================================================
;; Probing
;; =============================================================================

(defn executable?
  "True iff `path` names a file this process can execute.

   A bare command name (no separator) is answered by asking PATH, because a
   name is not a file until something resolves it."
  [path]
  (boolean
   (when (and path (not (str/blank? (str path))))
     (let [p (str path)]
       (if (str/includes? p "/")
         (let [f (io/file p)] (and (.isFile f) (.canExecute f)))
         (try (zero? (:exit (sh/sh "sh" "-c" (str "command -v " p " >/dev/null 2>&1"))))
              (catch Exception _ false)))))))

(defn first-executable
  "The first path in `candidates` this process can execute, or nil."
  [candidates]
  (first (filter executable? (remove nil? candidates))))

(defn search-upward
  "Walk up from `dir` looking for `rel` under each ancestor.

   The shape a per-project tool install has: `node_modules/.bin/elm-format`
   sits at the project root, and the file being formatted is several
   directories below it."
  [dir rel]
  (loop [d (io/file (or dir "."))]
    (when d
      (let [c (io/file d rel)]
        (if (and (.isFile c) (.canExecute c))
          (.getAbsolutePath c)
          (recur (.getParentFile d)))))))

;; =============================================================================
;; Resolution
;; =============================================================================

(defn derive-binary
  "Run `tool`'s registered deriver, or nil. Never throws."
  [tool]
  (when-let [f (get @derivers (keyword (name tool)))]
    (try (f) (catch Throwable _ nil))))

(defn resolve-binary
  "Where `tool`'s executable is, by the documented precedence.

   `opts` may carry `:env` (an environment variable name) and `:default` (the
   bare command, used when nothing else answers). Answers a map so a caller
   can report WHICH rung decided, which is the difference between `verify`
   naming its oracle and merely having one:

       {:binary \"...\" :source :config | :env | :derived | :default
        :executable? bool}"
  ([tool] (resolve-binary tool nil))
  ([tool {:keys [env default] :as _opts}]
   (let [cfg (config-value (config-path tool))
         ev (when env (not-empty (System/getenv env)))
         der (when-not (or cfg ev) (derive-binary tool))
         [binary source] (cond
                           (not-empty (str cfg)) [(str cfg) :config]
                           ev [ev :env]
                           der [der :derived]
                           :else [(or default (name tool)) :default])]
     {:binary binary
      :source source
      :executable? (executable? binary)})))

(defn binary
  "Just the path `resolve-binary` chose."
  ([tool] (:binary (resolve-binary tool)))
  ([tool opts] (:binary (resolve-binary tool opts))))

(defn persist!
  "Resolve `tool` and keep the answer in the config when it was DERIVED.

   Only a derived answer is written back. A config answer is already there,
   an env answer belongs to the machine rather than to the operator, and a
   default is not knowledge worth recording. Answers the same map as
   `resolve-binary`, plus `:persisted?`."
  ([tool] (persist! tool nil))
  ([tool opts]
   (let [r (resolve-binary tool opts)]
     (assoc r :persisted?
            (boolean (and (= :derived (:source r))
                          (:executable? r)
                          (set-config! (config-path tool) (:binary r))))))))

(defn report
  "Every registered tool's resolution, for a doctor or a health check."
  []
  (into (sorted-map)
        (map (fn [t] [t (resolve-binary t)]))
        (registered)))

;; =============================================================================
;; Compiled helpers: the cache key of a build artifact
;; =============================================================================

(defn version-of
  "The version banner `binary` prints for `args`: its first output line,
   trimmed, or nil. Never throws: a toolchain that cannot be asked is the
   same as one with no version, and the caller decides what that means."
  [binary & args]
  (try
    (let [{:keys [exit out]} (apply sh/sh binary args)]
      (when (zero? exit)
        (some-> out str/split-lines first str/trim not-empty)))
    (catch Throwable _ nil)))

(defn helper-key
  "The cache key for a helper COMPILED from `texts` by the toolchain whose
   banner is `toolchain-version`. Pure.

   Both are inputs to the build, so both are in the key: a helper whose source
   is unchanged but whose compiler moved is a DIFFERENT binary. A Go helper
   bakes in its builder's GOROOT and keeps running after that root is gone,
   answering `cannot find package` for the standard library, which a
   source-only key cannot see.

   Files are joined with NUL, which no source text contains, so two lists
   cannot alias one payload. nil `toolchain-version` is accepted (the
   toolchain could not be asked) and keys as the empty banner, so the answer
   is still a value. `:length` is how many bytes of the SHA-256 to keep,
   default all 32."
  ([texts toolchain-version] (helper-key texts toolchain-version nil))
  ([texts toolchain-version {:keys [length] :or {length 32}}]
   (let [md (java.security.MessageDigest/getInstance "SHA-256")
         nul "\\u0000"
         payload (str (str/join nul texts) nul (or toolchain-version ""))]
     (->> (.digest md (.getBytes payload "UTF-8"))
          (take length)
          (map #(format "%02x" %))
          (apply str)))))

(defn unrunnable
  "Why starting `resolution`'s binary threw, as a value the caller can pass
   on: `{:error :reason :resolution}`.

   Two failures, two sentences. The binary is ABSENT (or not executable): a
   configuration answer, and `:reason` names the rung that resolved it and
   the config.edn key to set. Or the binary is there and this JVM still could
   not start it: a HOST answer. A JDK replaced under a running JVM loses its
   jspawnhelper and every ProcessBuilder.start throws from then on, naming
   the command rather than the helper, so a tier that reports only the first
   sentence sends the reader to config.edn for a problem that is not there.
   `:error` is `:<tool>/no-toolchain` or `:<tool>/host-cannot-spawn`."
  [tool resolution]
  (let [{:keys [binary source]} resolution
        t (name tool)]
    (if (executable? binary)
      {:error (keyword t "host-cannot-spawn")
       :reason (str binary " exists and is executable, yet this JVM could not"
                    " start it. The host cannot spawn processes (a JDK upgraded"
                    " under a running JVM loses its jspawnhelper): restart the"
                    " process; config.edn is not the problem.")
       :resolution resolution}
      {:error (keyword t "no-toolchain")
       :reason (str t " is not runnable. Resolved " binary " from "
                    (name (or source :default)) "; set [:formatters :" t
                    " :binary] in the host's config.edn.")
       :resolution resolution})))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Tool
  "How a tool is named: a keyword, or a string coerced to one."
  [:or :keyword :string])

(def Resolution
  "What every resolving entry answers.

   `:source` is the rung that decided, and it is the field that makes an
   error message falsifiable: without it a caller can say the tool is missing
   but not which answer it was looking at."
  [:map
   [:binary :string]
   [:source [:enum :config :env :derived :default]]
   [:executable? :boolean]])

(m/=> config-value [:=> [:cat [:sequential :any]] :any])
(m/=> set-config! [:=> [:cat [:sequential :any] :any] :boolean])
(m/=> config-path [:=> [:cat Tool] [:vector :any]])

(m/=> register-deriver! [:=> [:cat Tool fn?] :any])
(m/=> unregister-deriver! [:=> [:cat Tool] :any])
(m/=> registered [:=> [:cat] [:set :keyword]])

(m/=> executable? [:=> [:cat :any] :boolean])
(m/=> first-executable [:=> [:cat [:maybe [:sequential :any]]] [:maybe :string]])
(m/=> search-upward [:=> [:cat :any :string] [:maybe :string]])

(m/=> derive-binary [:=> [:cat Tool] [:maybe :string]])

(m/=> resolve-binary
      [:function
       [:=> [:cat Tool] Resolution]
       [:=> [:cat Tool [:maybe :map]] Resolution]])

(m/=> binary
      [:function
       [:=> [:cat Tool] :string]
       [:=> [:cat Tool [:maybe :map]] :string]])

(m/=> persist!
      [:function
       [:=> [:cat Tool] :map]
       [:=> [:cat Tool [:maybe :map]] :map]])

(m/=> report [:=> [:cat] :map])

(m/=> version-of [:=> [:cat :string [:* :string]] [:maybe :string]])
(m/=> helper-key
      [:function
       [:=> [:cat [:sequential :string] [:maybe :string]] :string]
       [:=> [:cat [:sequential :string] [:maybe :string] [:maybe :map]] :string]])

(m/=> unrunnable [:=> [:cat Tool Resolution]
                  [:map [:error :keyword] [:reason :string] [:resolution Resolution]]])
