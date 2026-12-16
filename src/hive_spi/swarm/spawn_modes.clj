(ns hive-spi.swarm.spawn-modes
  "Single source of truth for ling spawn modes and their properties.

   All consumers derive from this registry — no scattered enums.
   Leaf namespace: zero hive-mcp dependencies (safe to require anywhere).

   Design principle: Knowledge-Layer-First / SST (Single Source of Truth).
   Adding a new spawn mode = adding one entry here. All downstream
   validation, MCP schemas, strategy dispatch, and slot limits derive automatically.

   Extensible at runtime via register-mode! for addon-contributed modes
   (e.g. :tmux from hive-tmux). Core modes are baked in; addon modes
   are registered during IAddon initialize! lifecycle.

   Sum type: claude | vterm | headless | agent-sdk | <addon-contributed>
   MCP surface: claude | vterm | headless | <addon-contributed with :mcp? true>

   NOTE: hive-mcp owns ONLY abstract/generic modes here. Concrete provider-
   or implementation-specific modes (e.g. :hive-agent, :tmux) are
   contributed by addons via `register-mode!`."
  (:require [malli.core :as m]
            [hive-spi.schema.typed-contract :as tc]))

;; SPDX-License-Identifier: MIT

;; =============================================================================
;; Registry
;; =============================================================================

(def ^:private core-modes
  "Core spawn modes baked in at compile time. array-map preserves insertion order.

   hive-mcp owns ONLY abstract / generic spawn modes here. Concrete
   provider-specific or implementation-specific modes (e.g. :hive-agent,
   :tmux) are contributed by addons via `register-mode!` during their
   IAddon initialize! lifecycle. Provider keywords (:openrouter, :venice,
   …) are NEVER spawn modes — they belong to the provider/LLM-router
   layer behind the backend.

   Each mode has:
   - :description       Human-readable description
   - :requires-vessel?  Whether this mode needs a VESSEL (a host editor/terminal
                        adapter, e.g. an Emacs daemon or a Vim/VS Code bridge)
   - :requires-emacs?   DEPRECATED legacy spelling of :requires-vessel?; kept
                        on every entry so a reader of the old key still gets a
                        boolean. Read :requires-vessel? (or call
                        `requires-vessel?`), never this key.
   - :io-model          How I/O works (:buffer, :stdin-stdout, :api)
   - :slot-limit      Max concurrent instances (nil = unlimited)
   - :mcp?            Visible in MCP tool enums (default true)
   - :alias-of        If this mode is a static alias for another canonical
                      mode. nil = abstract; resolved dynamically via
                      headless-registry/resolve-default-backend.
   - :capabilities    Set of capability keywords this mode supports"
  (array-map
   ;; === Vessel-bound modes (need a host editor/terminal adapter) ===
   :claude      {:description        "Claude Code terminal — hive-claude bridge (default)"
                 :requires-vessel?   true
                 :requires-emacs?    true ;; DEPRECATED alias, see ns docstring
                 :io-model      :buffer
                 :slot-limit    6
                 :mcp?          true
                 :alias-of      nil
                 :capabilities  #{:interactive :vessel-visible :emacs-visible :dispatch :kill :interrupt}}

   :vterm       {:description        "Vessel buffer (Emacs vterm first) — raw vterm-mcp backend"
                 :requires-vessel?   true
                 :requires-emacs?    true ;; DEPRECATED alias, see ns docstring
                 :io-model      :buffer
                 :slot-limit    6
                 :mcp?          true
                 :alias-of      nil
                 :capabilities  #{:interactive :vessel-visible :emacs-visible :dispatch :kill}}

   ;; === Subprocess / API modes ===
   :headless    {:description        "Abstract headless mode — concrete backend resolved at spawn time via headless-registry (operator config or priority-ranked addon backends)"
                 :requires-vessel?   false
                 :requires-emacs?    false ;; DEPRECATED alias, see ns docstring
                 :io-model      :stdin-stdout
                 :slot-limit    nil
                 :mcp?          true
                 :alias-of      nil
                 :capabilities  #{:dispatch :kill :stdin :stdout-ring}}

   :agent-sdk   {:description        "Claude Agent SDK via subprocess"
                 :requires-vessel?   false
                 :requires-emacs?    false ;; DEPRECATED alias, see ns docstring
                 :io-model      :stdin-stdout
                 :slot-limit    nil
                 :mcp?          false
                 :alias-of      nil
                 :capabilities  #{:dispatch :kill :stdin :stdout-ring :subagents}}))

;; Addon-contributed spawn modes registered at runtime via register-mode!
(defonce ^:private addon-modes (atom {}))

(defn registry
  "Full spawn mode registry: core + addon-contributed modes."
  []
  (merge core-modes @addon-modes))

;; =============================================================================
;; Derived views (dynamic — include addon-contributed modes)
;; =============================================================================

(def all-modes
  "Set of all valid spawn mode keywords (core only, for backward compat)."
  (set (keys core-modes)))

(def all-mode-strings
  "Set of all valid spawn mode strings (core only, for backward compat)."
  (set (map name all-modes)))

(def mcp-modes
  "Ordered vector of core mode strings visible in MCP tool enums."
  (->> core-modes
       (filter (fn [[_k v]] (:mcp? v)))
       (mapv (comp name key))))

(def internal-modes
  "Set of core mode keywords that are internal (not MCP-visible)."
  (->> core-modes
       (remove (fn [[_k v]] (:mcp? v)))
       (map key)
       set))

(def mode->slot-limit
  "Map of mode keyword -> slot limit (nil = unlimited). Core only."
  (into {} (map (fn [[k v]] [k (:slot-limit v)])) core-modes))

(def vessel-modes
  "Set of modes that require a vessel (a host editor/terminal adapter).
   Canonical name; `emacs-modes` is the deprecated alias."
  (->> core-modes
       (filter (fn [[_k v]] (:requires-vessel? v)))
       (map key)
       set))

(def emacs-modes
  "DEPRECATED alias of `vessel-modes`. Kept so a caller still reading the old
   name keeps working; read `vessel-modes` in new code."
  vessel-modes)

(def headless-modes
  "Set of modes that do NOT require a vessel (subprocess or API)."
  (->> core-modes
       (remove (fn [[_k v]] (:requires-vessel? v)))
       (map key)
       set))

(def alias-map
  "Map of alias keyword -> canonical keyword. Only entries with :alias-of."
  (->> core-modes
       (filter (fn [[_k v]] (:alias-of v)))
       (into {} (map (fn [[k v]] [k (:alias-of v)])))))

;; =============================================================================
;; Functions
;; =============================================================================

(defn valid-mode?
  "Check if mode (keyword or string) is a valid spawn mode.
   Checks both core and addon-contributed modes."
  [m]
  (let [kw (if (keyword? m) m (keyword m))]
    (or (contains? all-modes kw)
        (contains? @addon-modes kw))))

(defn resolve-alias
  "Resolve a mode to its canonical form via static :alias-of metadata.

   :headless is ABSTRACT post-cleanup — it has no static :alias-of, so this
   function returns :headless unchanged. The concrete backend (:agent-sdk,
   :hive-agent, …) is resolved at spawn time via
   `hive-mcp.agent.ling.headless-registry/resolve-default-backend` (operator
   override + priority-ranked addon backends), NOT here.

   Use this only for static alias resolution. For dynamic backend resolution
   of :headless, call `hive-mcp.agent.ling.lifecycle/resolve-effective-mode`."
  [mode]
  (get alias-map mode mode))

(defn requires-vessel?
  "Does this spawn mode require a vessel (a host editor/terminal adapter)?

   A mode spec written before the vessel-neutral rename carries only the
   legacy :requires-emacs? key, so both keys are read, the canonical one
   first."
  [mode]
  (let [spec (get (registry) mode)]
    (if (contains? spec :requires-vessel?)
      (boolean (:requires-vessel? spec))
      (boolean (:requires-emacs? spec)))))

(defn requires-emacs?
  "DEPRECATED alias of `requires-vessel?`. Emacs is one vessel: the question
   this answers is whether the mode needs a vessel, not whether it is Emacs."
  [mode]
  (requires-vessel? mode))

(defn slot-limit
  "Get the slot limit for a mode (nil = unlimited)."
  [mode]
  (or (get mode->slot-limit mode)
      (get-in @addon-modes [mode :slot-limit])))

(defn io-model
  "Get the I/O model for a mode (:buffer, :stdin-stdout, :api)."
  [mode]
  (get-in (registry) [mode :io-model]))

(defn capabilities
  "Get the capability set for a mode.

   During the deprecation window the vessel-bound modes carry BOTH the
   vessel-neutral :vessel-visible and its legacy :emacs-visible, so a caller
   reading the SET (not only `has-capability?`) still finds the old name."
  [mode]
  (get-in (registry) [mode :capabilities] #{}))

(def legacy-capability-aliases
  "Capability keywords that were renamed to vessel-neutral spellings, old
   spelling -> canonical spelling. A caller asking with the old name still
   gets the honest answer."
  {:emacs-visible :vessel-visible})

(defn has-capability?
  "Check if a mode has a specific capability.

   A capability spelled with a deprecated name (see `legacy-capability-aliases`)
   is normalized before the lookup, so `:emacs-visible` and `:vessel-visible`
   answer the same."
  [mode capability]
  (contains? (capabilities mode)
             (get legacy-capability-aliases capability capability)))

(defn mcp-enum
  "Generate MCP JSON schema enum for spawn_mode tool definitions.
   Includes both core and addon-contributed MCP-visible modes."
  []
  (let [addon-mcp (->> @addon-modes
                       (filter (fn [[_k v]] (:mcp? v)))
                       (mapv (comp name key)))]
    (into mcp-modes addon-mcp)))

;; =============================================================================
;; Runtime Extension (for addons)
;; =============================================================================

(defn- mirror-readiness
  "Return `mode-spec` with BOTH readiness spellings, whichever one the caller
   wrote, equal to the boolean they meant. A spec written before the
   vessel-neutral rename carries only :requires-emacs?; one written after it
   carries only :requires-vessel?. Either way a reader of the raw registry map
   (hive-mcp config/doctor.clj, config/skill.clj) sees the answer, and cannot
   classify an addon mode as editor-free because it spelled the key the new
   way. A spec that declares neither key is returned untouched."
  [mode-spec]
  (let [declared (cond (contains? mode-spec :requires-vessel?) (:requires-vessel? mode-spec)
                       (contains? mode-spec :requires-emacs?)  (:requires-emacs? mode-spec)
                       :else ::absent)]
    (if (= ::absent declared)
      mode-spec
      (assoc mode-spec
             :requires-vessel? (boolean declared)
             :requires-emacs?  (boolean declared)))))

(defn- mirror-capabilities
  "Return `mode-spec`'s :capabilities with the missing spelling of every
   renamed capability it declares (see `legacy-capability-aliases`), so a
   legacy reader of the SET — (contains? (capabilities m) :emacs-visible) —
   gets the honest answer for an addon mode too, not only for a core one.
   A spec with no :capabilities is returned untouched."
  [mode-spec]
  (let [caps (:capabilities mode-spec)]
    (if (coll? caps)
      (let [mirrored (reduce (fn [acc [old new]]
                               (cond (and (contains? acc old) (not (contains? acc new)))
                                     (conj acc new)
                                     (and (contains? acc new) (not (contains? acc old)))
                                     (conj acc old)
                                     :else acc))
                             (set caps)
                             legacy-capability-aliases)]
        (if (= mirrored (set caps))
          mode-spec
          (assoc mode-spec :capabilities mirrored)))
      mode-spec)))

(defn register-mode!
  "Register an addon-contributed spawn mode at runtime.
   Called during IAddon initialize! lifecycle.
   Mode-spec follows the same schema as core modes.
   Idempotent: re-registration replaces silently.

   The spec is stored with the vessel-neutral :requires-vessel? key and the
   :vessel-visible capability AND their deprecated :requires-emacs? /
   :emacs-visible aliases, mirroring whatever spelling the addon used, so a
   reader of the old name never sees a mode as editor-free during the
   deprecation window. See `mirror-readiness` and `mirror-capabilities`.

   Returns the mode keyword."
  [mode-kw mode-spec]
  {:pre [(keyword? mode-kw) (map? mode-spec)]}
  (swap! addon-modes assoc mode-kw (-> mode-spec mirror-readiness mirror-capabilities))
  mode-kw)

(defn deregister-mode!
  "Remove an addon-contributed spawn mode. For addon shutdown.
   No-op if mode is a core mode or not registered."
  [mode-kw]
  (swap! addon-modes dissoc mode-kw)
  mode-kw)

;; =============================================================================
;; Contracts
;; =============================================================================

(def ModeSpec
  "A spawn mode's registry entry. Open: an addon may declare more keys, and
   `register-mode!` only demands a map."
  [:map
   [:description {:optional true} :string]
   [:requires-vessel? {:optional true} :boolean]
   [:requires-emacs? {:optional true} :boolean]
   [:io-model {:optional true} :keyword]
   [:slot-limit {:optional true} [:maybe :int]]
   [:mcp? {:optional true} :boolean]
   [:alias-of {:optional true} [:maybe :keyword]]
   [:capabilities {:optional true} [:set :keyword]]])

(def ModeRef
  "A mode as callers pass it. `valid-mode?` coerces strings and symbols with
   `keyword`; the lookups take the key as given, so anything is a (possibly
   unregistered) mode there. Generates every core mode, in more than one
   spelling, beside unregistered names and nil."
  [:maybe {:gen/elements [:claude :vterm :headless :agent-sdk "claude" 'vterm
                          :tmux :ghost "nope" nil]}
   [:or :keyword :string :symbol]])

(m/=> registry [:=> [:cat] [:map-of :keyword ModeSpec]])
(tc/ann-op registry)
(m/=> valid-mode? [:=> [:cat ModeRef] :boolean])
(tc/ann-op valid-mode?)
(m/=> resolve-alias [:=> [:cat :any] :any])
(tc/ann-op resolve-alias)
(m/=> requires-vessel? [:=> [:cat :any] :boolean])
(tc/ann-op requires-vessel?)
(m/=> requires-emacs? [:=> [:cat :any] :boolean])
(tc/ann-op requires-emacs?)
(m/=> slot-limit [:=> [:cat :any] [:maybe :int]])
(tc/ann-op slot-limit)
(m/=> io-model [:=> [:cat :any] [:maybe :keyword]])
(tc/ann-op io-model)
(m/=> capabilities [:=> [:cat :any] [:set :keyword]])
(tc/ann-op capabilities)
(m/=> has-capability? [:=> [:cat :any :any] :boolean])
(tc/ann-op has-capability?)
(m/=> mcp-enum [:=> [:cat] [:vector :string]])
(tc/ann-op mcp-enum)
(m/=> register-mode! [:=> [:cat :keyword :map] :keyword])
(tc/ann-op register-mode!)
(m/=> deregister-mode! [:=> [:cat :any] :any])
(tc/ann-op deregister-mode!)
