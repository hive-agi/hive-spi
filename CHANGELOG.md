# Changelog

Notable changes to hive-spi. Format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/); versioning follows
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

This file starts at 1.0.0. Earlier history is in the git log and the release
tags (v0.1.0 through v0.2.1).

## What the version number promises

The public contract is the protocol names and their method signatures, the
schemas in `hive-spi.schema.*`, and the `slot` / `provider` injection APIs.
Removing a protocol, renaming a method, or changing an existing method's arity
is major. Adding a protocol, including an optional extension protocol, is
minor. Adding a method to an existing protocol is major, because every
implementation must grow it; new behaviour arrives as a new optional protocol
instead.

The library declares no third-party runtime dependencies, so it cannot
contribute a version conflict to a consumer's tree.

## [Unreleased]

### Added

- `hive-spi.guard.okf` (.cljc): a GuardRule as one Open Knowledge Format v0.2
  concept document, as data. Pure `rule->okf-doc` and `okf-doc->rule` round
  trip every GuardRule; the body's `guard-rule` fence is authoritative and the
  frontmatter `guard` block (phases, verdict, predicates, harness, project and
  agent-kind scope) is a derived index, refused when it disagrees. Schemas
  `OkfGuardDoc`, `Frontmatter`, `GuardBlock`, `Verified`, `Source`. Profile:
  `docs/okf-guard-profile.md`. YAML and file I/O stay with the caller.
- `hive-spi.tool.contract` (.cljc): what an MCP tool tells a client beside
  its inputSchema. Schemas `ToolAnnotations`, `Presentation` and
  `ResultContract` (an object JSON schema); pure `hints`, `presentation`,
  `presented` (a tool map's own :title and :annotations over the registered
  presentation, hint by hint, malformed values dropped, a keyword key beating
  a string key) and `root-annotations` (a root states a hint only when every
  command holds it). Two open multimethods: `tool-presentation`, dispatched
  on the tool name (default nil, so a tool map's own keys stand alone), and
  `result-contract`, dispatched on [tool command] (default nil), with
  `output-schema` deriving the JSON Schema. Moved from hive-mcp PR #784 with
  its golden, property and mutation tests.
- `hive-spi.tool.conformance` (.cljc): observations of a tool's presentation
  and of a structured result against its [tool command] contract.

- `hive-spi.agent.spawn-route`: the spawn-route contract between the agent
  backend that owns provider, model and vendor routing (hive-agent) and the
  components that ask it for a route (the hive-mcp spawn path, the agent
  tool's parameter docs). `ISpawnRouter` (`route-spawn`) resolves a request
  `{:provider :model :agent-type :spawn-mode}` — provider and model as raw
  strings — to a hive-dsl.result Result: `{:ok {:provider :model
  :requested-model? :available-models?}}` or `{:error kw :message str :fix
  str}`. The optional `ISpawnPreflight` (`preflight`) says whether a provider
  can serve, and the optional `ISpawnParamDocs` (`param-docs`) carries the
  model and provider help text a tool description shows.
  `hive-spi.agent.spawn-route.registry` is its single slot: with nothing
  installed the Noop passes the request through (`{:ok request}`), refuses
  nothing and documents nothing, and the facade turns a throw or an answer
  outside the Result vocabulary into a refusal. The stub
  (`hive-spi.agent.spawn-route.stub`) and the conformance suite
  (`hive-spi.agent.spawn-route/conformance`) are the reference router and the
  law suite that the agent backend and the spawn path reuse in their tests
  (no with-redefs).
- `hive-spi.json` (cljc): `encode`, `decode`, `decode-or-nil` and
  `decode-stream` (JVM and babashka), one home for the JSON helpers the fleet
  copies. `encode` writes byte for byte what clojure.data.json 2.5.2 wrote
  ("/" escaped unless `:escape-slash? false`, non-ASCII as lowercase
  `\uXXXX`, keywords and symbols by name, Date with its milliseconds, Float by
  `Float.toString`, Java maps, collections and arrays) and refuses what it
  refused with ex-info `{:json/error :json/unencodable :json/class ...}`.
  Backends: Jackson through jsonista on the JVM, cheshire under babashka
  (`bb test:bb` runs the same rows), js/JSON in ClojureScript (compile gate
  only). `decode` throws ex-info `{:json/error :json/invalid}`;
  `decode-or-nil` never throws. `hive-spi.mcp.content/to-json` now encodes
  through it; its golden bytes are unchanged.
  What it writes is a CLOSED table: data.json's open `JSONWriter` protocol is
  gone from this path, so a consumer's `extend-protocol JSONWriter` (or
  `extend` of `clojure.data.json/JSONWriter`) no longer applies to `encode`
  or `to-json`; such a value is refused with the ex-info above. Turn it into
  data `encode` writes before calling it.
  Also as data.json: an empty Java array is `null`. Nesting is limited to
  2000 levels on the JVM and under babashka (data.json overflowed the
  default stack near 2700 on the JVM; Jackson's default limit of 1000 is
  raised); deeper data, and a `java.sql.Time` (data.json let an
  UnsupportedOperationException escape), are refused with the same ex-info.
  Under babashka `encode` writes into one StringBuilder in one pass, about
  4 times faster than before on a 31 kB value (median 38 ms -> 9 ms; still
  about 13 times slower than data.json's 0.7 ms there; the JVM path is
  unchanged).
- Dependency: `metosin/jsonista 1.0.2`, which brings jackson-core,
  jackson-databind and jackson-datatype-jsr310 2.22.3 to every consumer's
  tree. hive-spi.json needs jackson-core >= 2.17 (`JsonWriteFeature`
  `ESCAPE_FORWARD_SLASHES`, `WRITE_HEX_UPPER_CASE`); an older resolved Jackson
  fails loudly when the namespace loads. A decoded small integer is now an
  Integer and a big one a BigInteger (data.json gave Long and BigInt).

- `hive-spi.worktree`: the worktree contract. `WorktreeRecord`
  {:repo :path :branch :owner :card :base :created}; the protocol
  `IOwnerLiveness` (`owner-status` answers :live, :parked, :dead or :unknown,
  for the owner's whole lineage); `dead?` and `lineage-status` (a parked owner
  whose successor lives is :live, one unknown link keeps a lineage from being
  :dead); the backbone subjects `hive.v1.worktree.{entered,left,kept,orphaned}`
  with their payload schemas; and `conformance`, the cases an adapter must
  pass. `hive-spi.worktree.registry` is its single slot: the Noop answers
  :unknown for every owner, and the facade turns a throw or an answer outside
  the vocabulary into :unknown. Unknown is never read as dead.
- `hive-spi.kanban/card-done-subject` (`hive.v1.kanban.card-done`) and its
  payload schema `CardDone` {:task-id :project-id}.
- A cold ClojureScript compile gate, `scripts/cljs-check.sh`: it compiles
  `dev/hive_spi/cljs_gate.cljc` cold (fresh AOT cache and output directory,
  both under `target/`), a namespace that requires every `.cljc` under `src/`,
  and `scripts/cljs-warnings.sh` classifies each compiler warning. A warning in
  this repository fails the gate; a dependency warning fails it unless
  `scripts/cljs-known-dependency-warnings.txt` names it with its own card, and
  an entry that matches nothing fails as stale. `test/hive_spi/cljs_gate_test.clj`
  fails if the gate's require list and `src/` drift apart. The compiler exits 0
  on "Use of undeclared Var", which is a run-time failure in ClojureScript,
  hence classifying the output instead of trusting the exit status.
- `hive-spi.await.defprotocol-once`: the `defprotocol-once` macro, moved out of
  `hive-spi.await.ports` so a ClojureScript caller can reach it through a macro
  namespace. Additive; the namespace is new.

### Fixed

- `hive-spi.schema.typed` no longer warns under ClojureScript. Its `m/=>`
  contract vectors named `typed.clojure/ann`, `typed.clojure/defalias` and
  `typed.clojure/U` as literals; `m/=>` expands in code position and
  re-resolves every symbol of the schema through the analyzer, which reports
  "No such namespace: typed.clojure" (typed ships no ClojureScript source).
  The symbols are now private constants, analysed as symbols rather than
  qualified ones, and the registered schemas still hold the same
  fully-qualified symbol on both platforms. The emitted `tc/ann` forms are
  unchanged.
- `hive-spi.await.ports` no longer warns "Use of undeclared Var" on every
  protocol var and method. Its own `defprotocol-once` call was analysed as an
  ordinary fn call, because a `.cljc` cannot reach its own macro by
  self-requiring (circular dependency) or with a `:require-macros` clause
  (absent from Clojure 1.12's `clojure.core.specs.alpha/ns-form`). The macro
  now lives in `hive-spi.await.defprotocol-once`, and the guards are plain
  `when`s instead of `#?(:cljr true ...)` wrappers that never checked.

- `hive-spi.artifact.record`: `ArtifactRecord`, one swarm work product as
  data (path, kind, sha256, bytes, UTC instant, lane, optional run, card,
  mode, retention), so a lane's files can be registered, queried and expired
  through hive memory instead of living in ad hoc folders. Pure leaf: schemas,
  a total `from-manifest-line` mapper for the lines the funeraria harness
  already appends to `artifacts.manifest.edn` (unqualified keys map onto the
  qualified record), `record->tags`, `sha12`, `valid?` and `explain`.
  - `ArtifactKind` is closed (`:screenshot :transcript :log :table :patch
    :data :report-binary :other`). A line with an unknown kind is refused;
    a registry must quarantine the file it names and never reap it.
  - `LaneId` and `CardId` are tag-safe (`[A-Za-z0-9][A-Za-z0-9._-]{0,127}`);
    a bad id is an error value, never slugged, so `record->tags` cannot
    inject a comma, colon or newline into a stored tag.
  - Every string schema matches the WHOLE string, so a trailing newline is
    refused on the JVM and in JS alike. `AbsolutePath` is lexically
    normalised (no `.`, `..`, `//`, NUL, CR or LF); containment under the
    artifact root is the registry's check.
  - `from-manifest-line` is total over sorted maps, string keys and non-map
    input, drops nil optional keys, maps `#inst` values to ISO-8601 UTC text,
    refuses an integer mode (`600` and `0600` cannot be told apart), refuses a
    misspelt sensitive flag instead of dropping it, and bounds the strings,
    keywords and numbers it echoes in an error. `RunId` is tag-safe like
    `LaneId`. Every refusal names its rule. Order records by the parsed
    instant, not the string.
  Additive: a new namespace, no existing name changes.
- `hive-spi.await.*`: the single-shot await probe contract, so a concrete
  await source ships as an addon and the host's poll engine waits on it
  without naming its backend.
  - `ports`: `IProbeSource` (`descriptor`, `parse-spec`, `probe!`,
    `judge`), `ISecretScheme` (`scheme`, `valid-id?`, `resolve!`, bounded by
    the scheme itself) and `IPollScheduler` (`schedule-repeating!`,
    `shutdown!`), plus the `SourceDescriptor`, `Shape`, `Timing`,
    `ProbeCtx`, `Observation`, `Verdict` and `ErrorKeyword` schemas. The
    clock is `hive-spi.time.ports/IClock`.
  - `registry`: sources keyed by descriptor `:type`, schemes by name.
    `port->protocol` is checked on register, and a malformed descriptor or
    scheme name throws `:await/invalid-provider`.
  - `spec`: the pure shared rules: `kw-keys`, `closed-spec` /
    `unknown-keys` (closed at EVERY depth, so a key nested under a known
    one is refused), `refusal`, `allowed!` (default deny), the comparators,
    `compare-values`, the timing checks and `closed-schema?`.
  - `catalog`: source type and secret scheme to addon, as data;
    `missing-source` / `missing-scheme` name the addon to install.
  - `bounded-regex`: time-bounded matching for caller-supplied regexes,
    moved from the host.
  - `conformance`: `defconformance` / `run-conformance` over
    `IProbeSource`, including the nested-unknown-key and no-secret cases.
  - `stub`: a stub source, secret scheme and manual scheduler, run through
    the suite in this repo's tests.
  The await namespaces ship as source and stay out of
  `:aot/source-namespaces`.
- Guard rule scope. `GuardRule` takes two optional keys,
  `:rule/projects #{string}` and `:rule/agent-kinds #{keyword}`, and
  `GuardEvent` takes the matching optional `:project/ids` (the touched HCR
  project plus its ancestors) and `:agent/kind` (`:coordinator`, `:ling`,
  `:human-session`, ...). `hive-spi.guard.rule/candidate?` now also checks
  `applies-to-projects?` and `applies-to-agent-kind?`. A scope that is absent
  or empty means everywhere, so existing rules are unchanged. A scoped rule
  never fires on an event whose host left those keys unresolved.
- `hive-spi.schema.typed-contract/ann-op`: `(tc/ann-op f)` after `(m/=> f ..)`
  derives the Typed Clojure `t/ann` from the registered contract, so the malli
  and typed rungs share one source. It expands to nil unless the run sets
  `-Dhive.spi.typed=true` with typed.clojure loaded (the `:typed` alias sets
  the property), refuses a var with no contract, and defines no var.
  `hive-spi.schema.typed/contract-schema` and `contract-ann-form` expose the
  lookup and the projection.
- Every public defn with an m/=> contract under `src` now carries
  `(tc/ann-op f)`: 439 forms in 80 namespaces, inserted by
  `dev/gen_typed_ann.clj` (babashka, idempotent).
- `schema->type` projects `[:? T]` params to one arity per choice and a
  trailing `[:* T]` / `[:+ T]` to a rest arg, so optional and variadic
  contracts give `t/IFn` arities instead of a positional `Seqable`.

- `hive-spi.memory.entry/try-parse` and `instant-parsers`: timestamp parsing
  as an ordered parser vector answering a hive-dsl Result
  (`:timestamp/blank`, `:timestamp/unparseable` with the parsers tried).
  `parse-instant` keeps its nil-on-miss contract on top of it. Only a
  `DateTimeParseException` moves to the next parser; any other throwable is
  a defect and propagates.

- `hive-spi.provider/via-capable` takes the call as one opts map,
  `(via-capable reg subject {:subject-key .. :capability .. :f ..})`. The
  positional five-argument arity is kept and delegates.

- `hive-spi.memory.conformance/skip-reason`: the pure skip decision the
  runner reports. Skips are now logged through `hive-spi.log.ports` instead
  of printed to stdout.
- `hive-spi.working-memory`: the shared working-memory contract for a swarm
  subgroup coordinating on one kanban card or epic. `IWorkingMemoryStore`
  (`get-entry`, `put-cas!`, `watch!`, `delta-since`) with a per-key REVISION a
  compare-and-set is judged against and a delta that RE-DELIVERS an edited key
  (which a timestamp or append-only cursor would miss); `IConsolidation`
  (`consolidate!`, the terminal-entry fold into long-term memory) and
  `IActivation` (`activate`, the bundle a spawned ling starts from).
  `hive-spi.working-memory.ports` carries the `WorkingEntry` and delta schemas;
  `.entry` the pure entry helpers; `.lifecycle` the status transitions as a
  CLOSED data table; `.registry` the single-slot injection point; and
  `.conformance` the executable store contract. Contracts only — no engine,
  no backend, no IO; the reference in-memory store is test-only. Minor: new
  protocols, so nothing existing changes.

- `hive-spi.embeddings.space`: the EmbeddingSpace value layer, moved here
  from hive-mcp.embeddings.space so a vector-store backend can stamp, admit
  and audit collections with no host on the classpath (`->space`,
  `space-id`, `check-compatible!`, `space->metadata`, `metadata->space`,
  `admit`, `audit`, and the `EmbeddingSpace`, `SpaceId`, `Admission`,
  `AuditRow` schemas). Pure; no dependencies beyond malli.

- `hive-spi.vector.host-services`: what a vector-store backend asks of its
  host, as data. The host publishes capability keyword -> fn
  (`register-services!`); a backend calls through `soft` (resolved at call
  time, with a declared fallback) or `invoke`. `catalog` documents the
  contract: the active embedding provider, per-type routing and spaces,
  query shaping, config lookup, federated ingest search, the process-wide
  embedding gate, and the host's named-collection port. Lets a backend addon
  depend on hive-spi alone instead of resolving host symbols by name.

- `hive-spi.projection.ports`: `FloorProjection` (`project-floor`), the
  floor-lane projection of a host's catchup drain, behind a single slot
  (`set-projection!`, `get-projection`, `projection-set?`,
  `clear-projection!`) and the host call site `project-or-identity`, which
  sends the entry whole when nothing is installed. With
  `hive-spi.projection.stub` and `hive-spi.projection.conformance`, a suite
  checking the port's laws (address kept, never a pointer, never grows,
  idempotent) that an outside projection runs against itself.

- `hive-spi.swarm.dispatch`: `ITaskDispatcher` (`dispatch-task!`,
  `capabilities`), the optional `IDispatcherHealth`, and a priority registry
  (`register-dispatcher!`, `unregister-dispatcher!`, `registered`). With
  `hive-spi.swarm.dispatch.stub` and `hive-spi.swarm.dispatch.conformance`, a
  suite an outside dispatcher runs against itself.

- `hive-spi.swarm.ports.agent-context`: `ICallerIdContext`, an optional
  extension of the installed agent context answering the caller id of the
  tool call in flight (the identity enclave scoping keys on), and the
  `current-caller-id` reader, which answers nil for the Noop, for a context
  without the extension, and when the host's lookup throws.
- `hive-spi.agent.run-control`: host-neutral run-control ports, one
  capability per protocol (`IRunSubmit`, `IRunContinue`, `IRunAwait`,
  `IRunObserve`, `IRunCancel`, `IRunCleanup`), with malli shapes (`RunSpec`,
  `RunHandle`, `RunStatus`, `RunOutcome`, `Cursor`, `TranscriptRef`) and
  optional `:run/task-id` / `:run/attempt` correlation that a handle echoes
  unchanged. The shapes and arities are those of
  `hive-agent.ports.run-control`, so hive-agent can adopt the ports without
  changing a caller.
- `hive-spi.agent.transcript`: `ITranscriptQuery`, the read-only, path-blind
  side of an agent transcript (`transcript-since`, `query-by-agent`), plus
  `evidence?`, which is false for an entry marked `:transcript/truncated?`.
- `hive-spi.agent.conformance`: the TCK for both ports, shipped in src so an
  adapter in another repo can run it (`defconformance`, `run-conformance`).
  `hive-spi.agent.stub` is the in-memory reference implementation that passes
  it.
- `hive-spi.agent.conformance`: the `:await-ms` option (default
  `default-await-ms`, 1000) sets how long a case waits in `await-run` for a
  run it has ended or cancelled.

### Changed

- `hive-spi.swarm.spawn-modes`: the vessel-neutral rename keeps both spellings
  live for the deprecation window. `:claude` and `:vterm` carry BOTH
  `:vessel-visible` and the legacy `:emacs-visible` in their capability set, so
  a caller reading the set (not only `has-capability?`) still finds the old
  name; `register-mode!` mirrors `:requires-vessel?` / `:requires-emacs?` and
  `:vessel-visible` / `:emacs-visible` onto an addon mode spec from whichever
  one it declared, so a raw reader of the registry map (hive-mcp
  `config/doctor.clj`, `config/skill.clj`) cannot classify an addon mode as
  editor-free. `requires-vessel?` is now the contracted subject the trifecta
  exercises, and its relation also checks the deprecated alias and the raw
  legacy key.

- `hive-spi.agent.conformance`: the await and cancel cases now require
  `:run/final-cursor` to be the cursor of the last transcript entry, so an
  outcome pointing past the transcript no longer passes. A case about an
  optional port (`IRunCancel`, `IRunCleanup`, `IRunContinue`) that the
  implementation does not satisfy is reported under `:skipped` with a reason,
  not under `:ran`.

### Fixed

- `hive-spi.agent.stub`: concurrent `submit!` calls get distinct run ids (the
  id is minted in the swap that files the run); `finish!` leaves an already
  terminal run as it is and files nothing for an unknown handle; `await-run`
  with a non-numeric timeout answers the err `:run/invalid-timeout` instead of
  throwing.

## [1.4.2] - 2026-10-01

### Added

- `hive-spi.memory.ports`: `IMemoryStoreScan`, a port for complete
  enumeration of a memory store, with matching conformance checks and stub
  support. `IMemoryStore` is now guarded against redefinition on reload.

## [1.4.1] - 2026-09-24

No contract change. The jar is published to Clojars AOT-compiled
(`:clojars-aot`), with optional integrations shipped as source.
`hive-spi.swarm.guards` logs through `hive-spi.log.ports` instead of
requiring timbre.

## [1.4.0] - 2026-09-24

### Added

- `hive-spi.memory.conformance`, `hive-spi.memory.entry`,
  `hive-spi.memory.stub`: an `IMemoryStore` conformance suite, entry helpers
  and an atom-backed stub.
- `hive-spi.catchup.registry`: a catchup block contribution registry.
- `hive-spi.kanban`, `hive-spi.kanban.registry`, `hive-spi.kanban.stub`: the
  `IKanbanRead` / `IKanbanWrite` port, its registry and a recording stub.
- `hive-spi.memory.decorate`: a store decorator chain in the memory registry,
  and `:embed-text` in the store contract.
- `hive-spi.memory.ports`: `IMemoryStoreRoutingEmbedText`, relocation that
  embeds the caller's text.

## [1.3.0] - 2026-09-20

### Added

- `hive-spi.native`: portable native ports, hive-cabi/v1 schemas, loader registry and conformance observations.

- `hive-spi.swarm.dispatch-context`: `IDispatchContext` with its two values,
  `TextContext` and `RefContext`, and `->text-context`, `->ref-context`,
  `ensure-context`. It is the dispatch-context protocol hive-mcp carried as
  `hive-mcp.protocols.dispatch`, made host-free: a `RefContext` takes its
  reconstruction function as data and resolves no host namespace, and one
  built without a function resolves to its prompt and references unexpanded.
  `resolve-context` never throws; a throwing reconstruction is reported
  inside the resolved prompt. A new protocol, so minor.
- `hive-spi.swarm.ports.memory-scope`: `IDiscPropagation`, an optional
  extension of the installed memory-scope port, and `content-changed!`, the
  function consumers call. A swarm that sees a claimed file's content change
  tells the host with a cause keyword (`:hash-mismatch`); the host owns what
  that cause weighs and what it spreads to. `content-changed!` answers nil
  for the Noop, for a host that lacks the extension and for a host whose
  propagation throws. `IProjectScope`, `IDiscStaleness` and `noop` are
  untouched, so every existing implementation keeps working. Minor.
- `hive-spi.memory.conformance`: the executable IMemoryStore contract, as data
  (`cases`) with two projections, `defconformance` (one deftest per case) and
  `run-conformance`. Covers every IMemoryStore method, every documented
  query-entries opt, the expiry and duplicate paths, the degraded semantic
  branch, and each role protocol when the store satisfies it.
- `hive-spi.memory.stub`: atom-backed reference store that passes the suite;
  an optional `:embedder` turns its semantic branch on.
- `hive-spi.memory.entry`: pure entry helpers (type tokens, ISO parsing,
  expiry predicates, reference filter, ordering, projection).
- `hive-spi.memory.ports/degraded-search-result`: the value search-similar
  returns when supports-semantic-search? is false.
- `hive-spi.catchup.registry`: a contribution registry for catchup blocks.
  A contributor (a host domain or an addon) registers
  `{:block/id kw :block/fn (fn [ctx]) :block/order int}`; the host calls
  `compose` with a context and receives `{:blocks {id value} :failed {id
  message}}`, blocks run in `:block/order` and a throwing block never aborts
  the others. Minor: a new seam, nothing existing changed.
- `hive-spi.kanban`: the kanban port. `IKanbanRead` (`list-tasks`,
  `get-task`) and `IKanbanWrite` (`transition!`, `create-task!`), the malli
  schemas for their arguments and results (`Task`, `ListQuery`,
  `TransitionRequest`, `CreateRequest`, `TransitionResult`, `CreateResult`),
  and `conformance`, the cases every provider and every double must pass.
  `hive-spi.kanban.registry` keys the two roles separately and fronts them
  with a facade that degrades to Noops (reads empty, writes
  `{:err {:error :kanban/provider-unavailable}}`) when nothing is
  registered. `hive-spi.kanban.stub` is a recording, atom-backed double held
  to the same conformance. hive-mcp carries this port host-local as
  `hive-mcp.spi.kanban`; this is its library home. New protocols, so minor.

### Changed

- IMemoryStore method docstrings now state the contract the conformance suite
  pins: add-entry! returns the id, cleanup-expired! returns
  `{:count n :deleted-ids [...]}`, search-similar returns a sequential and the
  degraded value when unsupported, :type compares by name, :tags are a set.

### Fixed

- `hive-spi.schema.derive`: a throwing projection no longer takes the
  compile-op bundle down.

## [1.2.0] - 2026-09-19

### Added

- `hive-spi.vector.ports`, `hive-spi.vector.memory`: a vendor-neutral port
  for a named vector collection.
- `hive-spi.swarm.protocol`, `hive-spi.swarm.bootstrap`: the swarm registry
  and bootstrap protocols.
- `hive-spi.swarm.agent`, `hive-spi.swarm.agent-types`,
  `hive-spi.swarm.spawn-modes`: `IAgent` and the agent-type / spawn-mode
  registries.
- `hive-spi.swarm.ports.events`, `hive-spi.swarm.ports.memory-scope`,
  `hive-spi.swarm.ports.agent-context`, `hive-spi.swarm.ports.ling-host`:
  host ports for events, scope, agent context and ling host.
- `hive-spi.swarm.ports.messaging`: a platform-agnostic messaging port with
  inbox sinks.
- `hive-spi.swarm.guards`: the swarm process-role guards.
- `hive-spi.swarm.ling-strategy`, `hive-spi.swarm.spawn-store`,
  `hive-spi.swarm.ledger`: the ling-strategy, spawn-store and ledger
  contracts.

### Fixed

- `stop-dag!` returns the scheduler's stop summary, and reports a host
  failure as `{:stopped false :error}`.

## [1.1.1] - 2026-09-14

### Added

- `hive-spi.vessel`: `IRenderer`, a presentation-only renderer port.

### Fixed

- The `:cljs` arm of seven `.cljc` namespaces named JVM-only primitives
  (`requiring-resolve`, `format`, `*err*`, `java.time`, `System`); each now
  loads on ClojureScript.

## [1.1.0] - 2026-09-06

### Added

- `hive-spi.ingest.model`, `hive-spi.ingest.ports`,
  `hive-spi.ingest.registry`, `hive-spi.ingest.tck`: the seam that lets a
  closed ingest pipeline take community providers.

## [1.0.0]

The seam stopped moving. Nothing in the contract changed for this release.
1.0.0 is the promise that it will not change silently from here, made because
hive-mcp cannot promise stability over ports that do not promise it.

### Added

- `CHANGELOG.md` (this file) and a `## Versioning` section in the README
  stating what a major, minor and patch bump each mean for an implementor.

### Fixed

- The README documented `src/hive_spi/workflow/ports.cljc` and seven protocols
  (`IPlanCompiler`, `IPlanGraph`, `ITaskBoard`, `IHeadlessDispatcher`,
  `IWorkflowStore`, `IEffectHandler`, `IIntrospectable`) that no longer exist
  under those names. The workflow seam is `IWorkflowEngine` and
  `IWorkflowPersistence` in `hive-spi.workflow.engine`, plus `IDispatchStrategy`
  in `hive-spi.workflow.strategy`. The Ports section now lists every port
  family that actually ships, and the Layout tree matches the repository.
