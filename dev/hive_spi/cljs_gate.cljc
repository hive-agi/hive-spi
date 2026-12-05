(ns hive-spi.cljs-gate
  "Cold ClojureScript compile gate: requires EVERY .cljc namespace in src/, so
   the compiler analyses all of them and any warning fails the gate.

   scripts/cljs-check.sh compiles THIS namespace cold, with a fresh
   compiler AOT cache and an empty output directory, and classifies every
   warning. A namespace the compiler does not recompile prints no warning, so
   a warm run proves nothing.

   Add a namespace here when you add a .cljc under src/. test/cljs_gate_test.clj
   fails when this list and src/ disagree, so one cannot drift from the other."
  (:require
   [hive-spi.addon.headless]
   [hive-spi.addon.headless-caps]
   [hive-spi.artifact.record]
   [hive-spi.await.catalog]
   [hive-spi.await.defprotocol-once]
   [hive-spi.await.ports]
   [hive-spi.await.spec]
   [hive-spi.cider.ports]
   [hive-spi.crypto.hash]
   [hive-spi.crypto.ports]
   [hive-spi.diag.ports]
   [hive-spi.diag.schema]
   [hive-spi.editor.ports]
   [hive-spi.editor.services]
   [hive-spi.embeddings.ports]
   [hive-spi.guard.decision]
   [hive-spi.guard.event]
   [hive-spi.guard.ports]
   [hive-spi.guard.rule]
   [hive-spi.ingest.model]
   [hive-spi.ingest.ports]
   [hive-spi.kanban]
   [hive-spi.kanban.registry]
   [hive-spi.kanban.stub]
   [hive-spi.lifecycle.ports]
   [hive-spi.log.console]
   [hive-spi.log.ports]
   [hive-spi.memory.ids]
   [hive-spi.native.conformance]
   [hive-spi.native.ports]
   [hive-spi.native.registry]
   [hive-spi.native.schema]
   [hive-spi.notify]
   [hive-spi.projection.ports]
   [hive-spi.provider]
   [hive-spi.resolve]
   [hive-spi.schema.capability]
   [hive-spi.schema.derive]
   [hive-spi.schema.gen]
   [hive-spi.schema.help]
   [hive-spi.schema.registry]
   [hive-spi.schema.typed]
   [hive-spi.schema.typed-contract]
   [hive-spi.slot]
   [hive-spi.time.clock-portable]
   [hive-spi.time.ports]
   [hive-spi.vector.host-services]
   [hive-spi.vector.memory]
   [hive-spi.vector.ports]
   [hive-spi.vessel]
   [hive-spi.wire.edn]
   [hive-spi.workflow.engine]
   [hive-spi.workflow.events]
   [hive-spi.workflow.strategy]
   [hive-spi.working-memory.entry]
   [hive-spi.working-memory.lifecycle]
   [hive-spi.working-memory.ports]))
