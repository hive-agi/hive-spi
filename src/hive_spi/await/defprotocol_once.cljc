(ns hive-spi.await.defprotocol-once
  "The defprotocol-once macro, in its OWN namespace.

   A .cljc that defines a macro and calls it must reach the macro through a
   macro namespace: otherwise the ClojureScript analyzer reads the call as an
   ordinary fn call on an alias, declares no var, and warns on every protocol
   var and method the expansion mints. Self-requiring the calling file does not
   work (the compiler reports a circular dependency), and a `:require-macros`
   clause does not either (Clojure 1.12's own
   `clojure.core.specs.alpha/ns-form` has no such clause, so the load fails on
   the JVM). A separate namespace, required `:include-macros true`, works in
   both dialects.

   `.cljc` rather than `.clj`, because ClojureScript can only resolve a cljs
   or cljc source. Only the macro is Clojure, so it sits under `#?(:clj ...)`
   and the ClojureScript side of this namespace is empty — it is analysed and
   declares nothing that could warn.")

;; SPDX-License-Identifier: MIT
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

#?(:clj
   (defmacro defprotocol-once
     "defprotocol whose HOSTED expansion is deferred to runtime via eval.

      `defprotocol` expands to `gen-interface`, a compile-time side effect: a
      namespace reload re-runs the expansion and mints a FRESH interface class
      even though the runtime guard skips the body, so a source an addon
      reifies after the reload is compiled against that fresh class and fails
      `satisfies?` against the protocol var (which the guard kept on the
      original interface). Deferring the expansion keeps both the var and its
      interface class stable across reloads. ClojureScript has no such class
      identity and gets a plain defprotocol."
     [name & opts+sigs]
     (if (:ns &env)
       ;; A bare `defprotocol` head in list* position, not a syntax-quote: the
       ;; analyzer binds a macro call to the macro namespace it was expanded
       ;; from, so the head resolves to cljs.core and every var and method it
       ;; mints is declared rather than warned about.
       (list* 'defprotocol name opts+sigs)
       `(eval '~(list* 'defprotocol name opts+sigs)))))
