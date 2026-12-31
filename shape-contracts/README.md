# hive-shape-contracts

The contract between a code tool and a programming language.

A tool that edits or indexes source code needs the same few things from every
language: parse this text, print it back, find the lines of this declaration,
replace it, check that the result is still valid. A **language tier** is a
plain Clojure map that names the functions doing this for one language. A tool
written against the map works with any language that has a tier, and a tier
works with any tool that reads the map.

This library holds the contract, not the languages:

| Namespace | What it gives you |
|---|---|
| `hive-shape.lang.schema` | what a tier is, and what its functions answer, as [malli](https://github.com/metosin/malli) schemas |
| `hive-shape.lang.tck` | the test kit: runs your tier against the laws its answers must satisfy |
| `hive-shape.lang.reference` | a complete tier for a tiny language, to read and copy |
| `hive-shape.lang.registry` | where tiers are registered and looked up by language or file extension |
| `hive-shape.lang.toolchain` | finds a language's external program (a formatter, a compiler) |
| `hive-shape.lang.unify` | patterns with holes over a tier's parsed data, for structural rewrites |
| `hive-shape.lang.evidence` | optional: which declarations are simple enough to hand to a prover |

It depends on Clojure and malli only.

## Install

```clojure
io.github.hive-agi/hive-shape-contracts {:mvn/version "0.1.0"}
```

## Try it

The reference tier passes the test kit:

```clojure
(require '[hive-shape.lang.reference :as reference]
         '[hive-shape.lang.registry :as registry]
         '[hive-shape.lang.tck :as tck])

(run! println (tck/explain (tck/conform reference/descriptor reference/fixture)))
;; tier :reference: conforms
;; ...

(registry/register! reference/descriptor)
(:language (registry/tier-for-path "notes/hello.ref"))
;; => :reference
```

## Write a tier

Read [the guide](resources/hive_shape/writing-a-tier.md). In short:

1. Copy the shape of `hive-shape.lang.reference`.
2. Write a descriptor that names your functions as symbols.
3. Run `tck/conform` with a sample of your language, and fix what it reports.
4. Read what it skipped: a skipped law is not a passed one.

## Tests and your machine

`toolchain` asks a config port before the environment and `PATH`. The port is
empty by default and never touches a file. In your tests, bind your own:

```clojure
(require '[hive-shape.lang.toolchain :as toolchain]
         '[hive-shape.lang.toolchain.config :as config])

(binding [config/*config* (config/in-memory
                           {:formatters {:gofmt {:binary "/opt/go/bin/gofmt"}}})]
  (toolchain/resolve-binary :gofmt))
;; => {:binary "/opt/go/bin/gofmt", :source :config, :executable? ...}
```

## Status

This is a 0.x library: a minor version may change a schema or add a law, and a
new law can fail a tier that passed before. The descriptor, the edit functions
and their laws are the settled part. `:evidence`, with the namespaces under
`hive-shape.lang.evidence`, is experimental. It says that a declaration is
*eligible* for a proof, never that anything has been proven.

## Develop

This is a module of [hive-spi](https://github.com/hive-agi/hive-spi) with its
own version and release. From this directory:

```
clojure -M:test
```

A change to `VERSION` on `main` publishes that version.

## License

MIT, see [LICENSE](LICENSE).
