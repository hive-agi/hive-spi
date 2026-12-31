# Writing a language tier

A **language tier** is a map that names the functions a tool calls to parse,
print, address, edit and check source in one language. The tool that calls
them is the **host**: an editor, an indexer, a refactoring command.

You need three namespaces:

| what | where |
|---|---|
| the contract, as malli schemas | `hive-shape.lang.schema` |
| a complete worked implementation | `hive-shape.lang.reference` |
| the laws your tier must satisfy | `hive-shape.lang.tck` |

Read the reference tier first. It is a whole tier for a language with two
constructs, under 400 lines including its prose, and it ships in the jar so
that you can `:require` it, run it, and copy its shape.

## 1. The descriptor

The map is validated by `hive-shape.lang.schema/LangTier`. Entry points are
**symbols, never vars**: a var loads the namespace behind it as soon as the
descriptor is read, and a host that only lists its tiers would load all of
them. The host resolves a symbol when it calls it.

```clojure
(def descriptor
  {:language   :mylang
   :extensions #{"ml"}                       ; no leading dot
   :comment    {:line "#" :block ["#|" "|#"]} ; :block is optional
   :render     {:file 'my.tier/render-file
                :node 'my.tier/render}
   :extent     'my.tier/extent
   :edit       {:replace-decl      'my.tier/replace-decl
                :replace-decl-with 'my.tier/replace-decl-with
                :insert-decl-after 'my.tier/insert-decl-after
                :delete-decl       'my.tier/delete-decl}   ; optional
   :verify     'my.tier/verify
   :validate   'my.tier/node?
   :formatter  nil                            ; or {:command "gofmt" :role :oracle}
   :parse      'my.tier/parse})               ; nilable, not omittable
```

`:formatter` and `:parse` may be nil, but the keys must be there. `:index`,
`:refs`, `:check`, `:pattern`, `:imports` and `:evidence` are optional: leave
one out and the host does not offer that operation, and the test kit skips its
laws. The map is closed, so any other key is refused.

## 2. The signatures

The same table is data in `hive-shape.lang.tck/contract-arities`, and the test
kit checks your tier against it.

| entry | call | answers |
|---|---|---|
| `:render :file` | `(f file)` | source string |
| `:render :node` | `(f node)` | source string |
| `:parse` | `(f source)` / `(f source opts)` | file value |
| `:extent` | `(f source start-line)` / `(f source start-line opts)` | `{:start-line n :end-line n}` |
| `:edit :replace-decl` | `(f source start-line new-text [opts])` | `{:ok true :source ... :deleted-text ...}` |
| `:edit :replace-decl-with` | `(f source start-line node)` | as above |
| `:edit :insert-decl-after` | `(f source start-line new-text [opts])` | `{:ok true :source ...}` |
| `:edit :delete-decl` | `(f source start-line [opts])` | as `:replace-decl` |
| `:verify` | `(f source)` | `{:ok source}` |
| `:validate` | `(f x)` | boolean |
| `:imports` | `(f source ops)` | `{:ok source}` |
| `:index` | `(f root opts)` | `IndexAnswer`, or `{:available? bool}` under `{:probe? true}` |
| `:refs` | `(f root id opts)` | `RefsAnswer` |
| `:check` | `(f root files opts)` | `CheckAnswer` |
| `:pattern` | `(f snippet opts)` | `PatternAnswer` |
| `:evidence :contract` | `(f decl)` / `(f decl opts)` | `Contract`, or nil |
| `:evidence :lower` | `(f decl)` / `(f decl opts)` | `Lowering` |

One convention holds for all of them: **a refusal is a map with `:error`**,
and a `:reason` beside it where there is more to say. Do not throw to say no. A host
planning an edit over many files collects refusals as values; an exception
would end the plan.

Lines are 1-based. Edit functions take source text and answer source text.
They never write a file; the host does.

`:parse` answers a map with `:decls`, the top-level declarations in order. The
entries are your own data, but a host finds a declaration by name through
these keys, spelled without a namespace:

- `:name` on the entry. An entry without a name, such as an import block,
  leaves it out.
- `:line`, the declaration's first line, on the entry or in its metadata.
- `:container`, for a member only: the class, type or receiver it belongs to.
  On the entry or in its metadata.

## 3. The laws

A descriptor that names `identity` at every entry has the right shape and
edits nothing. `hive-shape.lang.tck/conform` runs your tier and returns a
report. It asserts nothing and needs no test framework.

```clojure
(ns my.tier-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-shape.lang.tck :as tck]
            [my.tier :as tier]))

(def fixture
  {:source        "...source your :verify accepts..."
   :decl-line     12                         ; first line of a declaration in it
   :new-text      "...a replacement declaration..."
   :absent-import "a/path/the/source/does/not/declare"
   :root          "test/resources/mymodule"  ; a module :index can read
   :ref-id        "pkg/SomeName"})           ; an id :index answers for it

(deftest the-tier-conforms
  (let [report (tck/conform tier/descriptor fixture)]
    (is (:ok report) (str/join "\n" (tck/explain report)))
    (is (= [] (:skips report)))))
```

Keep the second assertion if your tier names every entry. Otherwise compare
`:skips` with the list you expect. For the `:evidence` laws add
`:provable-decl` and `:unprovable-decl`, two declarations as your `:parse`
answers them.

Every result names the rung it was measured at:

- **`:rung/descriptor`** reads the map only: it conforms, its symbols resolve,
  its arities match, it carries no vars. It needs no fixture.
- **`:rung/behaviour`** needs `:source` and `:decl-line`. Round trip, extent,
  edit, import and evidence laws, run in memory.
- **`:rung/module`** needs `:root`. Index, refs and check laws, which may call
  your language's own tools.

Know these laws before you write code, because they shape the design:

- **`:render/parse-round-trips`.** Rendering what `parse` produced returns the
  same source. Whatever your parser drops is deleted by the next rewrite.
  Comments are the usual loss.
- **`:edit/replacing-a-declaration-with-itself-is-identity`.** An edit that is
  not idempotent cannot be retried.
- **`:extent/refuses-a-line-outside-the-source`.** Refuse a line that is out of
  range, never clamp it. Clamping turns a caller's mistake into an edit at a
  line the caller never named.
- **`:refs/a-site-slice-is-exactly-the-name`.** `[col, end-col)` on a site's
  line is exactly the declaration's name, and `:end-col` is exclusive. An
  off-by-one here makes a rename corrupt every call site.
- **`:index/edge-sources-resolve-to-nodes`.** An edge may point at something
  outside the module. It may not start there. The module at `:root` needs at
  least one edge, or this law has nothing to check.
- **`:validate/refuses-a-value-that-is-not-a-node`.** A check that accepts
  everything checks nothing.

A law whose entry your tier omits, or whose fixture input is missing, is
**skipped** and listed in `:skips` with the reason. It does not count as a
pass, so read `:rungs` and `:skips` before you believe `:ok true`.

### The labels of an index

A node's `:label` says what kind of declaration it is. A host maps the word to
its own kinds and drops a row whose word it does not know, so the list is
closed and the spelling matters: `Function`, `Method`, `Struct`, `Interface`,
`Type`, `Class`, `Variable`, `Constant`, `Module`, `Other`.

Use the nearest word: a trait is an `Interface`, an enum or an alias is a
`Type`, a port or a macro you call is a `Function`. `Other` is for a
declaration that is none of these, such as an import. It is in the list
because the alternatives are worse: a wrong kind misleads the reader, and a
row left out hides that your parser saw something. A host does not index an
`Other` row as a definition, so an index that answers nothing else fails the
law.

### Laws of your own

```clojure
(tck/register-law!
 {:law/id      :mylang/exports-are-capitalised
  :law/rung    :rung/behaviour
  :law/inputs  #{:source}
  :law/summary "Exported declarations begin with a capital."
  :law/check   (fn [{:keys [fixture]}] ...)})   ; -> true | {:detail "..."}
```

An id that already exists is replaced, so you can sharpen a built-in law.

## 4. External tools

If your tier calls a formatter or a compiler, find it with
`hive-shape.lang.toolchain`. The first answer wins:

1. the host's config, at `[:formatters <tool> :binary]`;
2. the environment variable you name;
3. a search you register with `register-deriver!`;
4. the bare command name, left to `PATH`.

```clojure
(toolchain/register-deriver!
 :mylang-fmt
 (fn [] (toolchain/first-executable ["/opt/mylang/bin/mylang-fmt"])))

(toolchain/resolve-binary :mylang-fmt {:env "MYLANG_FMT" :default "mylang-fmt"})
;; => {:binary "..." :source :derived :executable? true}
```

The config is a port, `hive-shape.lang.toolchain.config`, and it is empty
unless a host installs one. In tests bind `config/*config*` to
`(config/in-memory)`, so that a run neither reads nor writes the settings of
the person running it.

## 5. Registering

```clojure
(require '[hive-shape.lang.registry :as registry])

(registry/register! descriptor)
(registry/tier-for-path "src/main.ml")   ; => descriptor
```

Registering the same tier twice is harmless. A different tier for a language
that has one is refused, unless you pass `{:replace? true}`.

A host built on [hive-addon](https://github.com/hive-agi/hive-addon) can mount
your library by itself. Ship a manifest at
`resources/META-INF/hive-addons/my-tier.edn`:

```clojure
{:addon/id           "my.tier"
 :addon/kind         :addon
 :addon/type         :native
 :addon/init-ns      "my.tier.init"
 :addon/init-fn      "addon-ctor"
 :addon/requires-capabilities #{:shape/lang-tiers}
 :addon/capabilities #{:shape/lang-tier :health-reporting}
 :addon/description  "The MyLang language tier"
 :addon/maturity     :experimental
 :addon/trust-class  :foss}
```

This library's own manifest offers `:shape/lang-tiers`, the registry, and
`:shape/lang-tier` says that your library fills it. A host that has both on
its classpath mounts the registry first. hive-addon is not a dependency of
this library: the host brings it. In the addon's
`initialize!`, register and report instead of throwing:

```clojure
(initialize! [_ _config]
  (try
    (registry/register! descriptor)
    {:success? true :errors [] :metadata {:language (:language descriptor)}}
    (catch clojure.lang.ExceptionInfo e
      {:success? false :errors [(ex-message e)] :metadata (ex-data e)})))
```

In `shutdown!`, unregister only the tier you registered.

## 6. What the library leaves to you and the host

- **Nothing registers itself.** Loading a tier library changes nothing until
  someone calls `register!`.
- **The registry stores symbols and answers symbols.** The caller resolves
  them.
- **A contested extension has a fixed answer.** When two tiers claim `"ml"`,
  the lowest language name wins, whatever the order of registration.
- **Your tier brings its own parser**: Clojure code, a subprocess, or a grammar
  library.
