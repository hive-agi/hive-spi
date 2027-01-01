# OKF GuardRule profile (v1, targets OKF v0.2)

This profile stores hive guard rules as an
[Open Knowledge Format](https://github.com/GoogleCloudPlatform/open-knowledge-format) v0.2 bundle
(Apache-2.0 spec). One concept document holds one `hive-spi.guard.rule/GuardRule`.

Executable form: `hive-spi.guard.okf` (malli schemas `OkfGuardDoc`, `Frontmatter`, `GuardBlock`,
`Verified`, `Source`, plus the pure functions `rule->okf-doc` and `okf-doc->rule`). This page is
the prose companion. Where the two disagree, the namespace wins.

## Bundle layout

```
rules/                         bundle root
  index.md                     frontmatter: okf_version: "0.2"
  log.md                       rule changes, newest first (OKF section 9)
  guard/
    index.md
    no-ai-attribution.md       type: GuardRule, rule :guard/no-ai-attribution
    orphan-background-no-timeout.md
```

- Each `.md` file holds one rule. The path comes from the rule id: `:guard/no-x` is stored at
  `guard/no-x.md` (`rule-concept-path`), so its OKF concept id is `guard/no-x`.
- The bundle-root `index.md` declares `okf_version: "0.2"` (`index-frontmatter`). Other `index.md`
  files carry no frontmatter. Each entry is `* [title](/path.md) - description` (`index-entry`).
- `log.md` records rule changes as `## YYYY-MM-DD` sections. Each entry is a line like
  `* **Creation**: [guard/no-x](/guard/no-x.md) ...`; use `**Update**` or `**Deprecation**` for
  other changes.

## A concept document

```markdown
---
type: GuardRule
title: guard/orphan-background-no-timeout
description: this shell call backgrounds a child that no `timeout` wraps.
tags: [guard-rule, shell]
status: stable
guard:
  id: guard/orphan-background-no-timeout
  phases: [pre-tool]
  verdict: deny
  requires_preds: [pred/shell-unbounded-background]
  harnesses: [claude-code, hive-agent]
verified:
  - by: process:guard-examples
    at: 2026-10-15T00:00:00Z
    examples: { fires: 5, passes: 6, failures: 0 }
sources:
  - id: 20260101000000-0000000c
    resource: hive-memory:20260101000000-0000000c
---

A backgrounded shell child must be bounded by `timeout`. ...

# Guard rule

```guard-rule
{:rule/id :guard/orphan-background-no-timeout,
 :rule/phases #{:pre-tool},
 ...}
```
```

### Frontmatter

| Key           | Status      | Meaning |
|---------------|-------------|---------|
| `type`        | required    | Always `GuardRule`. |
| `title`       | recommended | Display name. Defaults to the rule id. |
| `description` | recommended | One sentence. Defaults to the first sentence of `:rule/reason`. |
| `tags`        | recommended | Defaults to `[guard-rule]`. |
| `status`      | recommended | `draft`, `stable` or `deprecated`; absent means `stable`. A loader MAY skip `deprecated` rules. |
| `guard`       | required by this profile | A derived index over the body rule (below). |
| `verified`    | optional    | OKF verification events. A run of the `:rule/examples` oracle records `examples: {fires, passes, failures}` alongside `by`/`at`. A bare mapping is a one-element list. |
| `sources`     | optional    | Where the rule comes from. Each `:rule/citations` memory id becomes `{id: <mid>, resource: "hive-memory:<mid>"}`; other origins (ADRs, URLs) are added after these. |

Every other OKF key (`generated`, `stale_after`, `resource`, producer extensions) is allowed and
preserved, and no reader rejects a document because of one.

### The `guard` block

| Key              | Value |
|------------------|-------|
| `id`             | The rule id without its colon (`guard/no-x`). |
| `phases`         | Sorted phase names (`pre-tool`, `post-tool`, `session-start`, `subagent-start`, `prompt-submit`, `stop`). |
| `verdict`        | `allow`, `warn`, `ask` or `deny`. |
| `requires_preds` | Sorted engine predicates that `:rule/match` names (`pred/x`), or `[]`. A rule source reports the rule as dropped, and does not load it, when the running engine lacks one of these. |
| `harnesses`      | Optional. Absent means every harness. |
| `projects`       | Optional. Project ids the rule is scoped to; absent means every project. |
| `agent_kinds`    | Optional. Agent kinds the rule is scoped to; absent means every kind. |
| `enabled`        | Written only when it is `false`. |

The block is derived from the body rule and exists only so tools can filter rules without reading
EDN. `okf-doc->rule` refuses a document whose block disagrees with its rule
(`:okf/guard-mismatch`). If the two could drift, an index would show one rule while the engine
enforced another.

### Body

The body has free markdown prose (the human definition of the rule) followed by exactly one fenced
code block with the info string `guard-rule`. That block holds one GuardRule map in EDN. Hive memory
entries use the same fence, so a block can move between memory and a bundle without edits. Each
concept holds one rule: a second `guard-rule` fence, a second form in the fence or a vector of
rules is refused (`:okf/multiple-rules`). Comments in the fence are allowed.

Writers produce the canonical form (`canonical-rule`). Keys follow the order id, phases,
harnesses, projects, agent-kinds, match, verdict, enabled?, examples, reason, citations, and any
others come after, sorted. Keys equal to the `default-rule` defaults are omitted, and the match
spec is key-sorted.
Equal rules therefore render byte-identical files, and a diff appears only when a rule actually
changes. `:rule/examples` stays in the EDN, where the engine's oracle reads it. `verified` records
the results.

## Reading contract (`okf-doc->rule`)

- Frontmatter keys may be strings or keywords, whichever the YAML codec produced.
- A concept whose `type` is not `GuardRule` is not an error for the bundle: the caller skips it
  (`guard-rule-concept?`). Asked to read one anyway, `okf-doc->rule` throws
  `:okf/not-a-guard-rule`.
- Failures are reported loudly, by `:error`: `:okf/invalid-doc`, `:okf/missing-rule`,
  `:okf/multiple-rules`, `:okf/guard-mismatch`, `:guard/invalid-rule`. A bundle loader logs these
  and drops the rule, so a malformed rule never loads.

## Guarantees (tested in `hive-spi.guard.okf-test`)

- Round trip: for every GuardRule generated from the schema,
  `(okf-doc->rule (rule->okf-doc rule prose))` equals `(guard-rule rule)`. This also holds with
  string-keyed frontmatter.
- Idempotence: running a rule doc → rule → doc gives back the identical document.
- Golden documents for real rule shapes: a textual deny, an `input-kv-re` predicate warn, an
  effect-predicate deny with harnesses and examples, and a disabled phase-wide reminder.

YAML and file I/O are out of scope for this namespace. A rule source, validator or
exporter renders this data to files and reads it back.
