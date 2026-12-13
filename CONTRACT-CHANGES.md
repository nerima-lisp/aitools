# Contract change list

## Foundation contracts

1. **Command declarations**: protocol application exposes
   `define-command`, `command-declaration`, and declaration registration
   functions. A declaration carries a string name, optional group, command
   builder, and schema. `define-command` takes the command name and an options
   list with `:group`, `:command-builder`, and `:schema`. The separate
   `register-command-declarations` function receives the constructed dependency
   value. The context-registration macro
   `define-context-command-registration` accepts an opaque per-context
   dependency constructor; changing its returned value from ports to boundary
   objects does not change the registration contract.
2. **Continuation convention**: functions that can produce an `ok`, `partial`,
   or `error` result accept the canonical `:on-ok`, `:on-partial`, and `:on-error`
   keyword continuations. Positional continuation arguments are rejected. Pure
   functions that return one value remain direct-return functions. The
   structural tests in `t/structure/cps-contract-*`
   enforce this convention.
3. **Test timeout**: the aitools test runner applies a 60-second default
   timeout to each registered cl-weave spec, including unit, integration, and
   e2e specs. External process calls retain explicit operation-specific
   timeouts.
4. **Operation deadlines**: external-process, HTTP, socket, `wait`, and
   `sys snapshot` operations have an overall deadline. Structure tests require
   timeout arguments on network calls and reject `process-kit:run` calls
   without `:timeout`. Detached background spawning is not represented by that
   API and remains the documented exception.
5. **Test support API**: common workspace, CLI, file/byte, tool discovery,
   and envelope matcher helpers are exported from `aitools.test.support`.
6. **Envelope/schema v2**: response envelopes use `schema_version: 2`; the
   shared matcher rejects version 1 and a missing version. There is no v1
   compatibility path. Success and error constructors accept optional
   `meta`, and either envelope may carry `recovered` after its payload.

## Hash and archive contracts

7. **Hash and archive APIs**: For `info --digest`, the inspect application
   calls the inspect domain's `info-digest-hex`, which uses
   `cl-crypto-kit:digest-hex` for MD5 and SHA-1. The kernel retains `sha256-hex`
   and `content-hash` for shared content hashes. Call
   crypto-kit and deflate-kit directly when their inputs and outputs match the
   aitools contract; keep thin adapters for byte ranges, output limits,
   trailing padding, error mapping, octet-vector results, and UTF-8 member
   names. Keep safe archive member-name selection as aitools policy.

## v0.4.0 downstream contracts

- **Application boundaries**: application code may use `cl-boundary-kit`
  boundary objects and fakes directly. Context-owned ports structures, such as
  `env-ports`, are migration targets and are removed as contexts adopt the
  boundary objects.
- **Definition macros**: use a definition macro when the same definition
  skeleton appears in three or more places.
- **Coverage exclusions**: key each exclusion by kind, package, and symbol, and
  give it a reason. Structure tests fail when an exclusion no longer matches a
  current item.
- **Context-scoped tests**: select one context with
  `AITOOLS_TEST_CONTEXT=<ctx>` and the `aitools/test/<ctx>` system. For example,
  `AITOOLS_TEST_CONTEXT=env` selects `aitools/test/env`. Without the selector,
  the runner loads every context test system and the shared system. A file in a
  selected test system that registers specs must execute at least one, unless
  all its specs are skipped for allowed reasons.
- **Command registration order**: the feature presentation systems' order in
  `aitools/cli` dependencies determines registration order. An integration
  test checks that each declared feature context has one registration in that
  order.
- **Generated outputs**: regenerate the shared outputs with
  `docs/tools/generate-reference.lisp` to avoid parallel edits to generated files:
  `data/domain/protocol/correspondence-table-data.lisp`,
  the generated table in `docs/src/guide/agents.md`, and
  `docs/src/reference/commands/index.md`.

## Similarity coverage exclusions

The similarity coverage baseline excludes only the fixed candidate cap and
SB-COVER lambda-list default gaps. The `similarity flow defaults` test calls
each flow without its defaulted options and checks the scan result.

| Function | Candidate cap expressions | Default expressions |
|---|---:|---:|
| `SIMILAR-PAIRS/K` | 1 | 7 |
| `SIMILAR-PHRASES/K` | 0 | 2 |
| `SIMILAR-POOL-EVAL/K` | 22 | 3 |
| `%RANKINGS` | 4 | 0 |

The candidate cap is fixed at 10,000,000 and cannot be lowered by a test.
SB-COVER reports the omitted lambda-list defaults as uncovered even when the
flow test calls the function without those options. Each baseline exclusion
requires its measured count to match the sum in the table.

## Verification obligations for v0.4.0 downstream contracts

- Add an e2e or integration expectation for each v0.4.0 downstream contract
  above before the v0.4.0 release.
- Tests must reject schema version 1 and envelopes missing `schema_version`.

## Structured document commands

- The inspect and edit contexts each declare one `doc` command for each of
  `get`, `select`, `diff`, `set`, `delete`, `merge`, `patch`, and `fmt`.
- The application flow resolves a document's format from `--format` first,
  then from the path extension. `diff` resolves each path independently unless
  `--format` overrides both. Missing or unsupported extensions fail with
  `argument.invalid`; content sniffing is not used.
- Format codecs convert documents to and from the shared JSON value model.
  Read and edit operations use that shared model; YAML/TOML comment warnings,
  TOML ordering, and JSON-only `fmt` options remain at their format-specific
  boundaries. JSON-only options fail with `argument.invalid` for YAML or TOML.

## Shared per-context gates

- Runtime directory scans discover structure allowance files under
  `t/integration/structure-context-allowances/` and budget files under
  `t/integration/structure-budget-baselines/`. ASDF still needs each existing
  file listed in the corresponding data module in `aitools-test-system.lisp` so
  filtered source trees retain it. A
  context with no entries needs no empty file; every present file must name its
  context and provide the data list expected by its loader.
- A new context's presentation system must be added to the `aitools/cli`
  dependency list in `aitools.asd`. Its position sets command registration
  order.
- A new feature context must also be added to the `aitools` system's
  `:depends-on` list in `aitools.asd`, and to the expected context list in
  `t/integration/context-registration-test.lisp`.
- When `run-tests.lisp` runs with `AITOOLS_COVERAGE`, the coverage runner
  refreshes SB-COVER, SBCL's coverage collector, after each ASDF source file
  load. Top-level forms evaluated during loading count as covered because their
  marks are collected before garbage collection can reclaim their code objects.
- After rebasing onto earlier parallel work, record aggregate coverage in
  `coverage-baseline.lisp` and per-context coverage in `coverage-baselines/`
  from a successful Linux `check` job on the rebased revision.
- When deleting covered code requires a baseline adjustment, update affected
  context and aggregate measurements from Linux CI. Record the before-and-after
  counts in the commit message. Do not lower a baseline to compensate for
  missing coverage.
