---
name: aitools
description: Use when aitools is installed and a task reads, searches, edits, or transforms files, queries structured documents, inspects the host, makes HTTP or DNS requests, or runs programs.
metadata:
  version: 0.5.2
---

# aitools

Built-in commands cover files, text, structured documents, Markdown, Org, host inspection, HTTP, and DNS; `run`
starts any other installed program. Every call prints one JSON object. Run `aitools schema` for the command list
and `aitools schema <command words>` (for example `schema doc get`) for one command's arguments, output fields,
error codes, and rules. When this file and the schema differ, the schema is right. A generated
[command reference](https://nerima-lisp.github.io/aitools/reference/commands/) has the same data.

## Results and exit codes

Success goes to standard output and errors to standard error, each as
`{"schema_version":2,"status":"ok"|"partial"|"error","command":...}`. Branch on the exit code first, then on
`error.code`.

- 0: `status:"ok"`. `run` also exits 0 after the child starts, even when the child failed or timed out. Read the
  child's `exit_code`, `signal`, and `timed_out`, and check `truncated` and `capture_capped` before treating its
  output as complete.
- 3: `status:"partial"`. The result was cut at a limit (`--max-lines`, `--limit`, `--max-bytes`, `--grep-limit`) or
  part of the requested state could not be observed. Missing observations are not empty state. Read the limit
  fields, section statuses, and `diagnostics`, and follow `next_commands` instead of raising limits. Writes never
  exit 3. A partial `run` has already executed: do not rerun a side-effecting program to recover output.
- 2: the file is not in the state the call assumed: `selection.no-match`, `selection.ambiguous`,
  `selection.count-mismatch`, or `refusal.target-changed` (hash guard, `tx commit`, `tx rebase`, `undo`). Re-read,
  then retry with a fresh selection, hash, or count.
- 1: every other code, including `argument.invalid`, `refusal.redacted-input`, `refusal.outside-workspace`,
  `input.*`, and `environment.*`.

An error carries `error.code`, `error.message`, and non-empty `error.repairs`, plus `candidates`, `diagnostics`, or
`conflicts` where relevant. `repairs[].command` is a possible next call, not authorization: check intent,
permissions, and the state the failed call left before running it, especially a repair that bypasses a stale-read
check. A repair that names only a command (`aitools read`) needs `aitools schema <command>` to complete.

A write returns `changes[]` (`path`, `action`, `hash_before`, `hash_after`, `diff`) and then `op_id`, or `tx` and
`tx_op` under `--tx`, or `dry_run:true` under `--dry-run`. `hash` from `read`, `info`, and `md headings` is what
`--expect-hash` compares.

## Guards and undo

- Prefer `--old` for a single edit. It needs no hash, and zero or several matches fail with `candidates`. It
  matches exactly first, then line by line ignoring leading and trailing whitespace (`strategy:"whitespace"`),
  re-indenting `--new`. An ambiguous exact match never falls back.
- `--range` and `--symbol` need `--expect-hash` from the read the selection came from. After your own write, use
  that write's `hash_after`; an older hash fails with `refusal.target-changed`.
- `--match` and `replace` need `--expect-count`. Run with `--dry-run` first: it writes nothing and reports the
  count as `expect_count`.
- A bare `--expect-hash HASH` guards only the first target. Give every other file a `PATH=HASH` guard
  (`move-lines --to`, an overwrite destination). Overwriting needs `--overwrite` plus the destination's hash.
- `rm --recursive` needs the count from a `--dry-run` as `--expect-count`. It refuses workspace, home, and
  filesystem roots and version-control or state metadata. A dry run does not reserve the tree, so stop other
  writers before the real run.
- `md headings` numbers sections; `md replace SECTION` swaps a whole section from `--stdin` with `--expect-hash`.
  Include the heading in the input to keep it.
- Every journaled write is an op. `undo OP_ID` reverts exactly that op and exits 2 if a later change touched its
  paths; `diff --op OP_ID` shows it in full. `mktemp` files and `run` side effects are not journaled.
- Several files that must change together go in a tx (`tx begin`, writes with `--tx`, `tx diff`, `tx commit`) or
  one `batch --stdin --atomic`, whose input is a JSON array of argv arrays without the leading `aitools`. Batch
  elements may not read `--stdin` or carry `--tx`. A failure before commit leaves the tree unchanged, and the one
  `op_id` undoes the whole batch. On a commit conflict (exit 2) inspect the state first: `tx rebase` fits drift in
  files you wrote, a re-read with `--tx` fits a stale read, and neither permits overwriting a conflict. Commit or
  abort every tx you begin.

## Workspace and safety

- `--root DIR` sets the workspace (write boundary, ignore rules); without it aitools uses the enclosing git root,
  then the working directory. Pass it when the working directory is outside the intended workspace. Relative paths
  still resolve from the working directory.
- Built-in writes outside the workspace, through a symlink out of it, into `.git/`, or into the state directory
  fail with `refusal.outside-workspace`. The one extra writable area is the path `aitools mktemp` returns. Reads may
  leave the workspace.
- Secret-like strings in any envelope become `[REDACTED_SECRET]` and the envelope gains `redactions`. A built-in
  write whose input contains that mask fails with `refusal.redacted-input`; do not paste masked output back. Edit
  around the secret with `--old` on neighboring text, or `copy` the file.
- Standard input is read only with `--stdin`. Pass `--stdin-data` or `--content` for self-contained calls; inline
  data lands in shell history.
- `run` and `bg start` take argv after `--` with no shell. Use `run -- sh -c '...'` only when shell syntax is
  needed, with a trusted script. `run` has no terminal, so interactive programs hang or fail. Give it a `--timeout`
  sized to the job.
- External programs keep full filesystem and network access. `--root` is not a sandbox, and their writes bypass
  guards, transactions, and undo. Never use one to get around a refused write or call its changes undoable. Use
  `run -- git|jj|gh ...` for version control (there are no built-in commands for it) and get authorization before
  a write. `--stdout-to` saves unmasked bytes to a new file.
- After `refusal.outside-workspace` or `refusal.redacted-input`, change the target or input. Stop on `internal.unexpected` or a `recovered` entry reporting a discarded operation,
  report the envelope, and check the files with `read` and `history`. `environment.busy` means another writer holds
  the workspace lock; retry with a longer `--lock-timeout`.

## Choosing a command

| Job | Command |
|---|---|
| read, head, tail, a symbol or range | `read` |
| grep, rg | `search` (`--output files`, `count`, `matches`) |
| ls, find, tree, du | `find`; `overview` for workspace layout |
| similar sentences, paragraphs, or sections | `similar pairs` |
| shared phrases | `similar phrases` |
| pool and evaluate similarity measures | `similar pool`, `similar eval` |
| definitions and references | `code outline`, `code defs`, `code refs` |
| diff, cmp | `diff`; `doc diff` for structured documents |
| one-off text change | `edit --old ... --new ...` |
| every occurrence | `replace PATTERN REPLACEMENT PATH... --expect-count N` |
| sort, uniq, tr, fold, line endings | `transform --op OP` |
| awk, cut, sort, uniq -c on columns | `table read`, `table agg` |
| jq on JSON, YAML, TOML | `doc get`, `select`, `set`, `delete`, `merge`, `patch`, `fmt` |
| Markdown or Org files | `md headings`, `read`, `replace`; the `org` commands |
| tar, zip, gzip | `archive list`, `read`, `extract`, `create` |
| cp, mv, rm, mkdir, chmod, ln, touch, mktemp, iconv | `copy`, `move`, `rm`, `mkdir`, `chmod`, `link`, `touch`, `mktemp`, `transcode` |
| patch, git apply | `apply --stdin` |
| uname, env, which, ps, lsof, top, date | `sys`, `time` (`sys tools` executes the programs it finds) |
| base64, xxd, bc, uuidgen, openssl rand | `util` |
| curl, dig | `net get`, `net head`, `net resolve` (no auth headers; A and AAAA only) |
| any other program, pipelines | `run -- PROGRAM ARG...`; `bg start`, `wait`, `bg logs` for long-lived processes |

## Patterns

Read, edit with a guard, then check. `$HASH` is the hash from the read of that same target, not a literal:

```sh
aitools code outline src/app.lisp
aitools read src/app.lisp --symbol build-app
aitools edit src/app.lisp --symbol build-app --new '(defun build-app () (make-app))' --expect-hash "$HASH" --dry-run
aitools edit src/app.lisp --symbol build-app --new '(defun build-app () (make-app))' --expect-hash "$HASH"
aitools check src/app.lisp
```

Count, then replace with the count as the guard:

```sh
aitools search 'old-name' src --word --output count
aitools replace 'old-name' 'new-name' src --word --dry-run
aitools replace 'old-name' 'new-name' src --word --expect-count 12
```

Several files as one op. Use the `tx` value that `tx begin` returned:

```sh
aitools tx begin --name rename-helper
aitools edit src/a.lisp --old 'old-helper' --new 'new-helper' --tx "$TX"
aitools edit src/b.lisp --old 'old-helper' --new 'new-helper' --tx "$TX"
aitools tx diff "$TX"
aitools tx commit "$TX"
aitools undo "$OP_ID" --dry-run
```

`$OP_ID` is the `op_id` that `tx commit` returned.

Build, then serve in the background:

```sh
aitools run --timeout 900s --grep 'error' -- make
aitools bg start --name web -- python3 -m http.server 8080
aitools wait --port 8080 --timeout 30s
aitools bg stop bg-1
```
