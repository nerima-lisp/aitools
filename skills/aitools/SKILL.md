---
name: aitools
description: Use when aitools is installed and a task reads, searches, edits, or transforms files, queries structured documents, inspects the host, makes HTTP or DNS requests, or runs programs.
metadata:
  version: 0.6.0
---

# aitools

`aitools` reads and changes files, queries documents, inspects the host, and runs programs. Use `aitools schema COMMAND` for arguments, fields, errors, and rules. Most commands return one JSON envelope. Execution of `jobs run` passes the child's streams and exit status through.

## Results

Read the exit code first, then `error.code`:

- 0: success. A successful `run` means the child started, not that it succeeded: inspect `exit_code`, `signal`, `timed_out`, `truncated`, and `capture_capped`.
- 3: partial. Check `truncated`, `skipped`, `omitted`, `sections`, and `next_commands`. Missing observations are not empty state. A partial `run` already executed; do not repeat side effects.
- 2: selection or state changed, including `selection.no-match`, `selection.ambiguous`, `selection.count-mismatch`, and `refusal.target-changed`. Re-read before retrying with a fresh selection, count, or hash.
- 1: other failures, including invalid arguments, input and environment errors, and refusals.

Errors include `error.message` and `error.repairs`, sometimes with candidates or conflicts. Check intent, permissions, and state before running a suggested command.

Writes return `changes[]` and `op_id`; a transaction returns `tx` and `tx_op`, while a dry run returns `dry_run`. `--no-diff` suppresses diff output; `--max-diff-lines` limits it. Use `diff --op OP_ID` for the recorded change.

## Guards, workspace, and recovery

`--root DIR` selects the workspace; paths still resolve from the current directory. Built-in writes refuse paths outside the workspace, symlink escapes, version-control metadata, and the state directory. `mktemp` provides an additional writable area. External programs bypass `--root`, guards, transactions, and undo. Never use them to bypass a refused write; obtain approval before VCS writes.

Secret-like output is masked. A built-in write refuses input containing the redaction mask; do not paste masked output back. Edit neighboring text or copy the file. Stop and investigate `internal.unexpected` or a `recovered` entry reporting a discarded operation. `environment.busy` indicates a held lock; retry with an appropriate `--lock-timeout`.

Use `edit --old` for a unique text replacement. Exact matching takes precedence; otherwise a unique whitespace-insensitive match reindents the replacement. Ambiguity fails. `--range` and `--symbol` require `--expect-hash` from the selected file's read. `md read`, `mktemp` files, and `info --fields hash` also return hashes for their targets; after a write use its `hash_after`. A bare hash guards only the first target: guard additional targets with `PATH=HASH`. Overwriting requires `--overwrite` and the destination hash.

`replace` and `--match` require `--expect-count`; use `--dry-run` to obtain it. Recursive `rm` requires a dry-run count and refuses protected roots. A dry run does not reserve the tree. For `md replace PATH SECTION`, SECTION is the `md headings` ordinal. Supply the whole section with `--stdin` and its hash with `--expect-hash`; include the heading if it must remain.

Every journaled write is an operation. `undo OP_ID` reverts it, unless later changes touched its paths. `mktemp` and external program side effects are not journaled. Group related writes in a transaction or atomic batch; inspect conflicts before rebasing or retrying, and commit or abort each transaction. Atomic batch input is a JSON array of argument arrays without `aitools`; elements cannot use `--stdin` or `--tx`.

`write` creates files; overwriting requires an explicit flag and hash. `insert` inserts text under its guards. `signal` targets same-UID processes: PID selection requires an expected command or start identity, while pattern selection requires an expected count. Use `org` for headings, properties, planning, queries, and agenda; inspect one command with `schema org property set`.

## Patterns

Read a bounded set of paths and request only the hash when that is all the next call needs:

```sh
aitools find '*' packages --depth 1 --output paths
aitools info README.org --fields hash
aitools schema read
aitools read README.org --range 1:40
aitools search 'pattern' packages --output files
```

Read, edit, and verify. `$HASH` is the hash from the same target's read:

```sh
aitools code outline src/app.lisp
aitools read src/app.lisp --symbol build-app
aitools edit src/app.lisp --symbol build-app --new '(defun build-app () (make-app))' --expect-hash "$HASH" --dry-run
aitools edit src/app.lisp --symbol build-app --new '(defun build-app () (make-app))' --expect-hash "$HASH" --no-diff
aitools check src/app.lisp
```

Count before replacing, and group related writes under the returned `$TX`:

```sh
aitools replace 'old-name' 'new-name' src --word --dry-run
aitools replace 'old-name' 'new-name' src --word --expect-count 12
aitools tx begin --name rename-helper
aitools edit src/a.lisp --old 'old-helper' --new 'new-helper' --tx "$TX"
aitools edit src/b.lisp --old 'old-helper' --new 'new-helper' --tx "$TX"
aitools tx diff "$TX"
aitools tx commit "$TX"
aitools undo "$OP_ID" --dry-run
```

For self-contained input use `--stdin-data` or `--content`. Inline data appears in shell history. Use `jobs run` for direct execution with CPU allocation and unmasked streams. Use `run` for captured JSON and inspect its child result. Both take arguments after `--`. Use a trusted `sh -c` for shell syntax.

```sh
aitools batch --stdin-data '[["read","README.org"]]'
aitools run --timeout 900s --grep 'error' --matches-only -- make
aitools jobs run --max-cpu 3 -- make
aitools jobs start --name web -- python3 -u -m http.server 8080
# Substitute the id returned by jobs start.
aitools jobs wait job-1 --pattern 'Serving HTTP' --timeout 30s
aitools jobs cancel job-1
```

Use `jobs status` for host CPU availability and `jobs show ID` for one job. A job continues independently of a timed-out wait. Stored background logs and `run --stdout-to` may contain unmasked secrets. Use `--max-cpu` for memory-intensive work because the scheduler reserves CPU slots only.

Use `find` and `overview` for paths, `code` for definitions, `doc` for structured data, `md` and `org` for documents, `archive` for archives, and `net` for HTTP or DNS.
