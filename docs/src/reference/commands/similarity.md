# The similarity context

[Command index](index.md#command-index).

### `similar pairs` {#similar-pairs}

Find similar text in files.

| Argument | Type | Default | Description |
|---|---|---|---|
| `path` (positional) | string, repeatable |  | Files and directories to scan. |
| `--unit` | enum: `sentence`, `paragraph`, `section` | `sentence` | Text unit. |
| `--measure` | enum: `content`, `trigram`, `char5`, `bm25` | `content` | Similarity measure. |
| `--min` | number | `0.5` | Minimum score from 0 to 1 inclusive. |
| `--limit` | integer | `40` | Maximum pairs. |
| `--min-words` | integer | `6` | Minimum words in a unit. |
| `--scope` | enum: `across`, `within`, `all` | `across` | File scope. |
| `--glob` | string, repeatable |  | Filter paths. |
| `--lang` | string |  | Filter languages. |
| `--no-ignore` | flag |  | Include ignored files. |
| `--skip-larger-than` | size |  | Skip large files. |
| `--newer` | string |  | Filter by modification time. |
| `--tx` | string |  | Read staged changes. |

| Output field | Description |
|---|---|
| `pairs` | Matching pairs. |
| `units` | Units searched. |
| `files_scanned` | Files scanned. |
| `skipped` | Skipped files. |
| `truncated` | Whether results were limited. |

Errors: `argument.invalid`, `input.not-found`, `refusal.too-large`.

### `similar phrases` {#similar-phrases}

Find shared word sequences.

Work grows roughly with the square of the input unit count and has no work limit. Restrict paths or scan filters for large trees; a local run with 10,000 units took about 17 seconds.

| Argument | Type | Default | Description |
|---|---|---|---|
| `path` (positional) | string, repeatable |  | Files and directories to scan. |
| `--words` | integer | `8` | Minimum run length. |
| `--limit` | integer | `40` | Maximum file pairs. |
| `--glob` | string, repeatable |  | Filter paths. |
| `--lang` | string |  | Filter languages. |
| `--no-ignore` | flag |  | Include ignored files. |
| `--skip-larger-than` | size |  | Skip large files. |
| `--newer` | string |  | Filter by modification time. |
| `--tx` | string |  | Read staged changes. |

| Output field | Description |
|---|---|
| `pairs` | File pairs and shared runs. |
| `files_scanned` | Files scanned. |
| `skipped` | Skipped files. |
| `truncated` | Whether results were limited. |

Errors: `argument.invalid`, `input.not-found`.

### `similar pool` {#similar-pool}

Build a pool for annotation.

| Argument | Type | Default | Description |
|---|---|---|---|
| `path` (positional) | string, repeatable |  | Files and directories to scan. |
| `--unit` | enum: `sentence`, `paragraph`, `section` | `sentence` | Text unit. |
| `--depth` | integer | `40` | Ranking depth. |
| `--min-words` | integer | `6` | Minimum words in a unit. |
| `--judged` | string, repeatable |  | Previously judged labels. |
| `--glob` | string, repeatable |  | Filter paths. |
| `--lang` | string |  | Filter languages. |
| `--no-ignore` | flag |  | Include ignored files. |
| `--skip-larger-than` | size |  | Skip large files. |
| `--newer` | string |  | Filter by modification time. |
| `--tx` | string |  | Read staged changes. |

| Output field | Description |
|---|---|
| `pairs` | Unjudged pairs. |
| `key` | Ranking key. |
| `files_scanned` | Files scanned. |
| `skipped` | Skipped files. |

Errors: `argument.invalid`, `input.not-found`, `refusal.too-large`.

### `similar eval` {#similar-eval}

Evaluate similarity rankings.

| Argument | Type | Default | Description |
|---|---|---|---|
| `path` (positional) | string, repeatable |  | Files and directories to scan. |
| `--unit` | enum: `sentence`, `paragraph`, `section` | `sentence` | Text unit. |
| `--depth` | integer | `40` | Ranking depth. |
| `--min-words` | integer | `6` | Minimum words in a unit. |
| `--labels`, required | string, repeatable |  | Label file. |
| `--reference` | enum: `content`, `trigram`, `char5`, `bm25` | `content` | Reference measure. |
| `--glob` | string, repeatable |  | Filter paths. |
| `--lang` | string |  | Filter languages. |
| `--no-ignore` | flag |  | Include ignored files. |
| `--skip-larger-than` | size |  | Skip large files. |
| `--newer` | string |  | Filter by modification time. |
| `--tx` | string |  | Read staged changes. |

| Output field | Description |
|---|---|
| `measures` | Evaluation metrics. |
| `kappa` | Inter-rater agreement; first and second are zero-based label-file indices. |
| `files_scanned` | Files scanned. |
| `skipped` | Skipped files. |

Errors: `argument.invalid`, `input.not-found`, `refusal.too-large`.
