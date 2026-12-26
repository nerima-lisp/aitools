#!/usr/bin/env bash
set -euo pipefail

repeats=${1:?repeat count is required}
shift
sizes=("$@")
if [[ ! "$repeats" =~ ^[1-9][0-9]*$ || ${#sizes[@]} -eq 0 ]]; then
  echo "invalid probe arguments" >&2
  exit 2
fi
for size in "${sizes[@]}"; do
  if [[ ! "$size" =~ ^[0-9]+$ ]]; then
    echo "invalid input size: $size" >&2
    exit 2
  fi
done

base_sha=5c875265a577018d7eabb9984017e16549193275
head_sha=bc3893d64a03bcc1bfd3ad0d702bd5436eab71ef
probe=$(cd "$(dirname "$0")" && pwd)
scratch=$(mktemp -d "${TMPDIR:-/tmp}/aitools-s402.XXXXXX")
trap 'rm -rf "$scratch"' EXIT
mkdir -p "$scratch/base" "$scratch/head" "$scratch/cache-base" "$scratch/cache-head" "$scratch/logs"
git archive 5c875265a577018d7eabb9984017e16549193275 | tar -xf - -C "$scratch/base"
git archive bc3893d64a03bcc1bfd3ad0d702bd5436eab71ef | tar -xf - -C "$scratch/head"
registry_rest=${CL_SOURCE_REGISTRY#*:}

python3 - "$scratch" "${sizes[@]}" <<'PY'
import pathlib
import sys

root = pathlib.Path(sys.argv[1])
for raw_size in sys.argv[2:]:
    size = int(raw_size)
    with (root / f"input-{size}").open("wb") as output:
        block = b"\n" * min(size, 1 << 20)
        left = size
        while left:
            count = min(left, len(block))
            output.write(block[:count])
            left -= count
        output.write(b"q")
PY

load_average() {
  python3 -c 'import os; print(",".join(f"{value:.2f}" for value in os.getloadavg()))'
}

for ((round = 1; round <= repeats; round++)); do
  for size in "${sizes[@]}"; do
    for revision in base head; do
      case "$revision" in
        base) tree="$scratch/base"; source_id="$base_sha"; cache="$scratch/cache-base" ;;
        head) tree="$scratch/head"; source_id="$head_sha"; cache="$scratch/cache-head" ;;
      esac
      case_name="size-${size}-${revision}-round-${round}"
      work="$scratch/work-$case_name"
      mkdir -p "$work"
      cp "$scratch/input-$size" "$work/t.txt"
      log="$scratch/logs/$case_name.log"
      started_at=$(date -u '+%Y-%m-%dT%H:%M:%SZ')
      load_before=$(load_average)
      start_ns=$(python3 -c 'import time; print(time.monotonic_ns())')
      set +e
      (
        cd "$work"
        CL_SOURCE_REGISTRY="$tree:$registry_rest" \
          PROBE_CACHE="$cache" \
          PROBE_FILE=t.txt \
          XDG_STATE_HOME="$scratch/state-$case_name" \
          timeout 600 sbcl --dynamic-space-size 1024 --script "$probe/s402-alloc.lisp"
      ) >"$log" 2>&1
      process_exit=$?
      set -e
      end_ns=$(python3 -c 'import time; print(time.monotonic_ns())')
      ended_at=$(date -u '+%Y-%m-%dT%H:%M:%SZ')
      load_after=$(load_average)
      seconds=$(python3 -c "print(f'{(int('$end_ns') - int('$start_ns')) / 1_000_000_000:.3f}')")
      cli_exit=$(python3 - "$log" <<'PY'
import pathlib
import re
import sys

match = re.search(r"^CLI_EXIT=([0-9]+)$", pathlib.Path(sys.argv[1]).read_text(errors="replace"), re.M)
print(match.group(1) if match else "unavailable")
PY
)
      if grep -Fq 'Heap exhausted' "$log"; then heap_exhausted=yes; else heap_exhausted=no; fi
      printf 'S402 size=%s revision=%s sha=%s round=%s process_exit=%s cli_exit=%s heap_exhausted=%s seconds=%s started=%s ended=%s load_before=%s load_after=%s\n' \
        "$size" "$revision" "$source_id" "$round" "$process_exit" "$cli_exit" \
        "$heap_exhausted" "$seconds" "$started_at" "$ended_at" "$load_before" "$load_after"
      if [[ "$process_exit" != 0 && "$heap_exhausted" == no ]]; then
        cat "$log"
        exit "$process_exit"
      fi
    done
  done
done

for size in "${sizes[@]}"; do
  for ((compare_round = 1; compare_round <= repeats; compare_round++)); do
    base_log="$scratch/logs/size-${size}-base-round-${compare_round}.log"
    head_log="$scratch/logs/size-${size}-head-round-${compare_round}.log"
    if [[ -f "$base_log" && -f "$head_log" ]] &&
       grep -q '^CLI_EXIT=0$' "$base_log" && grep -q '^CLI_EXIT=0$' "$head_log"; then
      if cmp -s "$scratch/work-size-${size}-base-round-${compare_round}/t.txt" \
         "$scratch/work-size-${size}-head-round-${compare_round}/t.txt"; then
        equal=yes
      else
        equal=no
      fi
    else
      equal=not-comparable
    fi
    printf 'S402_OUTPUT size=%s round=%s byte_equal=%s\n' "$size" "$compare_round" "$equal"
  done
done
