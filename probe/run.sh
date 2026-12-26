#!/usr/bin/env bash
# Disposable review probe: compares replace before and after 139f4bdc.
set -u
BASE=5c875265a577018d7eabb9984017e16549193275
HEAD_REV=139f4bdc66f36556d6df129eab21b26c241c0213
probe=$(cd "$(dirname "$0")" && pwd)
root=$(mktemp -d)
registry_rest=${CL_SOURCE_REGISTRY#*:}
mkdir "$root/base" "$root/head" "$root/out"
git archive "$BASE" | tar -x -C "$root/base"
git archive "$HEAD_REV" | tar -x -C "$root/head"
python3 -I "$probe/mutate.py" "$root"

lisp() { # tree script [heap-mb]
  local tree=$1 script=$2 heap=${3:-1024}
  CL_SOURCE_REGISTRY="$root/$tree:$registry_rest" PROBE_CACHE="$root/cache-$tree" \
    timeout 600 sbcl --dynamic-space-size "$heap" --script "$probe/$script"
}

echo "=== unit test (domain-gap-test from head)"
for tree in base head m-nocheck m-splice b-split b-bom b-tail; do
  PROBE_TEST_FILE="$root/head/t/unit/edit/domain-gap-test.lisp" lisp "$tree" unit.lisp >"$root/out/unit-$tree.log" 2>&1
  echo "UNIT $tree exit=$?"
  grep -E "UNIT_RESULT|✗|FAIL|fail|passed|Expected|Actual|Unhandled" "$root/out/unit-$tree.log" | head -20 | sed "s/^/UNIT $tree | /"
done

echo "=== allocation test (edit-allocation-test from head)"
for tree in base head m-split m-splice m-render; do
  PROBE_TEST_FILE="$root/head/t/perf/edit-allocation-test.lisp" lisp "$tree" alloc.lisp >"$root/out/alloc-$tree.log" 2>&1
  echo "ALLOC $tree exit=$?"
  grep -E "EDIT_ALLOCATION" "$root/out/alloc-$tree.log" | sed "s/^/ALLOC $tree | /"
done

echo "=== CLI errors and bytes"
for tree in base head; do
  PROBE_WS="$root/ws" PROBE_CASE=errors XDG_STATE_HOME="$root/state-$tree" lisp "$tree" cli.lisp >"$root/out/cli-$tree.log" 2>&1
  echo "CLI $tree exit=$?"
  grep -E "^CASE|^  (out|err)=|Heap|exhaust|Unhandled" "$root/out/cli-$tree.log" | sed "s/^/CLI $tree | /"
  rm -rf "$root/ws"
done

echo "=== CLI large inputs, one process each, heap 1024 MB"
big() { # case size
  for tree in base head; do
    PROBE_WS="$root/ws" PROBE_CASE=$1 PROBE_SIZE=$2 XDG_STATE_HOME="$root/state-$tree-$1-$2" lisp "$tree" cli.lisp >"$root/out/big.log" 2>&1
    echo "BIG $1 $2 $tree exit=$?"
    grep -E -m6 "^CASE|^  err=|Heap exhausted|Control stack|fatal" "$root/out/big.log" | cut -c1-500 | sed "s/^/BIG $1 $2 $tree | /"
    rm -rf "$root/ws"
  done
}
for n in 1000 100000 300000 1000000; do big many "$n"; done
big many-multiline 300000
for n in 1048576 3145728 5242880 10485759; do
  big a-lines "$n"
  big empty-lines "$n"
done
big 79col-lines 10485680

echo "=== many short lines: allocation and time, heap 4096 MB"
for tree in base head; do
  lisp "$tree" lines.lisp 4096 >"$root/out/lines-$tree.log" 2>&1
  echo "LINES $tree exit=$?"
  grep -E "^LINES|Heap" "$root/out/lines-$tree.log" | sed "s/^/$tree | /"
done

echo "=== differential fuzz"
for tree in base head; do
  skip=""
  for attempt in $(seq 1 25); do
    PROBE_OUT="$root/out/fuzz-$tree.txt" PROBE_N=200000 PROBE_SKIP="$skip" lisp "$tree" fuzz.lisp >"$root/out/fuzz-$tree.log" 2>&1
    status=$?
    [ "$status" -eq 0 ] && break
    last=$(tail -n 1 "$root/out/fuzz-$tree.txt")
    echo "FUZZ_CRASH $tree attempt=$attempt exit=$status | $last" | cut -c1-300
    skip="$skip ${last%% *}"
  done
  echo "FUZZ_DONE $tree exit=$status skipped=[$skip]"
  grep -E "UNSUPPORTED" "$root/out/fuzz-$tree.log" | head -5
  # A case skipped in one tree is skipped in the other, so only comparable cases remain.
  echo "$skip" >"$root/out/skip-$tree"
done
python3 -I "$probe/compare.py" "$root/out/fuzz-base.txt" "$root/out/fuzz-head.txt"
echo "PROBE_COMPLETE"
