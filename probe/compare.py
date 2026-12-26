import collections
import sys


def load(path):
    cases = {}
    for line in open(path, encoding="utf-8", errors="surrogateescape", newline="\n"):
        head, sep, result = line.rstrip("\n").partition(" => ")
        if sep:
            cases[int(head.split(" ", 1)[0])] = (head, result)
    return cases


def kind(result):
    return result.split(" ", 1)[0] if result else "CRASH"


base, head = load(sys.argv[1]), load(sys.argv[2])
counts = collections.Counter()
samples = collections.defaultdict(list)
for index in sorted(set(base) | set(head)):
    case, old = base.get(index, ("", ""))
    case2, new = head.get(index, ("", ""))
    if old == new:
        counts["same-" + kind(old)] += 1
        continue
    key = "DIFF " + kind(old) + "->" + kind(new)
    counts[key] += 1
    if len(samples[key]) < 6:
        samples[key].append((case or case2, old[:220], new[:220]))
print("FUZZ_TOTAL", len(base), len(head))
for key, value in sorted(counts.items()):
    print("FUZZ_COUNT", key, value)
for key, rows in sorted(samples.items()):
    for case, old, new in rows:
        print("FUZZ_SAMPLE", key, ascii(case), "\n    base", ascii(old), "\n    head", ascii(new))
