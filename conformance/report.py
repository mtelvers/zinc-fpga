#!/usr/bin/env python3
"""Classify conformance results (see run.sh) and print a Markdown report.

A test passes when the board's stdout and exit status are identical to the
32-bit reference runtime's. Failures are grouped by their first cause:
compile error, reference failure, missing opcode, missing C primitive, out of
memory, time limit, or different output/status.
"""

import collections
import os
import re
import sys

src = sys.argv[1]


def read(path, default=""):
    try:
        with open(path, "rb") as f:
            return f.read().decode("utf-8", "replace")
    except FileNotFoundError:
        return default


results = []
for name in sorted(n[:-3] for n in os.listdir(src) if n.endswith(".ml")):
    base = os.path.join(src, name)
    test = name.replace("__", "/")
    if "failed" in read(base + ".compile") or not os.path.exists(base + ".byte"):
        results.append((test, "compile error", read(base + ".compile").strip().splitlines()[:1]))
        continue
    expected_status = read(base + ".expected_status").strip()
    if expected_status == "124":
        results.append((test, "reference timed out", []))
        continue
    actual_status = read(base + ".actual_status").strip()
    err = read(base + ".actual_err")
    if actual_status == "":
        results.append((test, "not run", []))
        continue
    expected, actual = read(base + ".expected"), read(base + ".actual")
    if expected == actual and expected_status == actual_status:
        results.append((test, "pass", []))
        continue
    m = re.search(r"opcode (\S+) isn't implemented", err)
    if m:
        results.append((test, "missing opcode", [m.group(1)]))
        continue
    m = re.search(r"C primitive (\S+) isn't supported", err)
    if m:
        results.append((test, "missing primitive", [m.group(1)]))
        continue
    if "exception Stack_overflow" in err and expected_status == "0":
        results.append((test, "stack overflow", []))
        continue
    if "out of memory" in err:
        results.append((test, "out of memory", []))
        continue
    if actual_status == "124":
        results.append((test, "time limit", []))
        continue
    detail = []
    if expected_status != actual_status:
        detail.append(f"status {actual_status}, expected {expected_status}")
    if expected != actual:
        detail.append("stdout differs")
    last = [l for l in err.splitlines() if not l.startswith("[zinc]")][-1:]
    results.append((test, "wrong result", detail + last))

counts = collections.Counter(kind for _, kind, _ in results)
runnable = len(results) - counts["compile error"] - counts["reference timed out"]
print("# Conformance results\n")
print(
    f"**{counts['pass']} of {runnable}** runnable tests pass "
    f"({len(results)} selected from OCaml 5.5.2's test suite).\n"
)
print("| Outcome | Tests |")
print("|---|---|")
for kind, n in counts.most_common():
    print(f"| {kind} | {n} |")

for kind in ["missing primitive", "missing opcode"]:
    names = collections.Counter(d[0] for _, k, d in results if k == kind)
    if names:
        print(f"\n## {kind.capitalize()}s\n")
        print("| Name | Tests |")
        print("|---|---|")
        for name, n in names.most_common():
            print(f"| `{name}` | {n} |")

print("\n## All tests\n")
print("| Test | Outcome | Detail |")
print("|---|---|---|")
for test, kind, detail in results:
    print(f"| `{test}` | {kind} | {'; '.join(detail)} |")
