#!/usr/bin/env python3
# Copyright (c) 2026 libdb contributors.  All rights reserved.
#
# SPDX-License-Identifier: Sleepycat
#
"""fill.py <x86.tsv> <arm.tsv>: full per-operation table (markdown) for the record, and the list for the gate."""
import collections
import statistics as st
import sys


def load(path):
    d = collections.defaultdict(list)
    for line in open(path):
        f = line.rstrip("\n").split("\t")
        try:
            d[f[0], f[2], int(f[3])].append(float(f[4]))
        except (ValueError, IndexError):
            pass
    return d


def cv(x):
    return 100 * st.stdev(x) / st.mean(x) if len(x) > 1 else 0


hosts = [load(p) for p in sys.argv[1:3]]
threads = (1, 2, 4, 8, 16, 32, 64)
for d, name in zip(hosts, ("Linux x86_64", "Linux aarch64")):
    ops = sorted({k[1] for k in d})
    ts = [t for t in threads if any(k[2] == t for k in d)]
    print(f"\n{name}\n\n| Operation | " + " | ".join(str(t) for t in ts) + " |\n|---" + "|---:" * len(ts) + "|")
    for op in ops:
        row = []
        for t in ts:
            v, i = d.get(("v26", op, t)), d.get(("int", op, t))
            if not v or not i or not st.median(v):
                row.append("")
                continue
            r = st.median(i) / st.median(v)
            row.append(f"{r:.2f}{'†' if max(cv(v), cv(i)) > 10 else ''}")
        print(f"| {op} | " + " | ".join(row) + " |")
