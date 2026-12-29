#!/usr/bin/env python3
# g6cmicro.py <g6-micro.tsv>: per-test median over reps for prev and cand, cand/prev, the
# geometric mean, and the tests outside 0.90-1.10.  Marks a test † when either arm's CV > 10%.
import statistics, sys, collections, math
rows = [l.rstrip('\n').split('\t') for l in open(sys.argv[1])][1:]
g = collections.defaultdict(list); desc = {}
for r in rows:
    try: g[(r[0], int(r[2]))].append(float(r[4])); desc[int(r[2])] = r[3]
    except (ValueError, IndexError): pass
tests = sorted({k[1] for k in g})
ratios = []; out = []
for t in tests:
    p, c = g.get(('prev', t), []), g.get(('cand', t), [])
    if not p or not c: continue
    mp, mc = statistics.median(p), statistics.median(c)
    if mp <= 0: continue
    cv = lambda v: 100 * statistics.pstdev(v) / statistics.mean(v) if len(v) > 1 and statistics.mean(v) else 0
    noisy = cv(p) > 10 or cv(c) > 10
    r = mc / mp
    if not noisy: ratios.append(r)
    out.append((r, t, noisy, mp, mc, desc[t]))
gm = math.exp(sum(math.log(r) for r in ratios) / len(ratios)) if ratios else 0
print("tests: %d; with both CVs <= 10%%: %d; geometric mean cand/prev over those: %.3f; n per arm: %d" %
      (len(out), len(ratios), gm, min(len(v) for v in g.values())))
print("outside 0.90-1.10 (CV <= 10% only):")
for r, t, noisy, mp, mc, d in sorted(out):
    if not noisy and (r < 0.90 or r > 1.10):
        print("  %5.2f  #%-3d %12.0f -> %12.0f  %s" % (r, t, mp, mc, d[:70]))
print("noisy (†, no claim): %s" % ' '.join('#%d' % t for r, t, noisy, mp, mc, d in out if noisy))
