#!/usr/bin/env python3
# g6csum.py <dir>: medians, CV and cand/prev for the gate 6 kv and evict TSVs (rows are
# "arm rep am wl threads secs committed ops_per_s aborts p50 p99" / evict probe rows).
import statistics, sys, collections, os
d = sys.argv[1]
def table(path, keyf, valf, title):
    if not os.path.exists(path): return
    rows = [l.rstrip('\n').split('\t') for l in open(path)][1:]
    g = collections.defaultdict(list)
    for r in rows:
        try: g[(r[0],) + keyf(r)].append(valf(r))
        except (ValueError, IndexError): pass
    keys = sorted({k[1:] for k in g}, key=lambda k: tuple(int(x) if x.isdigit() else x for x in k))
    print(title)
    for k in keys:
        out = ['%-18s' % ' '.join(k)]
        med = {}
        for a in ('prev', 'cand'):
            v = g.get((a,) + k, [])
            if not v: out.append('%22s' % '-'); continue
            m = statistics.median(v); med[a] = m
            cv = 100 * statistics.pstdev(v) / statistics.mean(v) if len(v) > 1 and statistics.mean(v) else 0
            out.append('%12.0f %5.1f%%%s' % (m, cv, '†' if cv > 10 else ' '))
        out.append('  %s  n=%d' % ('%.2f' % (med['cand'] / med['prev']) if len(med) == 2 and med['prev'] else '-',
                                 min(len(g.get(('prev',) + k, [])), len(g.get(('cand',) + k, [])))))
        print('  ' + ' '.join(out))
table(d + '/g6-kv.tsv', lambda r: (r[2], r[3], r[4]), lambda r: float(r[7]),
      'kv: am wl threads | prev ops/s cv | cand ops/s cv | cand/prev')
