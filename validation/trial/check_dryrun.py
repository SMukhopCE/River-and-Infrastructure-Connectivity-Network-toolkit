"""
check_dryrun.py -- compare the A7 dry run (approved_divergence = NULL) with the published v1 edge list.

Expected: v1 (3,092) - 14 skip edges - 14 isolated-start edges - 3 West Park edges + 2 rewired = 3,063.
Every other edge should be unchanged, with the A1-corrected length (EdgeList_corrected_lengths.csv).
Run from the folder holding the dry run ($RICON_DATA/validation/trial/).
"""
import os, sys
import pandas as pd
import numpy as np

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "scripts"))
from common import ROOT, VAL                     # $RICON_DATA and $RICON_DATA/validation
HERE = os.getcwd()
run = sys.argv[1] if len(sys.argv) > 1 else "EdgeList_v2_dryrun.csv"

d = pd.read_csv(os.path.join(HERE, run))
v1 = pd.read_csv(os.path.join(VAL, "results", "v3_edges_final.csv"))
corr = pd.read_csv(os.path.join(VAL, "results", "EdgeList_corrected_lengths.csv"))
pend = pd.read_csv(os.path.join(VAL, "pending_edits.csv"))

key = lambda df: set(zip(df.FROM_NODE, df.TO_NODE))
skip = key(v1[v1.topology_class == "skip"])
isol = key(v1[v1.topology_class == "isolated_from"])
west = key(pend[(pend.action == "drop_edge") & pend.reason.str.contains("Point.1036")])
added = key(pend[pend.action == "add_edge"])
expect = (key(v1) - skip - isol - west) | added
got = key(d)

checks = []
def check(name, ok, detail=""):
    checks.append(ok)
    print(f"  [{'ok' if ok else 'FAIL'}] {name}{': ' + str(detail) if detail != '' else ''}")

print(f"Dry run: {run}")
check("edge count = 3,063", len(d) == 3063, len(d))
check("no duplicate edges", len(got) == len(d), len(d) - len(got))
check("expected edge set (v1 - 14 skip - 14 isolated - 3 West Park + 2 rewired)", got == expect,
      f"{len(got - expect)} extra, {len(expect - got)} missing")
check("skip edges gone", not (got & skip), len(got & skip))
check("isolated-start edges gone", not (got & isol), len(got & isol))
check("West Park (Point.1036) absent", not d.FROM_NODE.eq("Point.1036").any() and not d.TO_NODE.eq("Point.1036").any())
check("no NA lengths", d.EDGE_LENGTHKM.notna().all(), d.EDGE_LENGTHKM.isna().sum())
check("no negative lengths", (d.EDGE_LENGTHKM.dropna() >= 0).all(), (d.EDGE_LENGTHKM < 0).sum())

L = {k: v for k, v in zip(zip(d.FROM_NODE, d.TO_NODE), d.EDGE_LENGTHKM)}
ref = {k: v for k, v in zip(zip(corr.FROM_NODE, corr.TO_NODE), corr.EDGE_LENGTHKM)}
common = [k for k in got if k in ref and not np.isnan(ref[k])]
diff = np.array([abs(L[k] - ref[k]) for k in common])
check("lengths equal the A1-corrected lengths", (diff < 1e-6).all(),
      f"{len(common)} edges compared, max |diff| {diff.max():.2e} km, {(diff >= 1e-6).sum()} differ")

def val(a, b):
    return L.get((a, b), np.nan)
check("Cave Buttes (Point.1197) -> 09512400 = 18.218 km", round(val("Point.1197", "Point.09512400"), 3) == 18.218,
      round(val("Point.1197", "Point.09512400"), 3))
check("Phoenix #7 (Point.1091) -> 09512400 = 6.736 km", round(val("Point.1091", "Point.09512400"), 3) == 6.736,
      round(val("Point.1091", "Point.09512400"), 3))
check("Point.1 -> Point.5 = 2.109 km", round(val("Point.1", "Point.5"), 3) == 2.109, round(val("Point.1", "Point.5"), 3))

# Glen Canyon -> Hoover and San Juan nr Bluff -> Glen Canyon along the main-path edges (shortest by edge count)
G = {}
for (a, b), l in L.items():
    G.setdefault(a, []).append((b, l))
def route(a, b):
    from collections import deque
    prev = {a: None}; q = deque([a])
    while q:
        u = q.popleft()
        if u == b: break
        for v, _ in G.get(u, []):
            if v not in prev: prev[v] = u; q.append(v)
    if b not in prev: return None, None
    p = [b]
    while prev[p[-1]] is not None: p.append(prev[p[-1]])
    p = p[::-1]
    return len(p) - 1, sum(L[(p[i], p[i + 1])] for i in range(len(p) - 1))
n, km = route("Point.820", "Point.339")
check("Glen Canyon -> Hoover = 592.939 km over 10 edges", n == 10 and round(km, 3) == 592.939, f"{km:.3f} km, {n} edges")
n, km = route("Point.09379500", "Point.820")
check("San Juan R nr Bluff -> Glen Canyon = 255.29 km", round(km, 2) == 255.29, f"{km:.3f} km, {n} edges")

if "EDGE_TYPE" in d:
    print("  EDGE_TYPE:", d.EDGE_TYPE.value_counts().to_dict())
print(f"\n{sum(checks)} of {len(checks)} checks passed")
