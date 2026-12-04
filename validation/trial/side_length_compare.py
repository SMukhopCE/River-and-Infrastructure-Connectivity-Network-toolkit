"""side_length_compare.py -- input to the side-channel edge length plan (validation/docs/ricon_side_channel_length_plan.md).

For every EDGE_TYPE = "divergence" edge in the A7 trial, rebuild the side route the way find_divergence_edges()
defines it (main path from FROM to the split flowline, onto the side channel, then that channel's main path to the
first flowline with a node), and compare its length with the trial's EDGE_LENGTHKM.
Length formula as everywhere else: DISTTONODE(FROM) + LengthKM of the flowlines in between + DISTFROMNODE(TO).
Output: side_length_compare.csv (one row per divergence edge) in the working directory. Run from
$RICON_DATA/validation/trial/. The copy next to this script is the reference table tests/test_divergence_edges.R reads.
"""
import os, sys; sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "scripts"))
from common import *
from collections import defaultdict
fl = load_flowlines(); nodes = load_nodes(); nodes = nodes[nodes.IDS != "Point.1036"]
hs2c = dict(zip(fl.HYDROSEQ, fl.COMID))
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNMINORHYD)}
LEN = dict(zip(fl.COMID, fl.LENGTHKM)); LP = dict(zip(fl.COMID, fl.LEVELPATHI))
N = nodes.set_index("IDS")
on_c = defaultdict(list)
for _, r in nodes.sort_values("DIST_FROMHWKM", kind="stable").iterrows(): on_c[r.COMID].append(r.IDS)
def first(c, after=None):
    l = on_c.get(c, [])
    if after is None: return l[0] if l else None
    i = l.index(after); return l[i+1] if i+1 < len(l) else None
def walk(c):
    c = DN.get(c, 0)
    while c: yield c; c = DN.get(c, 0)
def side_routes(nid):
    c = N.at[nid, "COMID"]
    if first(c, nid) is not None: return {}
    main, path = None, [c]
    for d in walk(c):
        path.append(d); f = first(d)
        if f is not None: main = f; break
    out = {}
    for k, p in enumerate(path[:-1] if main else path):
        m = DNMIN.get(p, 0)
        if not m: continue
        side = [m]; f = first(m)
        if f is None:
            for d in walk(m):
                side.append(d); f = first(d)
                if f is not None: break
        if f is not None and f != main and f not in out: out[f] = path[:k+1] + side
    return out
def length(a, b, route):
    return N.at[a, "DISTTONODE"]/1000 + sum(LEN[x] for x in route[1:-1]) + N.at[b, "DISTFROMNODE"]/1000
T = pd.read_csv(os.path.join(VAL, "trial", "archive", "trial_oct6_before_line153_fix", "EdgeList_v2_trial.csv"))
F = pd.read_csv(os.path.join(VAL, "trial", "archive", "trial_oct6_before_line153_fix", "results_trial", "v3_edges_final.csv"))
rc = dict(zip(zip(F.FROM_NODE, F.TO_NODE), F.reach_class))
A = pd.read_csv(os.path.join(VAL, "divergence_review", "divergence_review.csv"), dtype={"FROM_NODE": str})
approved = set(zip(A[A.decision_add_skip_resnap_unsure == "add"].FROM_NODE, A[A.decision_add_skip_resnap_unsure == "add"].TO_NODE))
sidekm = dict(zip(zip(A.FROM_NODE, A.TO_NODE), A.side_route_km))
rows = []
cache = {}
for r in T[T.EDGE_TYPE == "divergence"].itertuples():
    if r.FROM_NODE not in cache: cache[r.FROM_NODE] = side_routes(r.FROM_NODE)
    route = cache[r.FROM_NODE].get(r.TO_NODE)
    sl = length(r.FROM_NODE, r.TO_NODE, route) if route else np.nan
    rows.append(dict(FROM_NODE=r.FROM_NODE, TO_NODE=r.TO_NODE, trial_km=r.EDGE_LENGTHKM, side_km=sl,
                     reach=rc.get((r.FROM_NODE, r.TO_NODE)), source="A4" if (r.FROM_NODE, r.TO_NODE) in approved else "v1",
                     sheet_side_km=sidekm.get((r.FROM_NODE, r.TO_NODE), np.nan), same_lp=LP[N.at[r.FROM_NODE,"COMID"]] == LP[N.at[r.TO_NODE,"COMID"]]))
D = pd.DataFrame(rows); D["diff"] = D.trial_km - D.side_km; D["big"] = D["diff"].abs() > 0.1
D.to_csv("side_length_compare.csv", index=False)
print("divergence edges:", len(D), "| side route found:", int(D.side_km.notna().sum()))
print(pd.crosstab([D.reach, D.source], D.big, margins=True))
print("A4 edges: computed side_km vs review-sheet side_route_km, max |diff|:", round((D.side_km - D.sheet_side_km).abs().max(), 4))
print("same levelpath (FROM and TO on one river):", int(D.same_lp.sum()), "| of those differing >0.1 km:", int((D.same_lp & D.big).sum()))
print("trial longer than side route:", int((D["diff"] > 0.1).sum()), "| shorter:", int((D["diff"] < -0.1).sum()))
print(D[D.big].reindex(D[D.big]["diff"].abs().sort_values(ascending=False).index).head(8)[["FROM_NODE","TO_NODE","reach","source","trial_km","side_km"]].round(1).to_string(index=False))
print("sum of |diff| km:", round(D["diff"].abs().sum(), 1))

# --- explain one via_divergence difference: compare the BFS route (as create_edges/route_between) with the side route
from collections import deque
def bfs(fc, tc):
    p = [fc]; c = fc
    while True:
        c = DN.get(c, 0)
        if not c: break
        p.append(c)
        if c == tc: return p, "main"
    prev = {fc: None}; q = deque([fc])
    while q:
        c = q.popleft()
        for d in (DN.get(c, 0), DNMIN.get(c, 0)):
            if d and d not in prev:
                prev[d] = c
                if d == tc:
                    out = [d]
                    while prev[out[-1]] is not None: out.append(prev[out[-1]])
                    return out[::-1], "bfs"
                q.append(d)
    return None, None
v = D[(D.reach == "via_divergence") & D.big].copy(); v["ad"] = v["diff"].abs()
for r in v.sort_values("ad", ascending=False).head(3).itertuples():
    side = cache[r.FROM_NODE][r.TO_NODE]; b, how = bfs(N.at[r.FROM_NODE, "COMID"], N.at[r.TO_NODE, "COMID"])
    split_side = [x for x in side if x in DNMIN.values()][:1]
    print(f"{r.FROM_NODE} -> {r.TO_NODE}: trial {r.trial_km:.1f} km ({len(b)} flowlines, {how}), side route {r.side_km:.1f} km ({len(side)} flowlines); "
          f"routes share {len(set(b) & set(side))} flowlines; BFS uses side channel(s) {[x for x in b if x in set(DNMIN.values()) and x not in side][:2]}")
