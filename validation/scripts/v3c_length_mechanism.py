"""
Task 3 diagnostic: for each edge, compare the set of flowlines RICON's create_edges()
sums (replica) with the flowlines actually on the downstream route.
extra_km   = length of flowlines RICON counts that are NOT on the route (over-count)
missing_km = length of route flowlines RICON does NOT count (under-count)
"""
from collections import deque
from common import *
import v3b_replicate_ricon_length as rep   # reuses ricon_len (runs its main block once)

fl = rep.fl; F = rep.F; nodes = rep.nodes
hs2c = dict(zip(fl.HYDROSEQ, fl.COMID))
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNMINORHYD)}
LEN = dict(zip(fl.COMID, fl.LENGTHKM))

def route(fc, tc):
    return _route(fc, tc, False) or _route(fc, tc, True)

def _route(fc, tc, allow_minor):
    if fc == tc: return [fc]
    prev = {fc: None}; q = deque([fc])
    while q:
        c = q.popleft()
        for d in ((DN.get(c, 0), DNMIN.get(c, 0)) if allow_minor else (DN.get(c, 0),)):
            if d and d not in prev:
                prev[d] = c
                if d == tc:
                    out = [d]
                    while prev[out[-1]] is not None: out.append(prev[out[-1]])
                    return out[::-1]
                q.append(d)
    return None

R = pd.read_csv(os.path.join(RES, "v3_edges_with_replica.csv"))
rows = []
for r in R.itertuples():
    L, br, btw = rep.ricon_len(r.FROM_NODE, r.TO_NODE)
    p = route(r.FROM_COMID, r.TO_COMID)
    if p is None or br == "same_comid":
        rows.append((np.nan, np.nan, 0, 0)); continue
    P, Q = set(p[1:-1]), set(btw)
    rows.append((sum(LEN[c] for c in Q - P), sum(LEN[c] for c in P - Q), len(Q - P), len(P - Q)))
R["extra_km"], R["missing_km"], R["n_extra_fl"], R["n_missing_fl"] = zip(*rows)
R["mechanism"] = np.select(
    [R.length_ok, (R.extra_km > 0) & (R.missing_km > 0), R.extra_km > 0, R.missing_km > 0],
    ["ok", "both", "over_count", "under_count"], "other")
R.to_csv(os.path.join(RES, "v3_edges_with_replica.csv"), index=False)
print(R.groupby(["ricon_branch", "mechanism"]).size())
chk = (R.EDGE_LENGTHKM - (R.best_recomputed_km + R.extra_km - R.missing_km)).abs()
print("identity check EDGE = recomputed + extra - missing, max abs err km:", round(chk.max(), 4), " n>0.3km:", int((chk > 0.3).sum()))
ex = R[(R.FROM_NODE == "Point.1") & (R.TO_NODE == "Point.5")].iloc[0]
print(ex[["EDGE_LENGTHKM", "best_recomputed_km", "extra_km", "missing_km", "n_extra_fl", "n_missing_fl"]].to_dict())
