"""
Task 3: edge integrity, reachability, nearest-downstream-node and length checks.

Independent re-implementation (does not reuse RICON's R code):
  - navigation on NHDPlusV2 Hydroseq / DnHydroseq / DnMinorHyd
  - expected edges = first downstream RICON node on the main path
                     U first RICON node reached through any divergence (minor path)
  - length recomputed two ways: Pathlength difference and summed LengthKM
"""
from collections import deque, defaultdict
from common import *

fl = load_flowlines()
nodes = load_nodes()
edges = load_edges()
terms = pd.read_csv(TERM_CSV)

hs2c = dict(zip(fl.HYDROSEQ, fl.COMID))
F = fl.set_index("COMID")
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNMINORHYD)}
LEN = dict(zip(fl.COMID, fl.LENGTHKM))
PATHLEN = dict(zip(fl.COMID, fl.PATHLENGTH))
LP = dict(zip(fl.COMID, fl.LEVELPATHI))

N = nodes.set_index("IDS")
# nodes on each COMID, ordered upstream -> downstream by DIST_FROMHWKM (as RICON does)
on_c = defaultdict(list)
# stable sort: exact ties keep the node table's row order, as dplyr::arrange() does in create_network()
for i, r in nodes.sort_values("DIST_FROMHWKM", kind="stable").iterrows():
    on_c[r.COMID].append(r.IDS)

summary = {}

# ------------------------------------------------------------------ 3.1 integrity
ids = set(nodes.IDS)
fr, to = set(edges.FROM_NODE), set(edges.TO_NODE)
outdeg = edges.groupby("FROM_NODE").size()
indeg = edges.groupby("TO_NODE").size()
adj = defaultdict(list)
for a, b in zip(edges.FROM_NODE, edges.TO_NODE):
    adj[a].append(b)
# Kahn topological sort for cycle detection
indeg_all = {n: 0 for n in ids}
for b in edges.TO_NODE:
    indeg_all[b] += 1
q = deque([n for n, d in indeg_all.items() if d == 0]); seen = 0
while q:
    n = q.popleft(); seen += 1
    for m in adj[n]:
        indeg_all[m] -= 1
        if indeg_all[m] == 0:
            q.append(m)
sinks = sorted(ids - fr)
isolated = sorted(ids - fr - to)
summary["integrity"] = {
    "n_nodes": len(ids), "n_edges": len(edges),
    "edge_endpoints_missing_from_nodes": len((fr | to) - ids),
    "self_loops": int((edges.FROM_NODE == edges.TO_NODE).sum()),
    "duplicate_edges": int(edges.duplicated(["FROM_NODE", "TO_NODE"]).sum()),
    "is_acyclic": seen == len(ids),
    "outdegree_distribution": outdeg.value_counts().sort_index().to_dict(),
    "indegree_distribution": indeg.value_counts().sort_index().to_dict(),
    "n_sinks_no_outgoing": len(sinks),
    "n_isolated_nodes": len(isolated),
    "n_terminal_nodes_csv": len(terms),
    "sinks_not_in_terminal_csv": sorted(set(sinks) - set(terms.IDS)),
    "terminal_csv_not_sinks": sorted(set(terms.IDS) - set(sinks)),
    "edges_length_zero": int((edges.EDGE_LENGTHKM == 0).sum()),
    "edge_comids_match_node_comids": bool(
        (edges.FROM_COMID.values == N.loc[edges.FROM_NODE, "COMID"].values).all()
        and (edges.TO_COMID.values == N.loc[edges.TO_NODE, "COMID"].values).all()),
}

# ------------------------------------------------------------------ helpers
def first_node_on(c, after=None):
    """first RICON node on flowline c (upstream-most), or the one after `after`."""
    lst = on_c.get(c, [])
    if after is None:
        return lst[0] if lst else None
    i = lst.index(after)
    return lst[i + 1] if i + 1 < len(lst) else None

def walk_main(c, maxsteps=100000):
    """yield COMIDs strictly downstream of c along the main path."""
    k = 0
    c = DN.get(c, 0)
    while c and k < maxsteps:
        yield c
        c = DN.get(c, 0); k += 1

def expected_downstream(nid):
    """(main_target, {minor_target: side route}) for a node. The side route is the main path down to the split
    flowline, then the side channel and its main path to the target's flowline (first split kept, as in
    find_divergence_edges())."""
    c = N.at[nid, "COMID"]
    nxt = first_node_on(c, after=nid)
    if nxt is not None:
        main = nxt
        path = [c]
    else:
        main, path = None, [c]
        for d in walk_main(c):
            path.append(d)
            f = first_node_on(d)
            if f is not None:
                main = f; break
    # minor branches leaving any flowline on the main path before the target
    minors = {}
    for k, p in enumerate(path[:-1] if main is not None else path):
        m = DNMIN.get(p, 0)
        if not m:
            continue
        side = [m]
        f = first_node_on(m)
        if f is None:
            for d in walk_main(m):
                side.append(d)
                f = first_node_on(d)
                if f is not None:
                    break
        if f is not None and f != main and f not in minors:
            minors[f] = path[:k + 1] + side
    return main, minors

def route(fc, tc, allow_minor):
    """list of COMIDs from fc to tc inclusive, or None. BFS over DN (+DNMIN)."""
    if fc == tc:
        return [fc]
    prev = {fc: None}; q = deque([fc])
    while q:
        c = q.popleft()
        nxts = [DN.get(c, 0)] + ([DNMIN.get(c, 0)] if allow_minor else [])
        for d in nxts:
            if d and d not in prev:
                prev[d] = c
                if d == tc:
                    out = [d]
                    while prev[out[-1]] is not None:
                        out.append(prev[out[-1]])
                    return out[::-1]
                q.append(d)
    return None

# ------------------------------------------------------------------ 3.3 expected edges
exp_main, exp_minor = {}, defaultdict(dict)
for nid in nodes.IDS:
    m, mins = expected_downstream(nid)
    exp_main[nid] = m
    exp_minor[nid] = mins
exp_pairs_main = {(a, b) for a, b in exp_main.items() if b is not None}
exp_pairs_minor = {(a, b) for a, s in exp_minor.items() for b in s}
exp_all = exp_pairs_main | exp_pairs_minor
ricon_pairs = set(zip(edges.FROM_NODE, edges.TO_NODE))

def coloc(a, b):
    return (N.at[a, "COMID"] == N.at[b, "COMID"]
            and abs(N.at[a, "DIST_FROMHWKM"] - N.at[b, "DIST_FROMHWKM"]) < 1e-6)

# ------------------------------------------------------------------ 3.2 + 3.4 per edge
rows = []
for e in edges.itertuples(index=False):
    a, b, fc, tc = e.FROM_NODE, e.TO_NODE, e.FROM_COMID, e.TO_COMID
    da, db = N.at[a, "DIST_FROMHWKM"], N.at[b, "DIST_FROMHWKM"]
    cls, path = None, None
    if fc == tc:
        if db >= da - 1e-9:
            cls, path = "mainstem", [fc]
        else:
            cls = "reversed_same_reach"
    else:
        path = route(fc, tc, allow_minor=False)
        if path is not None:
            cls = "mainstem"
        else:
            path = route(fc, tc, allow_minor=True)
            if path is not None:
                cls = "via_divergence"
            elif route(tc, fc, allow_minor=True) is not None:
                cls = "reversed"
            else:
                cls = "unreachable"
    # an expected side-channel pair is measured along its own side route, not the route found above (plan L1/L3)
    side = exp_minor.get(a, {}).get(b)
    if side is not None:
        path = side
    # lengths
    L_path = L_pl = np.nan; n_lp = np.nan
    if path is not None:
        if fc == tc:
            L_path = (N.at[a, "DISTTONODE"] - N.at[b, "DISTTONODE"]) / 1000.0
        else:
            L_path = (N.at[a, "DISTTONODE"] + N.at[b, "DISTFROMNODE"]) / 1000.0 + sum(LEN[c] for c in path[1:-1])
        n_lp = len({LP[c] for c in path})
        if cls == "mainstem" and side is None:      # Pathlength difference only holds along the main path
            L_pl = (PATHLEN[fc] + N.at[a, "DISTTONODE"] / 1000) - (PATHLEN[tc] + N.at[b, "DISTTONODE"] / 1000)
    pair = (a, b)
    if pair in exp_pairs_main:
        exp_cls = "expected_main"
    elif pair in exp_pairs_minor:
        exp_cls = "expected_divergence"
    elif coloc(a, b) or (N.at[a, "COMID"] == N.at[b, "COMID"] and exp_main.get(a) is not None and coloc(exp_main[a], b)):
        exp_cls = "colocated_tie"
    else:
        exp_cls = "not_expected"
    rows.append(dict(FROM_NODE=a, TO_NODE=b, FROM_TYPE=e.FROM_NODETYPE, TO_TYPE=e.TO_NODETYPE,
                     FROM_COMID=fc, TO_COMID=tc, EDGE_LENGTHKM=e.EDGE_LENGTHKM,
                     reach_class=cls, expected_class=exp_cls, n_flowlines=len(path) if path else np.nan,
                     n_levelpaths=n_lp, len_pathlength_km=L_pl, len_pathsum_km=L_path,
                     outdeg_from=int(outdeg.get(a, 0))))
R = pd.DataFrame(rows)
R["best_recomputed_km"] = R.len_pathlength_km.fillna(R.len_pathsum_km)
R["abs_diff_km"] = R.EDGE_LENGTHKM - R.best_recomputed_km
R["rel_diff"] = R.abs_diff_km / R.best_recomputed_km.where(R.best_recomputed_km > 0)
R["length_ok"] = (R.abs_diff_km.abs() <= 0.1) | (R.rel_diff.abs() <= 0.01)
R["pathsum_vs_pathlength_km"] = R.len_pathsum_km - R.len_pathlength_km
R.to_csv(os.path.join(RES, "v3_edges.csv"), index=False)

# ------------------------------------------------------------------ missing edges
missing_main = sorted(exp_pairs_main - ricon_pairs)
missing_minor = sorted(exp_pairs_minor - ricon_pairs)
mm = pd.DataFrame(
    [dict(FROM_NODE=a, TO_NODE=b, kind="main", **{"FROM_COMID": N.at[a, "COMID"], "TO_COMID": N.at[b, "COMID"],
          "colocated": coloc(a, b)}) for a, b in missing_main] +
    [dict(FROM_NODE=a, TO_NODE=b, kind="divergence", **{"FROM_COMID": N.at[a, "COMID"], "TO_COMID": N.at[b, "COMID"],
          "colocated": coloc(a, b)}) for a, b in missing_minor])
mm.to_csv(os.path.join(RES, "v3_missing_edges.csv"), index=False)

# expected sinks
exp_sinks = {n for n in nodes.IDS if exp_main[n] is None and not exp_minor[n]}

n = len(R)
summary["reachability"] = R.reach_class.value_counts().to_dict()
summary["reachable_share"] = float(R.reach_class.isin(["mainstem", "via_divergence"]).mean())
summary["expected_edges"] = {
    "n_expected_main": len(exp_pairs_main), "n_expected_divergence": len(exp_pairs_minor),
    "ricon_edge_classes": R.expected_class.value_counts().to_dict(),
    "precision_vs_expected": float(R.expected_class.isin(["expected_main", "expected_divergence", "colocated_tie"]).mean()),
    "recall_main": float(len(exp_pairs_main & ricon_pairs) / len(exp_pairs_main)),
    "recall_main_counting_colocated": float(1 - (mm[(mm.kind == "main") & (~mm.colocated)].shape[0] / len(exp_pairs_main))) if len(mm) else 1.0,
    "recall_divergence": float(len(exp_pairs_minor & ricon_pairs) / len(exp_pairs_minor)) if exp_pairs_minor else None,
    "n_missing_main": len(missing_main), "n_missing_divergence": len(missing_minor),
    "expected_sinks": len(exp_sinks),
    "ricon_sinks_not_expected": sorted(set(sinks) - exp_sinks),
    "expected_sinks_not_ricon": sorted(exp_sinks - set(sinks)),
}
mo = R[R.outdeg_from > 1]
summary["multi_out_nodes"] = {
    "n_nodes": int(mo.FROM_NODE.nunique()),
    "edge_classes": mo.expected_class.value_counts().to_dict(),
    "reach_classes": mo.reach_class.value_counts().to_dict(),
}
ok = R[R.best_recomputed_km.notna()]
summary["length"] = {
    "n_compared": len(ok),
    "share_ok_(<=0.1km_or_<=1pct)": float(ok.length_ok.mean()),
    "abs_diff_km_quantiles": ok.abs_diff_km.quantile([0, .01, .05, .25, .5, .75, .95, .99, 1]).round(3).to_dict(),
    "by_n_levelpaths": ok.groupby("n_levelpaths").agg(n=("length_ok", "size"), share_ok=("length_ok", "mean"),
                        median_diff_km=("abs_diff_km", "median"), min_diff_km=("abs_diff_km", "min")).round(3).reset_index().to_dict("records"),
    "pathsum_vs_pathlength_max_abs_km": float(R.pathsum_vs_pathlength_km.abs().max()),
}
dump_json(summary, "v3_summary.json")
print(json.dumps(summary, indent=1, default=str)[:6000])
