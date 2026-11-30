"""
Task 3, final topology classification at the level of co-located node groups.

Several RICON nodes share the same COMID *and* the same DIST_FROMHWKM (co-located,
e.g. a dam and a gage at one point, or duplicate gage records). Their order is a tie,
so any order RICON picked is equally valid. Nodes are therefore grouped by
(COMID, DIST_FROMHWKM rounded to 1 mm) before comparing topology.

Per RICON edge a->b:
  internal_colocated : a and b are in the same group
  adjacent           : b's group is the first group met downstream of a's group on the
                       route (main path first, then through divergences)  -> correct
  skip               : one or more other groups lie strictly between a and b on the route
  isolated_from      : a's flowline has no downstream flowline (DnHydroseq = 0)
  unreachable        : no downstream route (not isolated)
Expected group edges not present in RICON (by any member pair) are listed as missing.
"""
import io, contextlib
from collections import defaultdict, deque
with contextlib.redirect_stdout(io.StringIO()):
    import v3_edges as v
    import v3c_length_mechanism as m
from common import *

N = v.N.copy()
N["grp"] = [f"{c}_{round(d, 6)}" for c, d in zip(N.COMID, N.DIST_FROMHWKM)]
G = N.grp.to_dict()
grp_members = N.groupby("grp").apply(lambda d: list(d.index)).to_dict()
grp_pos = N.groupby("grp").agg(COMID=("COMID", "first"), D=("DIST_FROMHWKM", "first"))
groups_on_c = defaultdict(list)
for g, r in grp_pos.sort_values("D").iterrows():
    groups_on_c[r.COMID].append(g)
Fi = v.fl.set_index("COMID")

def groups_between(ga, gb, allow_minor=True):
    """[] if some downstream route (main or divergence) reaches gb without passing any
    other node group; otherwise the groups on the main-first route; None if no route."""
    ca, cb = grp_pos.at[ga, "COMID"], grp_pos.at[gb, "COMID"]
    da, db = grp_pos.at[ga, "D"], grp_pos.at[gb, "D"]
    if ca == cb:
        return [g for g in groups_on_c[ca] if da < grp_pos.at[g, "D"] < db]
    blocked_start = [g for g in groups_on_c[ca] if grp_pos.at[g, "D"] > da]
    if not blocked_start:
        q = deque([ca]); seen = {ca}
        while q:
            c = q.popleft()
            for d in ((v.DN.get(c, 0), v.DNMIN.get(c, 0)) if allow_minor else (v.DN.get(c, 0),)):
                if not d or d in seen: continue
                seen.add(d)
                if d == cb:
                    if not [g for g in groups_on_c[cb] if grp_pos.at[g, "D"] < db]:
                        return []
                    continue
                if groups_on_c.get(d):
                    continue          # another node sits here: route blocked
                q.append(d)
    if not allow_minor:
        return None               # no unblocked main-path route
    p = m.route(ca, cb)
    if p is None:
        return None
    out = []
    for c in p:
        for g in groups_on_c.get(c, []):
            if g in (ga, gb): continue
            d = grp_pos.at[g, "D"]
            if c == ca and d <= da: continue
            if c == cb and d >= db: continue
            out.append(g)
    return out

R = pd.read_csv(os.path.join(RES, "v3_edges_with_replica.csv"))
cls, nbetween, between_ids = [], [], []
for r in R.itertuples():
    ga, gb = G[r.FROM_NODE], G[r.TO_NODE]
    if ga == gb:
        cls.append("internal_colocated"); nbetween.append(0); between_ids.append(""); continue
    if Fi.at[r.FROM_COMID, "DNHYDROSEQ"] == 0 and r.FROM_COMID != r.TO_COMID:
        cls.append("isolated_from"); nbetween.append(np.nan); between_ids.append(""); continue
    b = groups_between(ga, gb)
    if b is None:
        cls.append("unreachable"); nbetween.append(np.nan); between_ids.append("")
    elif len(b) == 0:
        bm = groups_between(ga, gb, allow_minor=False)
        cls.append("adjacent_main" if bm is not None and len(bm) == 0 else "adjacent_divergence")
        nbetween.append(0); between_ids.append("")
    else:
        cls.append("skip"); nbetween.append(len(b))
        between_ids.append(";".join(sum((grp_members[g] for g in b), [])))
R["topology_class"] = cls
R["n_groups_bypassed"] = nbetween
R["bypassed_nodes"] = between_ids

# is a skip redundant (TO also reachable from FROM through RICON's other edges)?
adj = defaultdict(set)
for a, b in zip(R.FROM_NODE, R.TO_NODE): adj[a].add(b)
def other_path(a, b):
    q = deque([x for x in adj[a] if x != b]); seen = set(q)
    while q:
        x = q.popleft()
        if x == b: return True
        for y in adj[x]:
            if y not in seen: seen.add(y); q.append(y)
    return False
R["skip_redundant"] = [other_path(a, b) if c == "skip" else np.nan for a, b, c in zip(R.FROM_NODE, R.TO_NODE, R.topology_class)]
R.to_csv(os.path.join(RES, "v3_edges_final.csv"), index=False)

# expected group-level edges (main path) and recall
exp_g = set()
for nid, t in v.exp_main.items():
    if t is not None and G[nid] != G[t]:
        exp_g.add((G[nid], G[t]))
# the main target of a group is the first group downstream: recompute at group level
exp_g2 = set()
for g in grp_members:
    c, d = grp_pos.at[g, "COMID"], grp_pos.at[g, "D"]
    lst = groups_on_c[c]; i = lst.index(g)
    if i + 1 < len(lst):
        exp_g2.add((g, lst[i + 1])); continue
    for dc in v.walk_main(c):
        if groups_on_c.get(dc):
            exp_g2.add((g, groups_on_c[dc][0])); break
ricon_g = {(G[a], G[b]) for a, b in zip(R.FROM_NODE, R.TO_NODE) if G[a] != G[b]}
# a group edge is covered if RICON links the groups directly OR through members of the same groups
missing_g = sorted(exp_g2 - ricon_g)
rows = []
for ga, gb in missing_g:
    rows.append(dict(from_group=ga, to_group=gb, from_nodes=";".join(grp_members[ga]), to_nodes=";".join(grp_members[gb]),
                     from_has_outgoing=any(x in adj for x in grp_members[ga])))
MG = pd.DataFrame(rows)
MG.to_csv(os.path.join(RES, "v3_missing_group_edges.csv"), index=False)

tc = R.topology_class.value_counts().to_dict()
summ = {
    "n_nodes": len(N), "n_colocated_groups_with_2plus": int(sum(len(x) > 1 for x in grp_members.values())),
    "n_groups": len(grp_members),
    "topology_class_counts": tc,
    "adjacency_correct_share (adjacent_main + adjacent_divergence + internal_colocated)": float(R.topology_class.isin(["adjacent_main", "adjacent_divergence", "internal_colocated"]).mean()),
    "skip_edges": int(tc.get("skip", 0)), "skip_edges_redundant": int((R.skip_redundant == True).sum()),
    "expected_group_edges_main": len(exp_g2),
    "recall_main_group_level": float(1 - len(missing_g) / len(exp_g2)),
    "missing_group_edges": len(missing_g),
    "missing_from_groups_without_any_outgoing": int(MG.from_has_outgoing.eq(False).sum()) if len(MG) else 0,
    "reach_class_by_topology": {f"{k[0]}|{k[1]}": int(val) for k, val in R.groupby(["topology_class", "reach_class"]).size().items()},
}
mo = R[R.outdeg_from > 1]
summ["multi_out_nodes"] = {"n": int(mo.FROM_NODE.nunique()),
    "edge_topology_classes": mo.topology_class.value_counts().to_dict(),
    "edge_reach_classes": mo.reach_class.value_counts().to_dict()}
# per multi-out node explanation
def explain(d):
    s = set(d.topology_class)
    ok = {"adjacent_main", "adjacent_divergence", "internal_colocated"}
    if s <= ok:
        if "adjacent_divergence" in s: return "divergence_or_braided_bypass"
        return "colocated_tie_plus_downstream"
    if "skip" in s: return "has_skip_edge"
    return "has_" + "_".join(sorted(s - ok))
summ["multi_out_node_explanations"] = mo.groupby("FROM_NODE").apply(explain).value_counts().to_dict()
dump_json(summ, "v3_topology_summary.json")
print(json.dumps(summ, indent=1, default=str))
print(MG.to_string())
