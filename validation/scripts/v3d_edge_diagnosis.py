"""
Task 3 diagnostic: explain edges that are not expected and expected edges that are missing.
  - intermediate_nodes: RICON nodes lying on the route strictly between FROM and TO
  - transitive: another RICON path FROM -> ... -> TO exists (edge is redundant)
  - isolated_from: FROM node's flowline has no downstream flowline (DnHydroseq = 0)
"""
from collections import deque, defaultdict
from common import *
import v3c_length_mechanism as m   # route() and tables (runs once, prints summary)

fl = m.fl; Fi = fl.set_index("COMID")
N = load_nodes().set_index("IDS")
R = pd.read_csv(os.path.join(RES, "v3_edges_with_replica.csv"))
MM = pd.read_csv(os.path.join(RES, "v3_missing_edges.csv"))
on_c = defaultdict(list)
# stable sort: exact ties keep the node table's row order, as dplyr::arrange() does in create_network()
for i, r in N.sort_values("DIST_FROMHWKM", kind="stable").iterrows():
    on_c[r.COMID].append(i)
adj = defaultdict(set)
for a, b in zip(R.FROM_NODE, R.TO_NODE): adj[a].add(b)

def between(a, b):
    ca, cb = N.at[a, "COMID"], N.at[b, "COMID"]
    p = m.route(ca, cb)
    if p is None: return None
    da, db = N.at[a, "DIST_FROMHWKM"], N.at[b, "DIST_FROMHWKM"]
    out = []
    for c in p:
        for n in on_c.get(c, []):
            if n in (a, b): continue
            dn = N.at[n, "DIST_FROMHWKM"]
            if c == ca and dn <= da: continue
            if c == cb and dn >= db: continue
            out.append(n)
    return out

def ricon_path_exists(a, b, skip_direct=True):
    q = deque([x for x in adj[a] if not (skip_direct and x == b)]); seen = set(q)
    while q:
        x = q.popleft()
        if x == b: return True
        for y in adj[x]:
            if y not in seen: seen.add(y); q.append(y)
    return False

ne = R[R.expected_class == "not_expected"].copy()
ne["isolated_from"] = [Fi.at[c, "DNHYDROSEQ"] == 0 for c in ne.FROM_COMID]
ne["n_intermediate_nodes"] = [len(x) if x is not None else np.nan for x in (between(a, b) for a, b in zip(ne.FROM_NODE, ne.TO_NODE))]
ne["transitive_redundant"] = [ricon_path_exists(a, b) for a, b in zip(ne.FROM_NODE, ne.TO_NODE)]
ne["diagnosis"] = np.select(
    [ne.isolated_from, ne.transitive_redundant, ne.n_intermediate_nodes > 0],
    ["from_node_on_isolated_flowline", "skip_edge_redundant_with_chain", "skip_edge_intermediate_nodes_bypassed"],
    "other")
ne.to_csv(os.path.join(RES, "v3_unexpected_edges.csv"), index=False)
print("NOT-EXPECTED edges:", ne.diagnosis.value_counts().to_dict())
print(ne[ne.diagnosis == "other"][["FROM_NODE", "TO_NODE", "FROM_COMID", "TO_COMID", "reach_class", "EDGE_LENGTHKM"]].to_string())

# missing expected main edges: is TO reachable in RICON through other nodes?
MM["reachable_in_ricon_graph"] = [ricon_path_exists(a, b, skip_direct=False) for a, b in zip(MM.FROM_NODE, MM.TO_NODE)]
MM["from_has_outgoing"] = MM.FROM_NODE.isin(R.FROM_NODE)
MM["to_node_type"] = [N.at[b, "POINTTYPE"] for b in MM.TO_NODE]
MM.to_csv(os.path.join(RES, "v3_missing_edges.csv"), index=False)
print("\nMISSING main:", MM[MM.kind == "main"].groupby(["colocated", "reachable_in_ricon_graph", "from_has_outgoing"]).size().to_dict())
print("MISSING divergence:", MM[MM.kind == "divergence"].groupby(["reachable_in_ricon_graph", "from_has_outgoing"]).size().to_dict())
print(MM[(MM.kind == "main") & (~MM.colocated) & (~MM.reachable_in_ricon_graph)].head(20).to_string())
