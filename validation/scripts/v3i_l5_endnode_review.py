"""
v3i_l5_endnode_review.py -- review package for two open calls (Oct 17, 2026):

  L5: the 17 trial edges that reach their TO node only through side channels but are typed `main`
      (topology_class adjacent_divergence, EDGE_TYPE main, in the current trial EdgeList_v2_trial_dv005.csv);
  End nodes: Point.20, Point.271, Point.1060, Point.09483000, which lost their only downstream edge in the
      isolated-start drop but keep an upstream neighbour (in neither terminal_nodes nor isolated_nodes).

Writes validation/l5_endnode_review/: l5_endnode_review.gpkg (5 layers), l5_endnode_review.csv (sheet).
Refuses to overwrite the sheet if any decision is filled in.
Run from validation/scripts/.
"""
import sys, shutil
from collections import defaultdict, deque
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob

OUT = os.path.join(VAL, "l5_endnode_review"); os.makedirs(OUT, exist_ok=True)
SHEET = os.path.join(OUT, "l5_endnode_review.csv")
if os.path.exists(SHEET) and pd.read_csv(SHEET, dtype=str).decision.notna().any():
    sys.exit("l5_endnode_review.csv already has answers; not overwriting.")

fl = load_flowlines()
hs2c = dict(zip(fl.HYDROSEQ, fl.COMID))
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNMINORHYD)}
LEN = dict(zip(fl.COMID, fl.LENGTHKM)); DIV = dict(zip(fl.COMID, fl.DIVERGENCE)); GNIS = dict(zip(fl.COMID, fl.GNIS_NAME))
nodes = pd.read_csv(os.path.join(VAL, "trial", "nodes_v2.csv"))
N = nodes.set_index("IDS")
on_c = defaultdict(list)
for _, r in nodes.sort_values("DIST_FROMHWKM", kind="stable").iterrows():
    on_c[r.COMID].append(r.IDS)
T = pd.read_csv(os.path.join(VAL, "trial", "EdgeList_v2_trial_dv005.csv"))
F = pd.read_csv(os.path.join(VAL, "results_trial_dv005", "v3_edges_final.csv"), low_memory=False)
M = T.merge(F[["FROM_NODE", "TO_NODE", "topology_class", "reach_class"]], on=["FROM_NODE", "TO_NODE"], how="left")
L5 = M[(M.topology_class == "adjacent_divergence") & (M.EDGE_TYPE == "main")].reset_index(drop=True)
assert len(L5) == 17, len(L5)


def name(n): return str(N.at[n, "NAME"])
def comid(n): return int(N.at[n, "COMID"])


def main_route(fc, tc):
    p, c = [fc], fc
    while True:
        c = DN.get(c, 0)
        if not c: return None
        p.append(c)
        if c == tc: return p


def bfs(fc, tc, avoid=frozenset()):
    prev, q = {fc: None}, deque([fc])
    while q:
        c = q.popleft()
        for d in (DN.get(c, 0), DNMIN.get(c, 0)):
            if d and d not in prev and (d == tc or d not in avoid):
                prev[d] = c
                if d == tc:
                    out = [d]
                    while prev[out[-1]] is not None: out.append(prev[out[-1]])
                    return out[::-1]
                q.append(d)
    return None


def length(a, b, route):
    return N.at[a, "DISTTONODE"] / 1000 + sum(LEN[x] for x in route[1:-1]) + N.at[b, "DISTFROMNODE"] / 1000


def side_steps(route):
    return sum(1 for x, y in zip(route, route[1:]) if DNMIN.get(x, 0) == y and DN.get(x, 0) != y)


def main_next(n):
    c = comid(n); lst = on_c[c]; i = lst.index(n)
    if i + 1 < len(lst): return lst[i + 1]
    while True:
        c = DN.get(c, 0)
        if not c: return None
        if on_c.get(c): return on_c[c][0]


node_comids = {c for c, v in on_c.items() if v}
rows, routes = [], {}
for i, r in L5.iterrows():
    rid = f"L{i + 1:02d}"
    fc, tc = comid(r.FROM_NODE), comid(r.TO_NODE)
    cur = main_route(fc, tc) or bfs(fc, tc)
    side = bfs(fc, tc, avoid=frozenset(node_comids - {fc, tc}))
    cur_km = length(r.FROM_NODE, r.TO_NODE, cur)
    assert abs(cur_km - r.EDGE_LENGTHKM) < 0.01, (rid, cur_km, r.EDGE_LENGTHKM)   # same rule as create_edges()
    mn = main_next(r.FROM_NODE)
    routes[rid] = (cur, side)
    rows.append(dict(review_id=rid, kind="L5 side-channel edge typed main", FROM_NODE=r.FROM_NODE, FROM_NAME=name(r.FROM_NODE),
                     TO_NODE=r.TO_NODE, TO_NAME=name(r.TO_NODE), reach_class=r.reach_class,
                     main_next_node=mn or "", main_next_name=name(mn) if mn else "",
                     current_km=round(cur_km, 3), current_side_steps=side_steps(cur),
                     side_route_km=round(length(r.FROM_NODE, r.TO_NODE, side), 3) if side else "",
                     side_route_steps=side_steps(side) if side else "",
                     dropped_edge="", upstream_nodes="", decision="", note=""))

# ---- end nodes
v1 = pd.read_csv(os.path.join(ROOT, "EdgeList.csv"))
pend = pd.read_csv(os.path.join(VAL, "pending_edits.csv"), dtype=str, keep_default_na=False)
ENDS = ["Point.20", "Point.271", "Point.1060", "Point.09483000"]
term = set(pd.read_csv(os.path.join(VAL, "trial", "terminal_nodes_v2_trial_dv005.csv")).IDS)
for j, n in enumerate(ENDS):
    assert n not in set(T.FROM_NODE) and n in set(T.TO_NODE) and n not in term, n
    drop = v1[v1.FROM_NODE == n]
    to = drop.TO_NODE.iloc[0]
    reason = pend[(pend.action == "drop_edge") & (pend.FROM_NODE == n)].reason.iloc[0]
    ups = T[T.TO_NODE == n].FROM_NODE.tolist()
    rows.append(dict(review_id=f"E{j + 1}", kind="end node", FROM_NODE=n, FROM_NAME=name(n), TO_NODE=to, TO_NAME=name(to),
                     reach_class="", main_next_node="", main_next_name="", current_km="",
                     current_side_steps="", side_route_km="", side_route_steps="",
                     dropped_edge=f"{n} -> {to}, {drop.EDGE_LENGTHKM.iloc[0]:.3f} km in v1 ({reason})",
                     upstream_nodes="; ".join(f"{u} {name(u)}" for u in ups), decision="", note=""))
    routes[f"E{j + 1}"] = ([comid(n)], None)

S = pd.DataFrame(rows)
S.to_csv(SHEET, index=False)

# ---- geometry
need = {c for cur, side in routes.values() for c in (cur or []) + (side or [])}
com, _ = read_dbf_columns(FL_DBF, {"ComID"})
geom = {}
for c, parts in zip(com.ComID.astype(int), iter_shp_geometries(FL_SHP)):
    if c in need: geom[c] = parts
tmp = os.path.join(os.path.expanduser("~"), "l5_endnode_review_tmp.gpkg")
g = GeoPackageWriter(tmp, overwrite=True)
fields = [("review_id", "TEXT"), ("role", "TEXT"), ("IDS", "TEXT"), ("NAME", "TEXT"), ("POINTTYPE", "TEXT")]
g.create_layer("rv_nodes", "POINT", 4326, fields)
pts, xs, ys = [], [], []
def addpt(rid, role, n):
    x, y = float(N.at[n, "LONGITUDE"]), float(N.at[n, "LATITUDE"]); xs.append(x); ys.append(y)
    pts.append((point_blob(x, y, 4326), rid, role, n, name(n), str(N.at[n, "POINTTYPE"])))
for r in S.itertuples():
    if r.kind == "end node":
        addpt(r.review_id, "end_node", r.FROM_NODE); addpt(r.review_id, "dropped_to", r.TO_NODE)
        for u in r.upstream_nodes.split("; "):
            addpt(r.review_id, "upstream", u.split(" ")[0])
    else:
        addpt(r.review_id, "from", r.FROM_NODE); addpt(r.review_id, "to", r.TO_NODE)
        if r.main_next_node and r.main_next_node != r.TO_NODE: addpt(r.review_id, "main_next", r.main_next_node)
g.insert_rows("rv_nodes", [f[0] for f in fields], pts)
g.update_extent("rv_nodes", min(xs), min(ys), max(xs), max(ys))
ef = [("review_id", "TEXT"), ("kind", "TEXT"), ("FROM_NODE", "TEXT"), ("TO_NODE", "TEXT"), ("km", "REAL")]
g.create_layer("rv_edges", "LINESTRING", 4326, ef)
er = []
def line(a, b): return [(float(N.at[a, "LONGITUDE"]), float(N.at[a, "LATITUDE"])), (float(N.at[b, "LONGITUDE"]), float(N.at[b, "LATITUDE"]))]
for r in S.itertuples():
    if r.kind == "end node":
        er.append((linestring_blob(line(r.FROM_NODE, r.TO_NODE), 4326), r.review_id, "dropped (v1)", r.FROM_NODE, r.TO_NODE, None))
        for u in r.upstream_nodes.split("; "):
            u = u.split(" ")[0]; km = float(T[(T.FROM_NODE == u) & (T.TO_NODE == r.FROM_NODE)].EDGE_LENGTHKM.iloc[0])
            er.append((linestring_blob(line(u, r.FROM_NODE), 4326), r.review_id, "incoming (v2)", u, r.FROM_NODE, km))
    else:
        er.append((linestring_blob(line(r.FROM_NODE, r.TO_NODE), 4326), r.review_id, "L5 edge", r.FROM_NODE, r.TO_NODE, float(r.current_km)))
g.insert_rows("rv_edges", [f[0] for f in ef], er)
g.update_extent("rv_edges", min(xs), min(ys), max(xs), max(ys))
rf = [("review_id", "TEXT"), ("COMID", "INTEGER"), ("GNIS_NAME", "TEXT"), ("LENGTHKM", "REAL"), ("DIVERGENCE", "INTEGER")]
for layer, k in (("rv_current_route", 0), ("rv_side_route", 1)):
    g.create_layer(layer, "LINESTRING", 4326, rf)
    rr, bx = [], []
    for rid, pair in routes.items():
        cs = pair[k]
        for c in cs or []:
            for part in geom.get(c, []):
                if len(part) >= 2:
                    rr.append((linestring_blob(part, 4326), rid, int(c), str(GNIS.get(c) or ""), float(LEN[c]), int(DIV.get(c, 0)))); bx.extend(part)
    g.insert_rows(layer, [f[0] for f in rf], rr)
    if bx: g.update_extent(layer, min(p[0] for p in bx), min(p[1] for p in bx), max(p[0] for p in bx), max(p[1] for p in bx))
g.close()
shutil.copyfile(tmp, os.path.join(OUT, "l5_endnode_review.gpkg")); os.remove(tmp)

L = S[S.kind != "end node"]
print("L5 edges:", len(L), "| reach_class:", L.reach_class.value_counts().to_dict())
print("side route found:", int((L.side_route_km != "").sum()), "| with >=1 side-channel step:", int((pd.to_numeric(L.side_route_steps, errors='coerce') >= 1).sum()))
print(L[["review_id", "FROM_NODE", "TO_NODE", "reach_class", "current_km", "current_side_steps", "side_route_km", "side_route_steps"]].to_string(index=False))
print(S[S.kind == "end node"][["review_id", "FROM_NODE", "dropped_edge", "upstream_nodes"]].to_string(index=False))
print("flowlines needed", len(need), "| geometry found", len(geom))
