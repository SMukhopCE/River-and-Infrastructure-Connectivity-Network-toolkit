"""
v3j_missing_conn_review.py -- review package for the 4 main-path connections still missing after the step-5 fix
(Nov 24, 2026; trial validation/trial/trial_step5/, commit bdf6aa4).

Input: trial_step5/results_trial_step5/v3_missing_edges.csv (kind == main), the trial edge list and nodes.
For each missing pair M1..M4 it shows: the expected edge, the flowlines of its route along the main path, what the
FROM node links to now (current outgoing edges and their routes) and what reaches the TO node now (current incoming
edges and their routes).

Writes validation/missing_conn_review/: missing_conn_review.gpkg (4 layers), missing_conn_review.csv (sheet), README.md.
Refuses to overwrite the sheet if any decision is filled in. Run from validation/scripts/.
"""
import sys, shutil
from collections import defaultdict, deque
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob

TR = os.path.join(VAL, "trial", "trial_step5")
OUT = os.path.join(VAL, "missing_conn_review"); os.makedirs(OUT, exist_ok=True)
SHEET = os.path.join(OUT, "missing_conn_review.csv")
if os.path.exists(SHEET) and pd.read_csv(SHEET, dtype=str).decision.notna().any():
    sys.exit("missing_conn_review.csv already has answers; not overwriting.")

fl = load_flowlines()
hs2c = dict(zip(fl.HYDROSEQ, fl.COMID))
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNMINORHYD)}
LEN = dict(zip(fl.COMID, fl.LENGTHKM)); DIV = dict(zip(fl.COMID, fl.DIVERGENCE)); GNIS = dict(zip(fl.COMID, fl.GNIS_NAME))
LP = dict(zip(fl.COMID, fl.LEVELPATHI))
nodes = pd.read_csv(os.path.join(TR, "nodes_v2_step5.csv"))
N = nodes.set_index("IDS")
T = pd.read_csv(os.path.join(TR, "EdgeList_v2_trial_step5.csv"))
MISS = pd.read_csv(os.path.join(TR, "results_trial_step5", "v3_missing_edges.csv"))
MISS = MISS[MISS.kind == "main"].reset_index(drop=True)
assert len(MISS) == 4, len(MISS)
term = set(pd.read_csv(os.path.join(TR, "terminal_nodes_v2_trial_step5.csv")).IDS)


def name(n): return str(N.at[n, "NAME"])
def comid(n): return int(N.at[n, "COMID"])


def route(fc, tc):
    """main path first; else any path allowing side channels (BFS)"""
    p, c = [fc], fc
    while True:
        c = DN.get(c, 0)
        if not c: break
        p.append(c)
        if c == tc: return p
    prev, q = {fc: None}, deque([fc])
    while q:
        c = q.popleft()
        for d in (DN.get(c, 0), DNMIN.get(c, 0)):
            if d and d not in prev:
                prev[d] = c
                if d == tc:
                    out = [d]
                    while prev[out[-1]] is not None: out.append(prev[out[-1]])
                    return out[::-1]
                q.append(d)
    return None


def km(a, b, r):
    if r is None: return None
    if len(r) == 1: return abs(N.at[a, "DISTTONODE"] - N.at[b, "DISTTONODE"]) / 1000
    return N.at[a, "DISTTONODE"] / 1000 + sum(LEN[x] for x in r[1:-1]) + N.at[b, "DISTFROMNODE"] / 1000


def side_steps(r):
    return sum(1 for x, y in zip(r, r[1:]) if DNMIN.get(x, 0) == y and DN.get(x, 0) != y) if r else ""


def nodes_on(r, a, b):
    """other RICON nodes on the route's flowlines (between a and b)"""
    if not r: return []
    s = set(r); out = []
    for n, row in N.iterrows():
        if n in (a, b) or int(row.COMID) not in s: continue
        c = int(row.COMID)
        if c == r[0] and row.DISTTONODE >= N.at[a, "DISTTONODE"]: continue   # upstream of a on its flowline
        if c == r[-1] and row.DISTTONODE <= N.at[b, "DISTTONODE"]: continue  # downstream of b
        out.append(n)
    return out


rows, routes, pts, edges = [], defaultdict(list), [], []
for i, m in MISS.iterrows():
    rid = f"M{i + 1}"; a, b = m.FROM_NODE, m.TO_NODE
    r = route(comid(a), comid(b)); exp = km(a, b, r)
    routes[rid].append(("expected", r))
    between = nodes_on(r, a, b)
    outs = T[T.FROM_NODE == a]; ins = T[T.TO_NODE == b]
    for e in outs.itertuples(): routes[rid].append(("from_now", route(comid(a), comid(e.TO_NODE))))
    for e in ins.itertuples(): routes[rid].append(("to_now", route(comid(e.FROM_NODE), comid(b))))
    rows.append(dict(
        review_id=rid, FROM_NODE=a, FROM_NAME=name(a), FROM_TYPE=N.at[a, "POINTTYPE"],
        TO_NODE=b, TO_NAME=name(b), TO_TYPE=N.at[b, "POINTTYPE"],
        FROM_COMID=comid(a), TO_COMID=comid(b), same_levelpath=LP.get(comid(a)) == LP.get(comid(b)),
        expected_km=round(exp, 3) if exp is not None else "", route_flowlines=len(r) if r else "",
        route_side_steps=side_steps(r), route_names="; ".join(sorted({str(GNIS.get(c)) for c in (r or []) if GNIS.get(c) and str(GNIS.get(c)) != 'nan'})),
        nodes_between="; ".join(f"{n} {name(n)}" for n in between),
        from_links_now="; ".join(f"{e.TO_NODE} {e.TO_NODE_NAME} ({e.EDGE_LENGTHKM:.2f} km, {e.EDGE_TYPE})" for e in outs.itertuples()) or "none",
        to_reached_now_from="; ".join(f"{e.FROM_NODE} {e.FROM_NODE_NAME} ({e.EDGE_LENGTHKM:.2f} km, {e.EDGE_TYPE})" for e in ins.itertuples()) or "none",
        to_is_terminal=b in term, decision="", note=""))
    def addpt(role, n):
        pts.append((point_blob(float(N.at[n, "LONGITUDE"]), float(N.at[n, "LATITUDE"]), 4326), rid, role, n, name(n), str(N.at[n, "POINTTYPE"])))
    addpt("from", a); addpt("to", b)
    for n in between: addpt("between", n)
    for e in outs.itertuples(): addpt("from_links_to", e.TO_NODE)
    for e in ins.itertuples():
        if e.FROM_NODE != a: addpt("reaches_to_from", e.FROM_NODE)
    def line(x, y): return [(float(N.at[x, "LONGITUDE"]), float(N.at[x, "LATITUDE"])), (float(N.at[y, "LONGITUDE"]), float(N.at[y, "LATITUDE"]))]
    edges.append((linestring_blob(line(a, b), 4326), rid, "missing (proposed)", a, b, round(exp, 3) if exp is not None else None, "main"))
    for e in outs.itertuples(): edges.append((linestring_blob(line(a, e.TO_NODE), 4326), rid, "FROM node now", a, e.TO_NODE, float(e.EDGE_LENGTHKM), e.EDGE_TYPE))
    for e in ins.itertuples():
        if e.FROM_NODE != a: edges.append((linestring_blob(line(e.FROM_NODE, b), 4326), rid, "TO node now", e.FROM_NODE, b, float(e.EDGE_LENGTHKM), e.EDGE_TYPE))

S = pd.DataFrame(rows); S.to_csv(SHEET, index=False)

need = {c for lst in routes.values() for _, r in lst for c in (r or [])}
com, _ = read_dbf_columns(FL_DBF, {"ComID"})
geom = {}
for c, parts in zip(com.ComID.astype(int), iter_shp_geometries(FL_SHP)):
    if c in need: geom[c] = parts
tmp = os.path.join(os.path.expanduser("~"), "missing_conn_review_tmp.gpkg")
g = GeoPackageWriter(tmp, overwrite=True)
nf = [("review_id", "TEXT"), ("role", "TEXT"), ("IDS", "TEXT"), ("NAME", "TEXT"), ("POINTTYPE", "TEXT")]
g.create_layer("mc_nodes", "POINT", 4326, nf); g.insert_rows("mc_nodes", [f[0] for f in nf], pts)
xs = [float(N.at[p[3], "LONGITUDE"]) for p in pts]; ys = [float(N.at[p[3], "LATITUDE"]) for p in pts]
g.update_extent("mc_nodes", min(xs), min(ys), max(xs), max(ys))
ef = [("review_id", "TEXT"), ("kind", "TEXT"), ("FROM_NODE", "TEXT"), ("TO_NODE", "TEXT"), ("km", "REAL"), ("EDGE_TYPE", "TEXT")]
g.create_layer("mc_edges", "LINESTRING", 4326, ef); g.insert_rows("mc_edges", [f[0] for f in ef], edges)
g.update_extent("mc_edges", min(xs), min(ys), max(xs), max(ys))
rf = [("review_id", "TEXT"), ("COMID", "INTEGER"), ("GNIS_NAME", "TEXT"), ("LENGTHKM", "REAL"), ("DIVERGENCE", "INTEGER"), ("LEVELPATHI", "INTEGER")]
for layer, kinds in (("mc_expected_route", {"expected"}), ("mc_current_routes", {"from_now", "to_now"})):
    g.create_layer(layer, "LINESTRING", 4326, rf); rr, bx, seen = [], [], set()
    for rid, lst in routes.items():
        for k, r in lst:
            if k not in kinds: continue
            for c in r or []:
                if (rid, c) in seen: continue
                seen.add((rid, c))
                for part in geom.get(c, []):
                    if len(part) >= 2:
                        rr.append((linestring_blob(part, 4326), rid, int(c), str(GNIS.get(c) or ""), float(LEN[c]), int(DIV.get(c, 0)), int(LP.get(c, 0)))); bx.extend(part)
    g.insert_rows(layer, [f[0] for f in rf], rr)
    if bx: g.update_extent(layer, min(p[0] for p in bx), min(p[1] for p in bx), max(p[0] for p in bx), max(p[1] for p in bx))
g.close()
shutil.copyfile(tmp, os.path.join(OUT, "missing_conn_review.gpkg")); os.remove(tmp)
pd.set_option("display.width", 250); pd.set_option("display.max_colwidth", 90)
print(S.drop(columns=["decision", "note"]).T.to_string())
print("flowlines needed", len(need), "| geometry found", len(geom))
