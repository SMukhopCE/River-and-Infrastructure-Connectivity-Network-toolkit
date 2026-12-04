"""
Step A3 (v2 plan): build the QGIS review package for the side-channel (divergence) connections.

Definition (identical to v3_edges.py, so the counts match the validation):
  For node X on flowline c: walk the main path (DnHydroseq) to X's main-path neighbour.
  For every flowline p on that stretch with a side channel (DnMinorHyd != 0), follow the side
  channel and then its main path to the first flowline carrying a RICON node; take that
  flowline's most upstream node f. If f differs from the main-path neighbour, (X -> f) is an
  expected side-channel connection.
Expected pairs: 227 = 116 already in RICON + 111 missing (the review candidates).

Outputs (validation/divergence_review/):
  expected_divergence_pairs.csv   all 227 pairs, with in_ricon flag (test target for A5)
  divergence_review.csv           the 111 missing pairs, one row each, blank decision columns
  divergence_edges.gpkg           layers dv_nodes, dv_main_route, dv_side_route (WGS 84)
"""
import sys, shutil
from collections import defaultdict
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob

OUT = os.path.join(VAL, "divergence_review")
os.makedirs(OUT, exist_ok=True)

fl = load_flowlines()
nodes = load_nodes()
edges = load_edges()
hs2c = dict(zip(fl.HYDROSEQ, fl.COMID))
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNMINORHYD)}
LEN = dict(zip(fl.COMID, fl.LENGTHKM))
DIV = dict(zip(fl.COMID, fl.DIVERGENCE))
GNIS = dict(zip(fl.COMID, fl.GNIS_NAME))
N = nodes.set_index("IDS")
on_c = defaultdict(list)
# stable sort: exact ties keep the node table's row order, as dplyr::arrange() does in create_network()
for _, r in nodes.sort_values("DIST_FROMHWKM", kind="stable").iterrows():
    on_c[r.COMID].append(r.IDS)


def first_node_on(c, after=None):
    lst = on_c.get(c, [])
    if after is None:
        return lst[0] if lst else None
    i = lst.index(after)
    return lst[i + 1] if i + 1 < len(lst) else None


def walk_main(c, maxsteps=100000):
    k = 0
    c = DN.get(c, 0)
    while c and k < maxsteps:
        yield c
        c = DN.get(c, 0); k += 1


def expected(nid):
    """main-path neighbour, main path (COMIDs), and side candidates with their routes."""
    c = N.at[nid, "COMID"]
    nxt = first_node_on(c, after=nid)
    if nxt is not None:
        main, path = nxt, [c]
    else:
        main, path = None, [c]
        for d in walk_main(c):
            path.append(d)
            f = first_node_on(d)
            if f is not None:
                main = f; break
    cands = {}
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
        if f is not None and f != main and f not in cands:
            cands[f] = dict(split=p, side_start=m, route=path[:k + 1] + side)
    return main, path, cands


def on_main_downstream(nid, target):
    """True if target's flowline is on the main path downstream of nid (i.e. the side channel is a bypass)."""
    c, tc = N.at[nid, "COMID"], N.at[target, "COMID"]
    if c == tc:
        return True
    return any(d == tc for d in walk_main(c))


ricon = set(zip(edges.FROM_NODE, edges.TO_NODE))
exp_rows, rev_rows, main_routes, side_routes = [], [], {}, {}
for nid in nodes.IDS:
    main, path, cands = expected(nid)
    for f, info in cands.items():
        in_r = (nid, f) in ricon
        exp_rows.append(dict(FROM_NODE=nid, TO_NODE=f, SPLIT_COMID=info["split"],
                             TO_ON_SIDE_CHANNEL=int(DIV.get(N.at[f, "COMID"], 0) == 2), in_ricon=in_r))
        if in_r:
            continue
        route = info["route"]
        mid = route[1:-1]
        side_km = N.at[nid, "DISTTONODE"] / 1000 + sum(LEN[x] for x in mid) + N.at[f, "DISTFROMNODE"] / 1000
        x1, y1, x2, y2 = N.at[nid, "LONGITUDE"], N.at[nid, "LATITUDE"], N.at[f, "LONGITUDE"], N.at[f, "LATITUDE"]
        dx = (x2 - x1) * 111.32 * np.cos(np.radians((y1 + y2) / 2)); dy = (y2 - y1) * 110.57
        rev_rows.append(dict(
            FROM_NODE=nid, FROM_NAME=N.at[nid, "NAME"], FROM_TYPE=N.at[nid, "POINTTYPE"],
            TO_NODE=f, TO_NAME=N.at[f, "NAME"], TO_TYPE=N.at[f, "POINTTYPE"],
            MAIN_NEXT_NODE=main or "", MAIN_NEXT_NAME=N.at[main, "NAME"] if main else "",
            SPLIT_COMID=info["split"], SIDE_START_COMID=info["side_start"],
            SIDE_START_NAME=GNIS.get(info["side_start"], "") if isinstance(GNIS.get(info["side_start"], ""), str) else "",
            TO_COMID=N.at[f, "COMID"], TO_ON_SIDE_CHANNEL=int(DIV.get(N.at[f, "COMID"], 0) == 2),
            TO_ALSO_ON_MAIN_PATH=int(on_main_downstream(nid, f)),
            side_route_km=round(side_km, 3), straight_km=round(float(np.hypot(dx, dy)), 3),
            n_side_flowlines=len(route)))
        key = (nid, f)
        main_routes[key] = path
        side_routes[key] = route

E = pd.DataFrame(exp_rows).sort_values(["FROM_NODE", "TO_NODE"])
E.to_csv(os.path.join(OUT, "expected_divergence_pairs.csv"), index=False)
Rv = pd.DataFrame(rev_rows).sort_values(["TO_NODE", "FROM_NODE"]).reset_index(drop=True)
Rv.insert(0, "candidate_id", [f"DV{i+1:03d}" for i in range(len(Rv))])
Rv["pattern"] = np.where(Rv.TO_ALSO_ON_MAIN_PATH == 1, "bypass (TO is also downstream on the main channel)",
                         np.where(Rv.TO_ON_SIDE_CHANNEL == 1, "TO sits on the side channel",
                                  "TO only reachable through the side channel"))
for col in ["decision_add_skip_resnap_unsure", "resnap_to_channel", "note"]:
    Rv[col] = ""
Rv.to_csv(os.path.join(OUT, "divergence_review.csv"), index=False)

# geometry
key_by_id = {(r.FROM_NODE, r.TO_NODE): r.candidate_id for r in Rv.itertuples()}
need = set(c for v in main_routes.values() for c in v) | set(c for v in side_routes.values() for c in v)
com, _ = read_dbf_columns(FL_DBF, {"ComID"})
geom = {}
for c, parts in zip(com.ComID.astype(int), iter_shp_geometries(FL_SHP)):
    if c in need:
        geom[c] = parts

tmp = os.path.join(os.path.expanduser("~"), "divergence_edges_tmp.gpkg")   # SQLite needs a local disk
g = GeoPackageWriter(tmp, overwrite=True)
g.create_layer("dv_nodes", "POINT", 4326, [("candidate_id", "TEXT"), ("role", "TEXT"), ("IDS", "TEXT"),
                                             ("NAME", "TEXT"), ("POINTTYPE", "TEXT")])
rows, xs, ys = [], [], []
for r in Rv.itertuples():
    for role, nid in (("from", r.FROM_NODE), ("to_candidate", r.TO_NODE), ("main_next", r.MAIN_NEXT_NODE)):
        if not nid:
            continue
        x, y = float(N.at[nid, "LONGITUDE"]), float(N.at[nid, "LATITUDE"])
        xs.append(x); ys.append(y)
        rows.append((point_blob(x, y, 4326), r.candidate_id, role, nid, N.at[nid, "NAME"], N.at[nid, "POINTTYPE"]))
g.insert_rows("dv_nodes", ["candidate_id", "role", "IDS", "NAME", "POINTTYPE"], rows)
g.update_extent("dv_nodes", min(xs), min(ys), max(xs), max(ys))
for layer, sets in (("dv_main_route", main_routes), ("dv_side_route", side_routes)):
    g.create_layer(layer, "LINESTRING", 4326, [("candidate_id", "TEXT"), ("COMID", "INTEGER"),
                                               ("LENGTHKM", "REAL"), ("DIVERGENCE", "INTEGER")])
    rows, bx = [], []
    for key, cs in sets.items():
        cid = key_by_id[key]
        for c in cs:
            for part in geom.get(c, []):
                if len(part) >= 2:
                    rows.append((linestring_blob(part, 4326), cid, int(c), float(LEN[c]), int(DIV.get(c, 0))))
                    bx.extend(part)
    g.insert_rows(layer, ["candidate_id", "COMID", "LENGTHKM", "DIVERGENCE"], rows)
    g.update_extent(layer, min(p[0] for p in bx), min(p[1] for p in bx), max(p[0] for p in bx), max(p[1] for p in bx))
g.close()
shutil.copyfile(tmp, os.path.join(OUT, "divergence_edges.gpkg"))

print("expected pairs:", len(E), "| in RICON:", int(E.in_ricon.sum()), "| missing (candidates):", len(Rv))
print("candidates: FROM nodes", Rv.FROM_NODE.nunique(), "| TO nodes", Rv.TO_NODE.nunique(),
      "| TO on side channel", int(Rv.TO_ON_SIDE_CHANNEL.sum()))
print(Rv.pattern.value_counts().to_dict())
print("flowlines needed", len(need), "| geometry found", len(geom))
