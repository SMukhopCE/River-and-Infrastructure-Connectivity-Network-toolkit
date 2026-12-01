"""
Task 3.5: build the QGIS spot-check package for 50 sampled edges.
Sample (seed 20260924):
  25 edges: random, stratified by RICON length quartile (the plan's design)
  25 edges: targeted at flagged cases, so the eye check can confirm or reject each diagnosis
      12 length disagreements (confluence edges, 6 too long / 6 too short)
       4 confluence edges within tolerance (controls)
       4 skip edges, 5 isolated-from edges
Outputs (validation/spotcheck/):
  spotcheck_edges.gpkg  layers: sc_nodes (points), sc_route (flowlines on the reference route),
                        sc_ricon_extra (flowlines RICON counted that are not on the route)
  spotcheck_sheet.csv   one row per edge, blank columns to fill in
"""
import io, contextlib, sys
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob
with contextlib.redirect_stdout(io.StringIO()):
    import v3c_length_mechanism as m

rng = np.random.default_rng(20260924)
R = pd.read_csv(os.path.join(RES, "v3_edges_final.csv"))
N = load_nodes().set_index("IDS")
R["len_q"] = pd.qcut(R.EDGE_LENGTHKM.rank(method="first"), 4, labels=["Q1", "Q2", "Q3", "Q4"])
pick = []
def take(df, k, why):
    df = df[~df.index.isin([p[0] for p in pick])]
    idx = rng.choice(df.index, size=min(k, len(df)), replace=False)
    pick.extend((i, why) for i in idx)
for q, k in zip(["Q1", "Q2", "Q3", "Q4"], [6, 6, 6, 7]):
    take(R[R.len_q == q], k, f"random_{q}")
cf = R[R.ricon_branch == "diff_levelpath"]
take(cf[(~cf.length_ok) & (cf.diff_km > 0)], 6, "confluence_too_long")
take(cf[(~cf.length_ok) & (cf.diff_km < 0) & cf.ref_len_km.notna()], 6, "confluence_too_short")
take(cf[cf.length_ok], 4, "confluence_ok_control")
take(R[R.topology_class == "skip"], 4, "skip_edge")
take(R[R.topology_class == "isolated_from"], 5, "isolated_from")
S = R.loc[[p[0] for p in pick]].copy()
S["sample_reason"] = [p[1] for p in pick]
S.insert(0, "sample_id", [f"SC{i+1:02d}" for i in range(len(S))])

# flowline sets per sampled edge
route_sets, extra_sets = {}, {}
for r in S.itertuples():
    p = m.route(r.FROM_COMID, r.TO_COMID)
    route_sets[r.sample_id] = p or []
    L, br, btw = m.rep.ricon_len(r.FROM_NODE, r.TO_NODE)
    extra_sets[r.sample_id] = [c for c in btw if c not in set(p or [])]
need = set(c for v in route_sets.values() for c in v) | set(c for v in extra_sets.values() for c in v)

# stream geometries, keep only needed COMIDs (DBF and SHP share record order)
com, _ = read_dbf_columns(FL_DBF, {"ComID"})
geom = {}
for c, parts in zip(com.ComID.astype(int), iter_shp_geometries(FL_SHP)):
    if c in need:
        geom[c] = parts

final_out = os.path.join(VAL, "spotcheck", "spotcheck_edges.gpkg")
out = os.path.join(os.path.expanduser("~"), "spotcheck_edges_tmp.gpkg")   # SQLite needs a local disk; copied below
g = GeoPackageWriter(out, overwrite=True)
g.create_layer("sc_nodes", "POINT", 4326, [("sample_id", "TEXT"), ("role", "TEXT"), ("IDS", "TEXT"), ("NAME", "TEXT"), ("POINTTYPE", "TEXT")])
rows, xs, ys = [], [], []
for r in S.itertuples():
    for role, nid in (("from", r.FROM_NODE), ("to", r.TO_NODE)):
        x, y = float(N.at[nid, "LONGITUDE"]), float(N.at[nid, "LATITUDE"])
        xs.append(x); ys.append(y)
        rows.append((point_blob(x, y, 4326), r.sample_id, role, nid, N.at[nid, "NAME"], N.at[nid, "POINTTYPE"]))
g.insert_rows("sc_nodes", ["sample_id", "role", "IDS", "NAME", "POINTTYPE"], rows)
g.update_extent("sc_nodes", min(xs), min(ys), max(xs), max(ys))
for layer, sets in (("sc_route", route_sets), ("sc_ricon_extra", extra_sets)):
    g.create_layer(layer, "LINESTRING", 4326, [("sample_id", "TEXT"), ("COMID", "INTEGER"), ("LENGTHKM", "REAL")])
    rows, bx = [], []
    L = m.LEN
    for sid, cs in sets.items():
        for c in cs:
            for part in geom.get(c, []):
                if len(part) >= 2:
                    rows.append((linestring_blob(part, 4326), sid, int(c), float(L[c])))
                    bx.extend(part)
    g.insert_rows(layer, ["sample_id", "COMID", "LENGTHKM"], rows)
    if bx:
        g.update_extent(layer, min(p[0] for p in bx), min(p[1] for p in bx), max(p[0] for p in bx), max(p[1] for p in bx))
g.close()
import shutil; shutil.copyfile(out, final_out)

sheet = S[["sample_id", "sample_reason", "FROM_NODE", "TO_NODE", "FROM_TYPE", "TO_TYPE", "EDGE_LENGTHKM",
           "ref_len_km", "straight_km", "ricon_branch", "topology_class", "reach_class", "bypassed_nodes"]].copy()
sheet.insert(4, "FROM_NAME", [N.at[x, "NAME"] for x in sheet.FROM_NODE])
sheet.insert(5, "TO_NAME", [N.at[x, "NAME"] for x in sheet.TO_NODE])
sheet["n_route_flowlines"] = [len(route_sets[s]) for s in sheet.sample_id]
sheet["n_ricon_extra_flowlines"] = [len(extra_sets[s]) for s in sheet.sample_id]
for col in ["Q1_route_follows_river_Y_N", "Q2_TO_is_next_node_downstream_Y_N", "Q3_which_length_is_right_RICON_REF_NEITHER", "notes"]:
    sheet[col] = ""
sheet.round(3).to_csv(os.path.join(VAL, "spotcheck", "spotcheck_sheet.csv"), index=False)
print(sheet.sample_reason.value_counts().to_dict(), "flowlines:", len(need), "found geom:", len(geom))
