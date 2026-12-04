"""
v2_dam_resnap_targets.py -- propose re-snap target flowlines for the 5 flagged dams whose audit note asks for a
re-snap without naming a COMID (Nov 25, 2026): DA003, DA009, DA017, DA040, DA048.

Rule per dam (from Shana's audit notes):
  DA003 Painted Rock Dam   reference = GDAT dam point; target = the largest flowline (ARBOLATESU, not a Connector)
                           within 0.5 km of the GDAT point or the current NID point (the Gila is 1.25 km from the GDAT
                           point but 0.2 km from the NID point)
  DA009 BOR Soldier Creek  reference = current NID point (9.7 km from RICON's point); same rule
  DA017 Old Dillon         reference = GDAT dam point ("GDAT dam"); same rule. NB the GDAT match is Dillon Dam, which
                           is already RICON node Point.827 (CO00875) on the same Blue River flowline
  DA040 Senator Wash       "one flowline too far downstream": the upstream neighbour of RICON's flowline nearest the
                           current NID point; the nearest flowline to the NID point is listed too (Senator Wash itself)
  DA048 Eden West Dike     "one flowline upstream, towards the NID point": upstream neighbour nearest the NID point
Every flowline within 1.5 km of the reference point is listed as a candidate with its distance, so the choice can
be changed. Distances are planar (local equirectangular), fine at this scale.

Writes validation/dam_resnap_review/: resnap_candidates.csv (one row per candidate, `proposed` = True for the pick,
`decision` column for Shana) and dam_resnap_review.gpkg. Run from validation/scripts/.
"""
import sys, math, shutil, sqlite3, struct
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob

OUT = os.path.join(VAL, "dam_resnap_review"); os.makedirs(OUT, exist_ok=True)
SHEET = os.path.join(OUT, "resnap_candidates.csv")
if os.path.exists(SHEET) and pd.read_csv(SHEET, dtype=str).decision.notna().any():
    sys.exit("resnap_candidates.csv already has answers; not overwriting.")
R_KM = 1.5

fl = load_flowlines().set_index("COMID")
hs2c = dict(zip(fl.HYDROSEQ, fl.index))
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.index, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.index, fl.DNMINORHYD)}
UP = {}
for src in (DN, DNMIN):
    for c, d in src.items():
        if d: UP.setdefault(d, []).append(c)   # upstream neighbours, by the main or the minor (side-channel) path
v = pd.read_csv(os.path.join(VAL, "results", "v2_dams.csv")).set_index("IDS")


def gpkg_points(path, table, idcol):
    c = sqlite3.connect(path); out = {}
    for fid, g in c.execute(f'select "{idcol}", geom from "{table}"'):
        flags = g[3]; env = {0: 0, 1: 32, 2: 48, 3: 48, 4: 64}[(flags >> 1) & 7]
        wkb = g[8 + env:]; bo = "<" if wkb[0] == 1 else ">"
        x, y = struct.unpack(bo + "dd", wkb[5:21]); out[fid] = (x, y)
    return out


gdat = gpkg_points(os.path.join(VAL, "00_reference", "gdat_crb.gpkg"), "gdat_dams", "Feature_ID")
DAMS = [("DA003", "Point.739", "gdat"), ("DA009", "Point.1032", "nid"), ("DA017", "Point.379", "gdat"),
        ("DA040", "Point.895", "upstream"), ("DA048", "Point.165", "upstream")]
refs = {}
for aid, n, kind in DAMS:
    r = v.loc[n]
    refs[aid] = dict(node=n, name=r.NAME, kind=kind, comid=int(r.COMID), dam=(r.LONGITUDE, r.LATITUDE),
                     nid=(r.nid_lon, r.nid_lat),
                     gdat=gdat.get(int(r.gdat_id)) if pd.notna(r.gdat_id) else None,
                     gdat_name=r.gdat_name if pd.notna(r.gdat_name) else "")
    refs[aid]["ref"] = refs[aid]["gdat"] if kind == "gdat" else refs[aid]["nid"]


def seg_dist_km(lon, lat, pts):
    kx, ky = 111.320 * math.cos(math.radians(lat)), 110.574; best = (1e9, lon, lat)
    for (x1, y1), (x2, y2) in zip(pts, pts[1:]):
        ax, ay = (x1 - lon) * kx, (y1 - lat) * ky; bx, by = (x2 - lon) * kx, (y2 - lat) * ky
        dx, dy = bx - ax, by - ay; L = dx * dx + dy * dy
        t = 0 if L == 0 else max(0, min(1, -(ax * dx + ay * dy) / L))
        px, py = ax + t * dx, ay + t * dy; d = math.hypot(px, py)
        if d < best[0]: best = (d, lon + px / kx, lat + py / ky)
    return best


want_ids = set()
for a in refs.values():
    want_ids.add(a["comid"]); want_ids.update(UP.get(a["comid"], []))
com, _ = read_dbf_columns(FL_DBF, {"ComID"})
geom = {}
boxes = [(a["ref"][0], a["ref"][1]) for a in refs.values()] + [a["dam"] for a in refs.values()]
for c, parts in zip(com.ComID.astype(int), iter_shp_geometries(FL_SHP)):
    pts = [p for part in parts for p in part]
    if not pts: continue
    near = any(abs(pts[0][0] - x) < 0.06 and abs(pts[0][1] - y) < 0.05 for x, y in boxes + [a["nid"] for a in refs.values()])
    if c in want_ids or near: geom[c] = pts

rows = []
for aid, a in refs.items():
    x, y = a["ref"]
    cands = {}
    for c, pts in geom.items():
        d, sx, sy = seg_dist_km(x, y, pts)
        dn_ = seg_dist_km(a["nid"][0], a["nid"][1], pts)[0]
        if d <= R_KM or dn_ <= 1.0 or c in UP.get(a["comid"], []) or c == a["comid"]:
            cands[c] = (d, sx, sy)
    ups = UP.get(a["comid"], [])
    if a["kind"] == "upstream":
        pick = min(ups, key=lambda c: cands[c][0]) if ups else None
    else:
        near = [c for c, t in cands.items()
                if min(t[0], seg_dist_km(a["nid"][0], a["nid"][1], geom[c])[0]) <= 0.5 and fl.at[c, "FTYPE"] != "Connector"]
        pick = max(near, key=lambda c: (fl.at[c, "ARBOLATESU"], -cands[c][0])) if near else None
    for c, (d, sx, sy) in sorted(cands.items(), key=lambda kv: kv[1][0]):
        role = "current" if c == a["comid"] else ("upstream of current" if c in ups else "near reference")
        rows.append(dict(audit_id=aid, IDS=a["node"], dam_name=a["name"], reference=a["kind"] if a["kind"] != "upstream" else "nid",
                         COMID=c, role=role, proposed=c == pick, dist_to_ref_km=round(d, 3),
                         dist_to_dam_km=round(seg_dist_km(a["dam"][0], a["dam"][1], geom[c])[0], 3),
                         dist_to_nid_km=round(seg_dist_km(a["nid"][0], a["nid"][1], geom[c])[0], 3),
                         GNIS_NAME=fl.at[c, "GNIS_NAME"] if pd.notna(fl.at[c, "GNIS_NAME"]) else "",
                         ARBOLATESU=fl.at[c, "ARBOLATESU"], TOTDASQKM=fl.at[c, "TOTDASQKM"], FTYPE=fl.at[c, "FTYPE"],
                         DIVERGENCE=int(fl.at[c, "DIVERGENCE"]), snap_lon=round(sx, 6), snap_lat=round(sy, 6),
                         decision="", note=""))
S = pd.DataFrame(rows); S.to_csv(SHEET, index=False)

tmp = os.path.join(os.path.expanduser("~"), "dam_resnap_review_tmp.gpkg")
g = GeoPackageWriter(tmp, overwrite=True)
pf = [("audit_id", "TEXT"), ("what", "TEXT"), ("label", "TEXT")]
g.create_layer("rs_points", "POINT", 4326, pf); pr, xs, ys = [], [], []
for aid, a in refs.items():
    for what, p, lab in (("RICON dam point", a["dam"], a["name"]), ("current NID point", a["nid"], a["name"]),
                         ("GDAT dam", a["gdat"], a["gdat_name"])):
        if p and not any(pd.isna(q) for q in p):
            pr.append((point_blob(float(p[0]), float(p[1]), 4326), aid, what, lab)); xs.append(p[0]); ys.append(p[1])
for r in S[S.proposed].itertuples():
    pr.append((point_blob(r.snap_lon, r.snap_lat, 4326), r.audit_id, "proposed snap point", f"COMID {r.COMID}"))
g.insert_rows("rs_points", [f[0] for f in pf], pr); g.update_extent("rs_points", min(xs), min(ys), max(xs), max(ys))
ff = [("audit_id", "TEXT"), ("COMID", "INTEGER"), ("role", "TEXT"), ("proposed", "INTEGER"), ("GNIS_NAME", "TEXT"),
      ("ARBOLATESU", "REAL"), ("TOTDASQKM", "REAL"), ("dist_to_ref_km", "REAL")]
g.create_layer("rs_flowlines", "LINESTRING", 4326, ff); fr, bx = [], []
for r in S.itertuples():
    pts = geom[r.COMID]
    fr.append((linestring_blob(pts, 4326), r.audit_id, int(r.COMID), r.role, int(r.proposed), r.GNIS_NAME, float(r.ARBOLATESU),
               float(r.TOTDASQKM), float(r.dist_to_ref_km))); bx += pts
g.insert_rows("rs_flowlines", [f[0] for f in ff], fr)
g.update_extent("rs_flowlines", min(p[0] for p in bx), min(p[1] for p in bx), max(p[0] for p in bx), max(p[1] for p in bx))
g.close(); shutil.copyfile(tmp, os.path.join(OUT, "dam_resnap_review.gpkg")); os.remove(tmp)
pd.set_option("display.width", 220)
for aid in refs:
    s = S[S.audit_id == aid]
    print(f"\n{aid} {refs[aid]['name']} | reference {refs[aid]['kind']} | current COMID {refs[aid]['comid']}")
    print(s[["COMID", "role", "proposed", "dist_to_ref_km", "dist_to_dam_km", "dist_to_nid_km", "GNIS_NAME", "ARBOLATESU", "TOTDASQKM", "FTYPE"]].head(8).to_string(index=False))
