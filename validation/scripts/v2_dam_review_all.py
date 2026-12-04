"""
v2_dam_review_all.py -- one QGIS review package for every dam in results/v2_dam_decisions.csv that is still open
(status not "decided"), grouped by category (Nov 25, 2026). Rebuilds validation/dam_resnap_review/dam_resnap_review.gpkg
(the 5-dam version is kept as dam_resnap_review_backup_2026-11-25_5dams.gpkg) and writes dam_review_all.csv, one row
per dam with a `decision` column for Shana. resnap_candidates.csv (the candidate list for the 5 dams that needed a
target) is read, not changed.

Categories
  1 re-snap, target from audit note    (DA061 DA074 DA082 DA096 DA097 DA103, Point.1209 = DV095)
  2 re-snap, target proposed           (DA003 DA009 DA017 DA040 DA048; candidates in resnap_candidates.csv)
  3 keep, RICON snap correct           (DA062, DA099)
  4 keep, channel unsure               (DA059)
  5 keep, no NHD flowline at dam       (DA067 DA073 DA076 DA077 DA094 DA095 DA098)
Distances are planar (local equirectangular). Run from validation/scripts/.
"""
import sys, math, shutil, sqlite3, struct
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob

OUT = os.path.join(VAL, "dam_resnap_review")
SHEET = os.path.join(OUT, "dam_review_all.csv")
if os.path.exists(SHEET) and pd.read_csv(SHEET, dtype=str).decision.notna().any():
    sys.exit("dam_review_all.csv already has answers; not overwriting.")
NEAR_KM = 1.0

D = pd.read_csv(os.path.join(RES, "v2_dam_decisions.csv"), dtype=str)
D = D[D.status != "decided"].copy()
D["audit_id"] = D.audit_id.fillna("DV095")
CAT = {}
for a in "DA061 DA074 DA082 DA096 DA097 DA103 DV095".split(): CAT[a] = "1 re-snap, target from audit note"
for a in "DA003 DA009 DA017 DA040 DA048".split(): CAT[a] = "2 re-snap, target proposed"
for a in "DA062 DA099".split(): CAT[a] = "3 keep, RICON snap correct"
CAT["DA059"] = "4 keep, channel unsure"
for a in "DA067 DA073 DA076 DA077 DA094 DA095 DA098".split(): CAT[a] = "5 keep, no NHD flowline at dam"
D["category"] = D.audit_id.map(CAT)
assert D.category.notna().all(), D[D.category.isna()]

fl = load_flowlines().set_index("COMID")
hs2c = dict(zip(fl.HYDROSEQ, fl.index))
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.index, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.index, fl.DNMINORHYD)}
UP = {}
for src in (DN, DNMIN):
    for c, d in src.items():
        if d: UP.setdefault(d, []).append(c)
v = pd.read_csv(os.path.join(RES, "v2_dams.csv")).set_index("IDS")
cand = pd.read_csv(os.path.join(OUT, "resnap_candidates.csv"))


def gpkg_points(path, table, idcol):
    c = sqlite3.connect(path); out = {}
    for fid, g in c.execute(f'select "{idcol}", geom from "{table}"'):
        flags = g[3]; env = {0: 0, 1: 32, 2: 48, 3: 48, 4: 64}[(flags >> 1) & 7]
        wkb = g[8 + env:]; bo = "<" if wkb[0] == 1 else ">"
        out[fid] = struct.unpack(bo + "dd", wkb[5:21])
    return out


def km(p, q):
    kx = 111.320 * math.cos(math.radians((p[1] + q[1]) / 2))
    return math.hypot((p[0] - q[0]) * kx, (p[1] - q[1]) * 110.574)


def seg_dist_km(lon, lat, pts):
    kx, ky = 111.320 * math.cos(math.radians(lat)), 110.574; best = (1e9, lon, lat)
    for (x1, y1), (x2, y2) in zip(pts, pts[1:]):
        ax, ay = (x1 - lon) * kx, (y1 - lat) * ky; bx, by = (x2 - lon) * kx, (y2 - lat) * ky
        dx, dy = bx - ax, by - ay; L = dx * dx + dy * dy
        t = 0 if L == 0 else max(0, min(1, -(ax * dx + ay * dy) / L))
        px, py = ax + t * dx, ay + t * dy; d = math.hypot(px, py)
        if d < best[0]: best = (d, lon + px / kx, lat + py / ky)
    return best


gdat = gpkg_points(os.path.join(VAL, "00_reference", "gdat_crb.gpkg"), "gdat_dams", "Feature_ID")
dams = {}
for r in D.itertuples():
    x = v.loc[r.IDS]
    nid = (x.nid_lon, x.nid_lat) if pd.notna(x.nid_lon) else None
    dam = (x.LONGITUDE, x.LATITUDE)
    dams[r.audit_id] = dict(row=r, node=r.IDS, name=r.dam_name, comid=int(x.COMID), dam=dam, nid=nid,
                            nid_near=nid is not None and km(dam, nid) <= 20,
                            gdat=gdat.get(int(x.gdat_id)) if pd.notna(x.gdat_id) else None,
                            gdat_name=x.gdat_name if pd.notna(x.gdat_name) else "",
                            target=int(r.target_comid) if pd.notna(r.target_comid) else None)

want = {}
for aid, a in dams.items():
    s = {a["comid"]: "current"}
    for c in UP.get(a["comid"], []): s.setdefault(c, "upstream of current")
    for c in (DN.get(a["comid"], 0), DNMIN.get(a["comid"], 0)):
        if c: s.setdefault(c, "downstream of current")
    if a["target"]: s[a["target"]] = "proposed target"
    for c in cand[cand.audit_id == aid].COMID: s.setdefault(int(c), "candidate (resnap_candidates.csv)")
    want[aid] = s
all_ids = set().union(*[set(s) for s in want.values()])
pts_near = [p for a in dams.values() for p in [a["dam"]] + ([a["nid"]] if a["nid_near"] else [])]

com, _ = read_dbf_columns(FL_DBF, {"ComID"})
geom = {}
for c, parts in zip(com.ComID.astype(int), iter_shp_geometries(FL_SHP)):
    pts = [p for part in parts for p in part]
    if not pts: continue
    xs = [p[0] for p in pts]; ys = [p[1] for p in pts]
    if c in all_ids or any(min(xs) - 0.02 < x < max(xs) + 0.02 and min(ys) - 0.015 < y < max(ys) + 0.015 for x, y in pts_near):
        geom[c] = pts
missing = all_ids - set(geom)
assert not missing, f"flowlines not in the CRB shapefile: {missing}"

flrows, sheet, prow, mrow, mpts = [], [], [], [], []
for aid, a in dams.items():
    r = a["row"]; s = dict(want[aid])
    for c, pts in geom.items():
        if c in s: continue
        if seg_dist_km(*a["dam"], pts)[0] <= NEAR_KM or (a["nid_near"] and seg_dist_km(*a["nid"], pts)[0] <= NEAR_KM):
            s[c] = "nearby"
    ref = a["nid"] if a["nid_near"] else a["dam"]
    for c, role in s.items():
        flrows.append((linestring_blob(geom[c], 4326), aid, r.category, int(c), role, int(c == a["target"]),
                       fl.at[c, "GNIS_NAME"] if pd.notna(fl.at[c, "GNIS_NAME"]) else "", fl.at[c, "FTYPE"],
                       float(fl.at[c, "TOTDASQKM"]), float(fl.at[c, "ARBOLATESU"]),
                       round(seg_dist_km(*a["dam"], geom[c])[0], 3),
                       round(seg_dist_km(*a["nid"], geom[c])[0], 3) if a["nid"] else None))
    cur = seg_dist_km(*ref, geom[a["comid"]]); cur_dam = seg_dist_km(*a["dam"], geom[a["comid"]])
    base = dict(audit_id=aid, category=r.category)
    for what, p, lab in (("RICON dam point", a["dam"], a["name"]), ("current NID point", a["nid"], a["name"]),
                         ("GDAT dam", a["gdat"], a["gdat_name"]),
                         ("RICON snap point (current flowline)", cur_dam[1:], f"COMID {a['comid']}")):
        if p is not None and not any(pd.isna(q) for q in p):
            prow.append((point_blob(float(p[0]), float(p[1]), 4326), aid, r.IDS, r.category, what, lab, r.proposed_action,
                         a["target"], r.qa_flag if pd.notna(r.qa_flag) else ""))
    tgt = None
    if a["target"]:
        c2 = cand[(cand.audit_id == aid) & (cand.proposed)]
        tgt = (c2.snap_lon.iloc[0], c2.snap_lat.iloc[0]) if len(c2) else seg_dist_km(*ref, geom[a["target"]])[1:]
        prow.append((point_blob(float(tgt[0]), float(tgt[1]), 4326), aid, r.IDS, r.category, "proposed snap point",
                     f"COMID {a['target']}", r.proposed_action, a["target"], r.qa_flag if pd.notna(r.qa_flag) else ""))
        mrow.append((linestring_blob([cur_dam[1:], tgt], 4326), aid, r.category, a["comid"], a["target"],
                     round(km(cur_dam[1:], tgt), 3))); mpts += [cur_dam[1:], tgt]
    t = a["target"]
    sheet.append(dict(audit_id=aid, IDS=r.IDS, dam_name=a["name"], category=r.category, proposed_action=r.proposed_action,
                      target_comid=t or "", qa_flag=r.qa_flag if pd.notna(r.qa_flag) else "",
                      current_comid=a["comid"], current_gnis=fl.at[a["comid"], "GNIS_NAME"] if pd.notna(fl.at[a["comid"], "GNIS_NAME"]) else "",
                      current_da_km2=fl.at[a["comid"], "TOTDASQKM"],
                      target_gnis=(fl.at[t, "GNIS_NAME"] if pd.notna(fl.at[t, "GNIS_NAME"]) else "") if t else "",
                      target_da_km2=fl.at[t, "TOTDASQKM"] if t else "",
                      dam_to_nid_km=round(km(a["dam"], a["nid"]), 3) if a["nid"] else "",
                      current_fl_to_nid_km=round(seg_dist_km(*a["nid"], geom[a["comid"]])[0], 3) if a["nid"] else "",
                      target_fl_to_nid_km=round(seg_dist_km(*a["nid"], geom[t])[0], 3) if t and a["nid"] else "",
                      target_fl_to_dam_km=round(seg_dist_km(*a["dam"], geom[t])[0], 3) if t else "",
                      move_km=round(km(cur_dam[1:], tgt), 3) if tgt else "",
                      gdat_name=a["gdat_name"], basis=r.basis, decision="", note=""))
S = pd.DataFrame(sheet).sort_values(["category", "audit_id"]); S.to_csv(SHEET, index=False)

tmp = os.path.join(os.path.expanduser("~"), "dam_review_all_tmp.gpkg")
g = GeoPackageWriter(tmp, overwrite=True)
pf = [("audit_id", "TEXT"), ("IDS", "TEXT"), ("category", "TEXT"), ("what", "TEXT"), ("label", "TEXT"),
      ("proposed_action", "TEXT"), ("target_comid", "INTEGER"), ("qa_flag", "TEXT")]
g.create_layer("rs_points", "POINT", 4326, pf); g.insert_rows("rs_points", [f[0] for f in pf], prow)
ff = [("audit_id", "TEXT"), ("category", "TEXT"), ("COMID", "INTEGER"), ("role", "TEXT"), ("proposed", "INTEGER"),
      ("GNIS_NAME", "TEXT"), ("FTYPE", "TEXT"), ("TOTDASQKM", "REAL"), ("ARBOLATESU", "REAL"),
      ("dist_to_dam_km", "REAL"), ("dist_to_nid_km", "REAL")]
g.create_layer("rs_flowlines", "LINESTRING", 4326, ff); g.insert_rows("rs_flowlines", [f[0] for f in ff], flrows)
mf = [("audit_id", "TEXT"), ("category", "TEXT"), ("from_comid", "INTEGER"), ("to_comid", "INTEGER"), ("move_km", "REAL")]
g.create_layer("rs_moves", "LINESTRING", 4326, mf); g.insert_rows("rs_moves", [f[0] for f in mf], mrow)


def ext(blobs_pts):
    xs = [p[0] for p in blobs_pts]; ys = [p[1] for p in blobs_pts]; return min(xs), min(ys), max(xs), max(ys)


ppts = [p for a in dams.values() for p in [a["dam"], a["nid"], a["gdat"]] if p is not None and not any(pd.isna(q) for q in p)]
g.update_extent("rs_points", *ext(ppts))
g.update_extent("rs_flowlines", *ext([p for row in flrows for p in geom[row[3]]]))
g.update_extent("rs_moves", *ext(mpts))
g.close(); shutil.copyfile(tmp, os.path.join(OUT, "dam_resnap_review.gpkg")); os.remove(tmp)

print(S.groupby("category").audit_id.apply(lambda s: f"{len(s)}: " + " ".join(s)).to_string())
print(f"\npoints {len(prow)}, flowlines {len(flrows)}, moves {len(mrow)}")
pd.set_option("display.width", 250)
print(S[["audit_id", "category", "proposed_action", "target_comid", "current_da_km2", "target_da_km2", "dam_to_nid_km",
         "current_fl_to_nid_km", "target_fl_to_nid_km", "target_fl_to_dam_km", "move_km"]].to_string(index=False))
