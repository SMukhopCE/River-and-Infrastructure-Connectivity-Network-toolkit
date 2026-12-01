"""
Step B5 (v2 plan), Task 2: dam placement, automated part, and the 120-dam audit sample.

Population: the 1,343 RICON dams in v2 (West Park, Point.1036, is dropped).
  1. NID join by the ID in NAME ("CO00361 BARREN" -> CO00361). Storage, height and drainage area come from the
     main structure (IS_ASSOCIATED_STRUCTURE = "No"). Distance from RICON's coordinates to the current NID main
     structure and to the nearest structure under the same ID.
  2. Snap distance (SNAP_DIST, m; the 1 km cap is intentional) and multi-structure NID IDs: how many RICON nodes
     each has, and which NID structure each node is nearest to. River-name check: NID RIVER_OR_STREAM vs the
     GNIS name of RICON's flowline.
  3. Drainage-area check where NID reports one (sq mi -> km2), same interpolation and classes as Task 1.
  4. Nearest GDW and GDAT dam within 2 km; share within 250 m / 500 m / 1 km. For large dams, same river name.
  5. Audit sample of 120: the 20 largest dams by storage with certainty, plus 100 stratified by storage class
     (NID terciles, or "unknown" for dams not in the current NID) x snap distance (<= 500 m / > 500 m).
  6. Audit package in validation/dam_audit/ (GeoPackage, dam_audit_sheet.csv; walkthrough and README alongside).

Outputs: results/v2_dams.csv, results/v2_audit_sample.csv, results/v2_dams_summary.json, dam_audit/.
The audit sheet is never overwritten once an answer has been entered (pass --force to override).
"""
import re
import sys
import numpy as np
from shapely import LineString, Point
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob

REF = os.path.join(VAL, "00_reference")
OUT = os.path.join(VAL, "dam_audit")
SHEET = os.path.join(OUT, "dam_audit_sheet.csv")
SQMI_KM2 = 2.589988110336
SEED = 20261003
N_CERTAIN = 20
ALLOC = {("high", "<=500"): 18, ("high", ">500"): 12, ("mid", "<=500"): 15, ("mid", ">500"): 12,
         ("low", "<=500"): 15, ("low", ">500"): 12, ("unknown", "<=500"): 8, ("unknown", ">500"): 8}
ANSWER_COLS = ["dam_visible_Y_N_unsure", "correct_channel_Y_N_unsure", "note"]

if os.path.exists(SHEET) and "--force" not in sys.argv:
    old = pd.read_csv(SHEET, dtype=str).fillna("")
    if (old[ANSWER_COLS[:2]].apply(lambda c: c.str.strip() != "").any(axis=1)).any():
        sys.exit(f"{SHEET} already has answers; not overwriting.")

def km(lon0, lat0, lon1, lat1):
    return np.hypot((lon1 - lon0) * 111.32 * np.cos(np.radians(lat0)), (lat1 - lat0) * 110.57)

# ---------------------------------------------------------------------------------------------- inputs
fl = load_flowlines()
FL = fl.set_index("COMID")
nodes = load_nodes()
d = nodes[(nodes.POINTTYPE == "dam") & (nodes.IDS != "Point.1036")].copy().reset_index(drop=True)
d["NIDID"] = d.NAME.str.split().str[0]
d = d.merge(fl[["COMID", "GNIS_NAME", "LENGTHKM", "AREASQKM", "TOTDASQKM", "DIVERGENCE", "STREAMORDE"]], on="COMID", how="left")
nid = pd.read_parquet(os.path.join(REF, "nid_crb.parquet"))

# ------------------------------------------------------------------------------------------ 1. NID join
main = nid.sort_values(["NIDID", "IS_ASSOCIATED_STRUCTURE", "OBJECTID"]).drop_duplicates("NIDID")   # "No" first
keep = ["NIDID", "NAME", "RIVER_OR_STREAM", "LATITUDE", "LONGITUDE", "NID_STORAGE", "NORMAL_STORAGE", "MAX_STORAGE",
        "NID_HEIGHT", "DAM_HEIGHT", "DRAINAGE_AREA", "YEAR_COMPLETED", "PRIMARY_PURPOSE", "PRIMARY_DAM_TYPE",
        "NUMBER_ASSOCIATED_STRUCTURES"]
d = d.merge(main[keep].rename(columns={"NAME": "nid_name", "LATITUDE": "nid_lat", "LONGITUDE": "nid_lon"}),
            on="NIDID", how="left")
d["in_nid"] = d.nid_lat.notna() | d.NID_STORAGE.notna() | d.NIDID.isin(nid.NIDID)
d["nid_main_dist_m"] = (km(d.LONGITUDE, d.LATITUDE, d.nid_lon, d.nid_lat) * 1000).round(1)

n_struct = nid.groupby("NIDID").size()
d["nid_structures"] = d.NIDID.map(n_struct).fillna(0).astype(int)
d["ricon_nodes_same_id"] = d.NIDID.map(d.NIDID.value_counts())
near_struct, near_dist = [], []
for r in d.itertuples():
    s = nid[nid.NIDID == r.NIDID]
    if s.empty:
        near_struct.append(""); near_dist.append(np.nan); continue
    dist = km(r.LONGITUDE, r.LATITUDE, s.LONGITUDE.values, s.LATITUDE.values) * 1000
    i = int(np.nanargmin(dist))
    near_struct.append(s.OTHER_STRUCTURE_ID.iloc[i] or "main")
    near_dist.append(round(float(dist[i]), 1))
d["nearest_nid_structure"] = near_struct
d["nearest_nid_structure_m"] = near_dist

# storage counted once per NID ID (multi-structure dams can have several RICON nodes)
d["storage_af"] = d.NID_STORAGE
d["storage_weight_af"] = np.where(d.duplicated("NIDID"), 0.0, d.NID_STORAGE.fillna(0.0))

# ------------------------------------------------------------- 2. snap distance, snapped point, river name
d["snap_class"] = np.where(d.SNAP_DIST > 500, ">500", "<=500")
print("Reading flowline geometry ...")
need = set(d.COMID)
geom = {}
for c, parts in zip(fl.COMID.values, iter_shp_geometries(os.path.join(ROOT, "shapefiles_ricon_crb", "linked_nhdflowlines.shp"))):
    if c in need:
        geom[c] = np.asarray([p for part in parts for p in part])
sx, sy, sd = [], [], []
for r in d.itertuples():
    g = geom[r.COMID]
    kx, ky = 111.32 * np.cos(np.radians(r.LATITUDE)), 110.57
    line = LineString(np.column_stack([(g[:, 0] - r.LONGITUDE) * kx, (g[:, 1] - r.LATITUDE) * ky]))
    p = line.interpolate(line.project(Point(0, 0)))
    sx.append(r.LONGITUDE + p.x / kx); sy.append(r.LATITUDE + p.y / ky); sd.append(line.distance(Point(0, 0)) * 1000)
d["snap_lon"], d["snap_lat"], d["snap_dist_check_m"] = sx, sy, np.round(sd, 1)

GENERIC = r"\b(RIVER|RV|R|CREEK|CR|CRK|C|WASH|DRAW|GULCH|TRIBUTARY|TRIB|TR|TRIBS|FORK|FK|OFFSTREAM|OFF-STREAM|OF|THE|NA)\b"
def norm(s):
    if not isinstance(s, str) or not s.strip(): return ""
    s = re.sub(GENERIC, " ", s.upper())
    return re.sub(r"[^A-Z]", "", s)
def name_match(nid_river, gnis):
    a, b = norm(nid_river), norm(gnis)
    if not isinstance(gnis, str) or not gnis.strip(): return "no GNIS name"
    if not a: return "no NID river"
    return "match" if (a in b or b in a) else "no match"
d["river_name_match"] = [name_match(a, b) for a, b in zip(d.RIVER_OR_STREAM, d.GNIS_NAME)]

# --------------------------------------------------------------------------- 3. drainage-area check
d["nid_da_km2"] = d.DRAINAGE_AREA.where(d.DRAINAGE_AREA > 0) * SQMI_KM2      # NID uses 0 as "not reported"
frac_to_dn = (d.DISTTONODE / (d.LENGTHKM * 1000)).clip(0, 1)
d["da_pos_km2"] = d.TOTDASQKM - d.AREASQKM * frac_to_dn
d["da_err"] = (d.da_pos_km2 - d.nid_da_km2) / d.nid_da_km2
def da_class(e):
    if pd.isna(e): return ""
    a = abs(e)
    return "High" if a < 0.05 else "Medium" if a < 0.10 else "Low" if a < 0.50 else "Caution"
d["da_class"] = d.da_err.map(da_class)

# --------------------------------------------------------------------------- 4. GDW and GDAT matches
import sqlite3
def load_ref(f, t, cols):
    c = sqlite3.connect(f"file:{os.path.join(REF, f)}?mode=ro", uri=True)
    return pd.read_sql(f"SELECT {', '.join(cols)} FROM {t}", c)
gdw = load_ref("gdw_crb.gpkg", "gdw_barriers", ["GDW_ID", "DAM_NAME", "RIVER", "CAP_MCM", "LONG_DAM", "LAT_DAM",
                                                "LONG_RIV", "LAT_RIV"])
# LONG_DAM/LAT_DAM are empty for most US barriers; the point geometry is LONG_RIV/LAT_RIV (dam snapped to river)
gdw["LONG_DAM"] = gdw.LONG_DAM.fillna(gdw.LONG_RIV); gdw["LAT_DAM"] = gdw.LAT_DAM.fillna(gdw.LAT_RIV)
gdat = load_ref("gdat_crb.gpkg", "gdat_dams", ["Feature_ID", "Dam_Name", "River", "Long", "Lat"])
for tag, ref, idc, namec, rivc, lonc, latc in [("gdw", gdw, "GDW_ID", "DAM_NAME", "RIVER", "LONG_DAM", "LAT_DAM"),
                                               ("gdat", gdat, "Feature_ID", "Dam_Name", "River", "Long", "Lat")]:
    ids, dist, names, rivers = [], [], [], []
    for r in d.itertuples():
        dd = km(r.LONGITUDE, r.LATITUDE, ref[lonc].values, ref[latc].values) * 1000
        i = int(np.nanargmin(dd))
        if dd[i] <= 2000:
            ids.append(ref[idc].iloc[i]); dist.append(round(float(dd[i]), 1)); names.append(ref[namec].iloc[i]); rivers.append(ref[rivc].iloc[i])
        else:
            ids.append(None); dist.append(np.nan); names.append(""); rivers.append("")
    d[f"{tag}_id"], d[f"{tag}_dist_m"], d[f"{tag}_name"], d[f"{tag}_river"] = ids, dist, names, rivers
d["gdw_river_match"] = [("" if not isinstance(r, str) or not r else name_match(r, g)) for r, g in zip(d.gdw_river, d.GNIS_NAME)]

# -------------------------------------------------------------------------------- 5. audit sample
q1, q2 = d.NID_STORAGE.quantile([1 / 3, 2 / 3])
d["storage_class"] = np.select([d.NID_STORAGE.isna(), d.NID_STORAGE <= q1, d.NID_STORAGE <= q2], ["unknown", "low", "mid"], "high")
order = d[d.storage_weight_af > 0].sort_values("storage_weight_af", ascending=False)
certain = set(order.IDS.head(N_CERTAIN))
d["stratum"] = np.where(d.IDS.isin(certain), "certainty_top20", d.storage_class + "|" + d.snap_class)
rng = np.random.RandomState(SEED)
picked = list(certain)
for (sc, sn), n in ALLOC.items():
    pool = d[(d.stratum == f"{sc}|{sn}")].IDS.sort_values().values
    picked += list(rng.choice(pool, size=min(n, len(pool)), replace=False))
d["in_sample"] = d.IDS.isin(picked)
N_h, n_h = d.groupby("stratum").size(), d[d.in_sample].groupby("stratum").size()
d["stratum_N"] = d.stratum.map(N_h)
d["stratum_n"] = d.stratum.map(n_h)
d["weight"] = (d.stratum_N / d.stratum_n).round(4)

cols = ["IDS", "NAME", "NIDID", "in_nid", "nid_name", "LONGITUDE", "LATITUDE", "nid_lon", "nid_lat", "nid_main_dist_m",
        "nid_structures", "ricon_nodes_same_id", "nearest_nid_structure", "nearest_nid_structure_m", "COMID", "GNIS_NAME",
        "RIVER_OR_STREAM", "river_name_match", "DIVERGENCE", "STREAMORDE", "SNAP_DIST", "snap_dist_check_m", "snap_class",
        "snap_lon", "snap_lat", "storage_af", "storage_weight_af", "NORMAL_STORAGE", "MAX_STORAGE", "NID_HEIGHT", "DAM_HEIGHT",
        "YEAR_COMPLETED", "PRIMARY_PURPOSE", "PRIMARY_DAM_TYPE", "nid_da_km2", "da_pos_km2", "da_err", "da_class",
        "gdw_id", "gdw_name", "gdw_river", "gdw_dist_m", "gdw_river_match", "gdat_id", "gdat_name", "gdat_river", "gdat_dist_m",
        "storage_class", "stratum", "stratum_N", "stratum_n", "weight", "in_sample"]
d[cols].to_csv(os.path.join(RES, "v2_dams.csv"), index=False)
s = d[d.in_sample].copy()
s["_o"] = s.stratum.ne("certainty_top20").astype(int)
s = s.sort_values(["_o", "stratum", "storage_weight_af"], ascending=[True, True, False]).reset_index(drop=True)
s.insert(0, "audit_id", [f"DA{i + 1:03d}" for i in range(len(s))])
s[["audit_id"] + cols].to_csv(os.path.join(RES, "v2_audit_sample.csv"), index=False)

# ------------------------------------------------------------------------------ 6. audit package
os.makedirs(OUT, exist_ok=True)
fmt = lambda x, n=0: "" if pd.isna(x) else f"{x:,.{n}f}"
sheet = pd.DataFrame({
    "audit_id": s.audit_id, "IDS": s.IDS, "dam_name": s.NAME, "nid_name": s.nid_name.fillna(""),
    "stratum": s.stratum, "weight": s.weight, "storage_af": s.storage_af.map(fmt),
    "nid_height_ft": s.NID_HEIGHT.map(fmt), "purpose": s.PRIMARY_PURPOSE.fillna(""),
    "snap_dist_m": s.SNAP_DIST.round(1), "ricon_reach_name": s.GNIS_NAME.fillna(""), "nid_river": s.RIVER_OR_STREAM.fillna(""),
    "river_name_match": s.river_name_match, "nid_main_dist_m": s.nid_main_dist_m,
    "nid_structures": s.nid_structures, "nearest_nid_structure": s.nearest_nid_structure,
    "gdw_dist_m": s.gdw_dist_m, "gdat_dist_m": s.gdat_dist_m,
    **{c: "" for c in ANSWER_COLS},
})
sheet.to_csv(SHEET, index=False)

gp = os.path.join(OUT, "dam_audit.gpkg")
w = GeoPackageWriter(gp)
pf = [("audit_id", "TEXT"), ("IDS", "TEXT"), ("label", "TEXT")]
lf = [("audit_id", "TEXT"), ("IDS", "TEXT"), ("comid", "INTEGER"), ("reach_name", "TEXT")]
def pts(layer, lon, lat, labels):
    names = w.create_layer(layer, "POINT", 4326, pf)
    w.insert_rows(layer, names, [(point_blob(x, y, 4326), a, i, l) for a, i, x, y, l in
                                 zip(s.audit_id, s.IDS, lon, lat, labels) if pd.notna(x)])
pts("da_dam_point", s.LONGITUDE, s.LATITUDE, s.NAME)
pts("da_snapped_point", s.snap_lon, s.snap_lat, "snapped (" + s.SNAP_DIST.round(0).astype(int).astype(str) + " m)")
pts("da_nid_point", s.nid_lon, s.nid_lat, "NID " + s.NIDID)
names = w.create_layer("da_reference_dams", "POINT", 4326, pf + [("source", "TEXT")])
rows = []
for r in s.itertuples():
    for tag, ref, idc, namec, lonc, latc in [("GDW", gdw, "GDW_ID", "DAM_NAME", "LONG_DAM", "LAT_DAM"),
                                              ("GDAT", gdat, "Feature_ID", "Dam_Name", "Long", "Lat")]:
        dd = km(r.LONGITUDE, r.LATITUDE, ref[lonc].values, ref[latc].values)
        for i in np.flatnonzero(dd <= 2.0):
            rows.append((point_blob(ref[lonc].iloc[i], ref[latc].iloc[i], 4326), r.audit_id, r.IDS,
                         str(ref[namec].iloc[i] or ""), tag))
w.insert_rows("da_reference_dams", names, rows)
names = w.create_layer("da_flowline", "LINESTRING", 4326, lf)
w.insert_rows("da_flowline", names, [(linestring_blob([tuple(p) for p in geom[r.COMID]], 4326), r.audit_id, r.IDS, int(r.COMID),
                                      r.GNIS_NAME if isinstance(r.GNIS_NAME, str) else "") for r in s.itertuples()])
xs = list(s.LONGITUDE) + list(s.snap_lon); ys = list(s.LATITUDE) + list(s.snap_lat)
for layer in ["da_dam_point", "da_snapped_point", "da_nid_point", "da_reference_dams", "da_flowline"]:
    w.update_extent(layer, min(xs) - 0.05, min(ys) - 0.05, max(xs) + 0.05, max(ys) + 0.05)
w.close()

# ------------------------------------------------------------------------------------------- summary
innid = d[d.in_nid]
share = lambda col, m: round(float((d[col] <= m).mean()), 4)
big = d[d.storage_weight_af > 0].nlargest(50, "storage_weight_af")
multi = d[d.ricon_nodes_same_id > 1]
summ = {
    "n_dams_v2": len(d),
    "nid_join": {"in_current_nid": int(d.in_nid.sum()), "not_in_nid": int((~d.in_nid).sum()),
                 "with_storage": int(d.NID_STORAGE.notna().sum()), "with_height": int(d.NID_HEIGHT.notna().sum()),
                 "with_drainage_area": int(d.DRAINAGE_AREA.notna().sum())},
    "ricon_vs_nid_main_m": {"median": float(innid.nid_main_dist_m.median()),
                            "p90": float(innid.nid_main_dist_m.quantile(0.9)),
                            "over_500m": int((innid.nid_main_dist_m > 500).sum()),
                            "over_1km": int((innid.nid_main_dist_m > 1000).sum())},
    "snap_dist_m": {"median": float(d.SNAP_DIST.median()), "p75": float(d.SNAP_DIST.quantile(0.75)),
                    "max": float(d.SNAP_DIST.max()), "over_500m": int((d.SNAP_DIST > 500).sum()),
                    "check_vs_SNAP_DIST_median_abs_diff_m": float((d.snap_dist_check_m - d.SNAP_DIST).abs().median())},
    "multi_structure": {"nid_ids_with_several_structures_in_crb": int((n_struct > 1).sum()),
                        "ricon_nid_ids_with_several_structures": int(d[d.nid_structures > 1].NIDID.nunique()),
                        "ricon_nid_ids_with_two_or_more_nodes": int(multi.NIDID.nunique()),
                        "nodes_in_those": int(len(multi)),
                        "of_which_nodes_at_identical_coordinates": int(multi.duplicated(["NIDID", "LONGITUDE", "LATITUDE"], keep=False).sum())},
    "river_name_match": d.river_name_match.value_counts().to_dict(),
    "drainage_area": {"n_with_nid_area": int(d.nid_da_km2.notna().sum()),
                      "classes": d[d.da_class != ""].da_class.value_counts().to_dict(),
                      "median_abs_err_pct": round(float(d.da_err.abs().median() * 100), 2)},
    "gdw": {"within_2km": int(d.gdw_dist_m.notna().sum()), "share_250m": share("gdw_dist_m", 250),
            "share_500m": share("gdw_dist_m", 500), "share_1km": share("gdw_dist_m", 1000)},
    "gdat": {"within_2km": int(d.gdat_dist_m.notna().sum()), "share_250m": share("gdat_dist_m", 250),
             "share_500m": share("gdat_dist_m", 500), "share_1km": share("gdat_dist_m", 1000)},
    "matched_median_dist_m": {"gdw": float(d.gdw_dist_m.median()), "gdat": float(d.gdat_dist_m.median())},
    "large_dams_ge_10000af": {"n": int((d.storage_weight_af >= 10000).sum()),
                              **{f"{t}_within_{m}m": round(float((d.loc[d.storage_weight_af >= 10000, f"{t}_dist_m"] <= m).mean()), 4)
                                 for t in ["gdw", "gdat"] for m in [250, 500, 1000]}},
    "top50_storage_gdw_river": big[big.gdw_dist_m.notna()].gdw_river_match.value_counts().to_dict(),
    "sample": {"n": int(d.in_sample.sum()), "by_stratum": {k: [int(N_h[k]), int(n_h.get(k, 0))] for k in N_h.index},
               "storage_share_of_certainty": round(float(d[d.stratum == "certainty_top20"].storage_weight_af.sum()
                                                         / d.storage_weight_af.sum()), 4),
               "seed": SEED, "tercile_cuts_af": [float(q1), float(q2)]},
}
dump_json(summ, "v2_dams_summary.json")
print(json.dumps(summ, indent=2, default=str))
