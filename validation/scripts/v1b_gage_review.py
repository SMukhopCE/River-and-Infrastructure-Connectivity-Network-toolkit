"""
Step B3 (v2 plan): build the QGIS review package for the gauges flagged by v1_gages.py (input to B4).

Outputs (validation/gage_review/):
  gage_review.gpkg   layers (WGS 84), all keyed by review_id:
                       gr_usgs_point   USGS location of the gauge
                       gr_ricon_point  RICON's snapped position
                       gr_ricon_reach  the flowline RICON uses
                       gr_best_reach   the flowline within 2 km whose drainage area best matches USGS (if not RICON's)
                       gr_swim_reach   the flowline SWIM uses (if SWIM has the gauge and differs from RICON)
  gage_review.csv    one row per flagged gauge, blank decision columns (keep / re-snap / drop)

Refuses to overwrite gage_review.csv once any decision has been entered (pass --force to override).
"""
import sys
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob

OUT = os.path.join(VAL, "gage_review")
os.makedirs(OUT, exist_ok=True)
SHEET = os.path.join(OUT, "gage_review.csv")
DEC, RESNAP, NOTE = "decision_keep_resnap_drop", "resnap_to", "note"

if os.path.exists(SHEET) and "--force" not in sys.argv:
    old = pd.read_csv(SHEET, dtype=str).fillna("")
    if (old[DEC].str.strip() != "").any():
        sys.exit(f"{SHEET} already has {int((old[DEC].str.strip() != '').sum())} answers; not overwriting.")

g = pd.read_csv(os.path.join(RES, "v1_gages.csv"), dtype={"IDS": str})
f = g[g.flagged].copy()
# order: most severe first (Caution, side channel / different branch, better reach), then by gauge
f["severity"] = np.select([f.da_class.eq("Caution") & f.drainage_area_km2.notna(),
                           f.on_side_channel | f.swim_relation.eq("different_branch") | f.a4_resnap,
                           f.better_reach_found], [0, 1, 2], 3)
f = f.sort_values(["severity", "IDS"]).reset_index(drop=True)
f.insert(0, "review_id", [f"GR{i + 1:03d}" for i in range(len(f))])

pct = lambda x: "" if pd.isna(x) else f"{x * 100:+.1f}%"
sheet = pd.DataFrame({
    "review_id": f.review_id, "IDS": f.IDS, "site_name": f.monitoring_location_name.fillna(f.NAME),
    "site_type": f.site_type_code, "flag_reasons": f.flag_reasons,
    "usgs_area_km2": f.da_ref_km2.round(1), "usgs_area_used": f.usgs_area_used,
    "ricon_comid": f.COMID, "ricon_reach_name": f.GNIS_NAME.fillna(""), "ricon_da_km2": f.da_pos_km2.round(1),
    "ricon_err": f.da_err.map(pct), "da_class": f.da_class, "usgs_shift_m": f.usgs_shift_m,
    "usgs_to_ricon_reach_m": f.ricon_dist_m,
    "best_comid": np.where(f.best_is_ricon, "", f.best_comid.astype("Int64").astype(str)),
    "best_reach_name": np.where(f.best_is_ricon, "", f.best_gnis.fillna("")),
    "best_dist_m": np.where(f.best_is_ricon, np.nan, f.best_dist_m), "best_da_km2": f.best_da_km2.round(1),
    "best_err": f.best_err.map(pct), "better_reach_found": f.better_reach_found,
    "swim_comid": f.swim_comid.astype("Int64"), "swim_relation": f.swim_relation.fillna(""), "swim_qc": f.swim_qc.fillna(""),
    DEC: "", RESNAP: "", NOTE: "",
})
sheet.to_csv(SHEET, index=False)

# --------------------------------------------------------------------------------------- GeoPackage
need = set(f.COMID) | set(f.loc[~f.best_is_ricon, "best_comid"].dropna().astype(int)) | \
       set(f.loc[f.swim_comid.notna() & (f.swim_comid != f.COMID) & (f.swim_comid > 0), "swim_comid"].astype(int))
fl = load_flowlines()
geom = {}
for c, parts in zip(fl.COMID.values, iter_shp_geometries(os.path.join(ROOT, "shapefiles_ricon_crb", "linked_nhdflowlines.shp"))):
    if c in need:
        geom[c] = [p for part in parts for p in part]
GN = dict(zip(fl.COMID, fl.GNIS_NAME))

gp = os.path.join(OUT, "gage_review.gpkg")
w = GeoPackageWriter(gp)
pt_fields = [("review_id", "TEXT"), ("IDS", "TEXT"), ("site_name", "TEXT"), ("flag_reasons", "TEXT")]
ln_fields = [("review_id", "TEXT"), ("IDS", "TEXT"), ("comid", "INTEGER"), ("reach_name", "TEXT"), ("label", "TEXT")]
xs, ys = [], []
def add_points(layer, lon, lat):
    names = w.create_layer(layer, "POINT", 4326, pt_fields)
    rows = [(point_blob(x, y, 4326), r.review_id, r.IDS, r.site_name, r.flag_reasons)
            for r, x, y in zip(sheet.itertuples(), lon, lat) if pd.notna(x)]
    w.insert_rows(layer, names, rows)
    xs.extend(v for v in lon if pd.notna(v)); ys.extend(v for v in lat if pd.notna(v))
def add_lines(layer, comid_series, label):
    names = w.create_layer(layer, "LINESTRING", 4326, ln_fields)
    rows = []
    for r, c in zip(sheet.itertuples(), comid_series):
        if pd.isna(c) or int(c) not in geom:
            continue
        rows.append((linestring_blob(geom[int(c)], 4326), r.review_id, r.IDS, int(c),
                     GN.get(int(c)) if isinstance(GN.get(int(c)), str) else "", label))
    w.insert_rows(layer, names, rows)
    return len(rows)
add_points("gr_usgs_point", f.usgs_lon, f.usgs_lat)
add_points("gr_ricon_point", f.LONGITUDE, f.LATITUDE)
n_r = add_lines("gr_ricon_reach", f.COMID, "RICON reach")
n_b = add_lines("gr_best_reach", f.best_comid.where(~f.best_is_ricon), "best area match")
n_s = add_lines("gr_swim_reach", f.swim_comid.where((f.swim_comid != f.COMID) & (f.swim_comid > 0)), "SWIM reach")
for layer in ["gr_usgs_point", "gr_ricon_point", "gr_ricon_reach", "gr_best_reach", "gr_swim_reach"]:
    w.update_extent(layer, min(xs), min(ys), max(xs), max(ys))
w.close()

print(f"{len(sheet)} flagged gauges -> {SHEET}")
print(f"GeoPackage: {len(sheet)} USGS points, {len(sheet)} RICON points, {n_r} RICON reaches, "
      f"{n_b} best-match reaches, {n_s} SWIM reaches -> {gp}")
print("By first reason group:", f.severity.map({0: "Caution", 1: "side channel / SWIM branch / A4",
                                                  2: "better reach", 3: "other"}).value_counts().to_dict())
