"""
v1i_ssbatch_check.py -- screen the StreamStats batch basins for snap errors, and draw per-state check maps.

Why: a batch point one grid cell off can be delineated on the wrong stream (CO: GR005 went onto the main river, GR088
sat below a confluence, GR024 went up a side gulch), so a StreamStats area that disagrees with USGS isn't a finding
until the basin is looked at. This script adds an objective screen and the maps to look at.

Screen (per delineated gauge, equal-area CONUS Albers, EPSG:5070):
  overlap_nldi_usgs = area(batch basin ∩ NLDI basin at the USGS location) / area(larger of the two)
    ~1: both delineations describe the same basin; low: different streams or very different extents.
  snap_screen:
    "matches USGS"                    batch area within 10% of the USGS total or contributing area
    "same basin as NLDI at USGS"      overlap >= 0.8: StreamStats and NHDPlusV2 agree on the stream at the USGS location.
                                      Not a verdict: both can sit on the main stem when the gauge is on a small
                                      tributary at a confluence (AZ GR042: both 101 km2, USGS 1.6).
    "check map: likely other stream"  overlap < 0.5
    "check map"                       otherwise
Inputs: results/v1_gages_ssbatch.csv (v1g_streamstats_batch_results.py), 00_reference/streamstats_batch_basins.gpkg,
        00_reference/nldi_gage_basins.gpkg, streamstats_batch/streamstats_batch_points.csv, NHDPlusV2 flowlines.
Outputs: results/v1_gages_ssbatch_screen.csv; streamstats_batch/<ST>_results_check.png for every returned state except
         CO (CO_results_check.png was drawn by hand on Oct 17; pass --all to redraw it too). Each map panel: a 4 km
         window around the USGS location with the batch basin (blue), the NLDI basin at the USGS location (orange
         outline), NHDPlusV2 flowlines (width by drainage area), the USGS location (yellow star), the submitted
         point (black x; the correction-batch point for corrected gauges) and RICON's gauge (red dot). Only gauges whose batch area doesn't match USGS are drawn.
"""
import sys
import geopandas as gpd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from shapely import LineString, STRtree, box
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries

SSB = os.path.join(VAL, "streamstats_batch")
REF = os.path.join(VAL, "00_reference")
HALF_M = 2000
d = pd.read_csv(os.path.join(RES, "v1_gages_ssbatch.csv"), dtype={"IDS": str, "site_no": str})
bb = gpd.read_file(os.path.join(REF, "streamstats_batch_basins.gpkg"), layer="basins").to_crs(5070)
nl = gpd.read_file(os.path.join(REF, "nldi_gage_basins.gpkg"), layer="basins")
nl = nl[nl.point == "usgs"].to_crs(5070)
pts = pd.read_csv(os.path.join(SSB, "streamstats_batch_points.csv"), dtype={"site_no": str})
# gauges re-run from a correction batch (v1g column "corrected"): draw the corrected submitted point instead
import glob
corr = pd.concat([pd.read_csv(f, dtype={"site_no": str}) for f in glob.glob(os.path.join(SSB, "??_corrections_points.csv"))]
                 or [pd.DataFrame(columns=["review_id", "lon", "lat"])])
CORR = {r.review_id: (r.lon, r.lat) for r in corr.itertuples()}
corrected = set(d.loc[d.get("corrected", pd.Series(False, index=d.index)).fillna(False).astype(bool), "review_id"])
nodes = load_nodes()

B = dict(zip(bb.review_id, bb.geometry.buffer(0)))
N = dict(zip(nl.review_id, nl.geometry.buffer(0)))
ov = {}
for rid, g in B.items():
    if rid in N and not g.is_empty:
        h = N[rid]
        ov[rid] = g.intersection(h).area / max(g.area, h.area)
d["overlap_nldi_usgs"] = d.review_id.map(ov).round(3)


def screen(r):
    if pd.isna(r.bp_area_km2): return ""
    if r.bp_verdict.startswith("agrees with USGS"): return "matches USGS"
    if pd.isna(r.overlap_nldi_usgs): return "check map"
    if r.overlap_nldi_usgs >= 0.8: return "same basin as NLDI at USGS"
    if r.overlap_nldi_usgs < 0.5: return "check map: likely other stream"
    return "check map"
d["snap_screen"] = d.apply(screen, axis=1)
d[["review_id", "IDS", "name", "state", "status", "snap_method", "bp_area_km2", "drainage_area_km2", "da_pos_km2",
   "nldi_usgs_area_km2", "bp_err_usgs_total", "bp_err_nldi_usgs", "bp_verdict", "overlap_nldi_usgs",
   "snap_screen"]].to_csv(os.path.join(RES, "v1_gages_ssbatch_screen.csv"), index=False)
dl = d[d.bp_area_km2.notna()]
print("snap screen:", dl.snap_screen.value_counts().to_dict())
print(pd.crosstab(dl.bp_verdict, dl.snap_screen).to_string())

# ------------------------------------------------------------------------------------------------- maps
fl = load_flowlines()
geoms = []
for parts in iter_shp_geometries(os.path.join(ROOT, "shapefiles_ricon_crb", "linked_nhdflowlines.shp")):
    pts_ = [p for part in parts for p in part]
    geoms.append(LineString(pts_) if len(pts_) >= 2 else None)
F = gpd.GeoDataFrame(fl[["COMID", "TOTDASQKM"]], geometry=geoms, crs=4326).dropna(subset=["geometry"]).to_crs(5070)
tree = STRtree(F.geometry.values)
to5070 = lambda lon, lat: gpd.GeoSeries(gpd.points_from_xy([lon], [lat]), crs=4326).to_crs(5070).iloc[0]

states = sorted(set(d.loc[d.bp_area_km2.notna(), "state"]))
for st in states:
    if st == "CO" and "--all" not in sys.argv:
        continue
    sel = d[(d.state == st) & d.bp_area_km2.notna() & ~d.snap_screen.eq("matches USGS")].sort_values("review_id")
    if sel.empty:
        print(st, "nothing to draw"); continue
    n = len(sel); ncol = min(4, n); nrow = -(-n // ncol)
    fig, axs = plt.subplots(nrow, ncol, figsize=(4.2 * ncol, 4.4 * nrow), squeeze=False)
    for ax in axs.flat: ax.set_axis_off()
    for ax, r in zip(axs.flat, sel.itertuples()):
        p = pts[pts.review_id == r.review_id].iloc[0]
        u = to5070(p.usgs_lon, p.usgs_lat)
        win = box(u.x - HALF_M, u.y - HALF_M, u.x + HALF_M, u.y + HALF_M)
        if r.review_id in B: gpd.GeoSeries([B[r.review_id].intersection(win)]).plot(ax=ax, color="#9ecae1", alpha=0.6)
        if r.review_id in N: gpd.GeoSeries([N[r.review_id].boundary.intersection(win)]).plot(ax=ax, color="#e6550d", lw=1.2)
        idx = tree.query(win)
        sub = F.iloc[idx]
        for g, a in zip(sub.geometry, sub.TOTDASQKM):
            x, y = g.intersection(win).xy if g.intersection(win).geom_type == "LineString" else ([], [])
            ax.plot(x, y, color="#08306b", lw=0.4 + 0.5 * np.log10(max(a, 1)))
        slon, slat = CORR[r.review_id] if r.review_id in corrected and r.review_id in CORR else (p.lon, p.lat)
        s = to5070(slon, slat); ax.plot(s.x, s.y, "kx", ms=8, mew=2)
        ax.plot(u.x, u.y, marker="*", color="gold", mec="k", ms=14)
        rn = nodes[nodes.IDS == r.IDS]
        if len(rn):
            q = to5070(rn.LONGITUDE.iat[0], rn.LATITUDE.iat[0]); ax.plot(q.x, q.y, "o", color="red", ms=5)
        ax.set_xlim(u.x - HALF_M, u.x + HALF_M); ax.set_ylim(u.y - HALF_M, u.y + HALF_M); ax.set_aspect("equal")
        f = lambda v: "n/a" if pd.isna(v) else f"{v:,.1f}"
        ax.set_title(f"{r.review_id} {r.name[:30]}\nbatch {f(r.bp_area_km2)} | USGS {f(r.drainage_area_km2)} | "
                     f"NLDI@USGS {f(r.nldi_usgs_area_km2)} km²\noverlap {f(r.overlap_nldi_usgs)}; {r.snap_screen}", fontsize=7.5)
    fig.suptitle(f"{st}: batch basins that don't match USGS (blue = batch basin, orange = NLDI basin at USGS location, "
                 f"star = USGS, x = submitted point, red = RICON; 4 km window)", fontsize=9)
    fig.tight_layout(rect=[0, 0, 1, 0.975])
    out = os.path.join(SSB, f"{st}_results_check.png")
    fig.savefig(out, dpi=110); plt.close(fig)
    print("wrote", out, n, "panels")
