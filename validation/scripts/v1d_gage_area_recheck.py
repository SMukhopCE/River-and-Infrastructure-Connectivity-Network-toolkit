"""
v1d_gage_area_recheck.py -- B3b step 4: drainage-area recheck of the gauges flagged in B3 (plan:
validation/docs/ricon_gauge_area_recheck_plan.md).

One row per flagged gauge with every area side by side, total and contributing kept apart:
  NWIS total / contributing (00_reference/usgs_sites_crb.parquet, via step 1);
  NHDPlusV2 interpolated at RICON's position (v1_gages_v2method.csv, da_pos_km2) and the flowline's range
    [TotDASqKM - AreaSqKM, TotDASqKM];
  NLDI point delineation at RICON's snapped point and at the USGS location (00_reference/nldi_gage_basins.gpkg);
  NHDPlusV2 best reach within 2 km of the USGS location (B3 search);
  StreamStats at the USGS location for the 10 spot-check gauges (00_reference/streamstats_gage_basins.gpkg).
Errors are (area - NWIS) / NWIS, against the total and, separately, the contributing area; classes as in B3
(High < 5%, Medium 5-10%, Low 10-50%, Caution >= 50%).
Checks (plan step 2):
  A. where NLDI's raindrop path from RICON's point reaches RICON's own flowline, the NLDI area lies in
     [TotDASqKM - AreaSqKM, TotDASqKM], allowing RANGE_TOL of TotDASqKM for the 3DEP split and polygon area;
  B. the 58 Caution gauges that are Caution anywhere on their flowline stay Caution with the NLDI area.
Outputs: results/v1_gages_recheck.csv, results/v1_gages_recheck_summary.json. Reads the B4 sheet for review_id only.
"""
import geopandas as gpd
from common import *

REF = os.path.join(VAL, "00_reference")
RANGE_TOL = 0.03
MATCH = 0.10                                   # "matches" = within 10% (the B3 better-reach threshold)


def cls(err):
    if pd.isna(err): return ""
    a = abs(err)
    return "High" if a < 0.05 else "Medium" if a < 0.10 else "Low" if a < 0.50 else "Caution"


g = pd.read_csv(os.path.join(RES, "v1_gages_v2method.csv"), dtype={"IDS": str})
g = g[g.flagged].copy()
sheet = pd.read_csv(os.path.join(VAL, "gage_review", "gage_review.csv"), dtype=str)[["review_id", "IDS"]]
g = g.merge(sheet, on="IDS", how="left")
nl = gpd.read_file(os.path.join(REF, "nldi_gage_basins.gpkg"), layer="basins", ignore_geometry=True)
nl["IDS"] = nl.IDS.astype(str)
for which in ("ricon", "usgs"):
    x = nl[nl.point == which][["IDS", "nldi_comid", "nldi_gnis", "raindrop_m", "nldi_area_km2", "status"]]
    g = g.merge(x.rename(columns={c: f"nldi_{which}_{c.replace('nldi_', '')}" for c in x.columns if c != "IDS"}),
                on="IDS", how="left")
ss_file = os.path.join(REF, "streamstats_gage_basins.gpkg")
ss = gpd.read_file(ss_file, layer="basins", ignore_geometry=True) if os.path.exists(ss_file) else pd.DataFrame(columns=["IDS"])
g = g.merge(ss.reindex(columns=["IDS", "ss_drnarea_km2", "ss_poly_km2", "role", "snap_shift_m", "status"])
              .rename(columns={"role": "ss_role", "snap_shift_m": "ss_snap_shift_m", "status": "ss_status"}),
            on="IDS", how="left")

T, C = g.drainage_area_km2, g.contributing_drainage_area_km2
lo, hi = g.TOTDASQKM - g.AREASQKM, g.TOTDASQKM
for name, a in [("interp", g.da_pos_km2), ("nldi_ricon", g.nldi_ricon_area_km2), ("nldi_usgs", g.nldi_usgs_area_km2),
                ("best", g.best_da_km2), ("ss", g.ss_drnarea_km2)]:
    g[f"{name}_err_total"] = (a - T) / T
    g[f"{name}_class_total"] = g[f"{name}_err_total"].map(cls)
    g[f"{name}_err_contrib"] = (a - C) / C
    g[f"{name}_class_contrib"] = g[f"{name}_err_contrib"].map(cls)
g["caution_total"] = (g.da_class == "Caution") & T.notna()
g["caution_anywhere_on_flowline"] = g.caution_total & ((hi < 0.5 * T) | (lo > 1.5 * T))
g["nldi_ricon_on_ricon_flowline"] = g.nldi_ricon_comid == g.COMID
g["nldi_usgs_on_ricon_flowline"] = g.nldi_usgs_comid == g.COMID
g["nldi_usgs_on_best_reach"] = g.nldi_usgs_comid == g.best_comid
g["nldi_ricon_in_range"] = np.where(g.nldi_ricon_on_ricon_flowline & g.nldi_ricon_area_km2.notna(),
                                    (g.nldi_ricon_area_km2 >= lo - RANGE_TOL * hi) & (g.nldi_ricon_area_km2 <= hi * (1 + RANGE_TOL)),
                                    np.nan)


def usgs_match(r):
    """Does NHDPlusV2 delineated at the USGS location match NWIS (within 10%), and against which area?"""
    if pd.isna(r.drainage_area_km2): return "no NWIS area"
    if pd.isna(r.nldi_usgs_area_km2): return "not delineated"
    if abs(r.nldi_usgs_err_total) < MATCH: return "total"
    if pd.notna(r.nldi_usgs_err_contrib) and abs(r.nldi_usgs_err_contrib) < MATCH: return "contributing only"
    return "neither"
g["nldi_usgs_matches"] = g.apply(usgs_match, axis=1)

cols = ["review_id", "IDS", "monitoring_location_name", "site_type_code", "canal_or_ditch", "flag_reasons",
        "drainage_area_km2", "contributing_drainage_area_km2", "COMID", "GNIS_NAME", "TOTDASQKM", "AREASQKM",
        "da_pos_km2", "interp_err_total", "interp_class_total", "interp_err_contrib", "interp_class_contrib",
        "caution_total", "caution_anywhere_on_flowline",
        "nldi_ricon_comid", "nldi_ricon_gnis", "nldi_ricon_raindrop_m", "nldi_ricon_on_ricon_flowline", "nldi_ricon_area_km2",
        "nldi_ricon_in_range", "nldi_ricon_err_total", "nldi_ricon_class_total", "nldi_ricon_err_contrib",
        "nldi_ricon_class_contrib",
        "usgs_shift_m", "nldi_usgs_comid", "nldi_usgs_gnis", "nldi_usgs_raindrop_m", "nldi_usgs_on_ricon_flowline",
        "nldi_usgs_on_best_reach", "nldi_usgs_area_km2", "nldi_usgs_err_total", "nldi_usgs_class_total",
        "nldi_usgs_err_contrib", "nldi_usgs_class_contrib", "nldi_usgs_matches",
        "best_comid", "best_gnis", "best_dist_m", "best_da_km2", "best_err_total", "best_err_contrib",
        "ss_drnarea_km2", "ss_poly_km2", "ss_role", "ss_snap_shift_m", "ss_err_total", "ss_err_contrib",
        "nldi_ricon_status", "nldi_usgs_status", "ss_status"]
g = g.sort_values("review_id")
g[cols].to_csv(os.path.join(RES, "v1_gages_recheck.csv"), index=False)

# ------------------------------------------------------------------------------------------- summary
ct = lambda a, b: pd.crosstab(a, b).to_dict(orient="index")
ok_r, ok_u = g.nldi_ricon_area_km2.notna(), g.nldi_usgs_area_km2.notna()
on = g[g.nldi_ricon_on_ricon_flowline & ok_r]
out_of_range = on[on.nldi_ricon_in_range == 0]
cw = g[g.caution_anywhere_on_flowline & ok_r]
pos = g[g.caution_total & ~g.caution_anywhere_on_flowline]
cau = g[g.caution_total]
summ = {
    "n_flagged": len(g),
    "nldi_delineated": {"ricon_point": int(ok_r.sum()), "usgs_point": int(ok_u.sum()),
                        "failed": g.loc[~ok_r | ~ok_u, ["IDS", "nldi_ricon_status", "nldi_usgs_status"]].to_dict("records")},
    "nldi_ricon_on_ricon_flowline": int(g.nldi_ricon_on_ricon_flowline.sum()),
    "check_A_in_flowline_range": {"tested": len(on), "in_range": int((on.nldi_ricon_in_range == 1).sum()),
                                  "tolerance_share_of_TotDA": RANGE_TOL,
                                  "outside": out_of_range[["review_id", "IDS", "TOTDASQKM", "AREASQKM",
                                                           "nldi_ricon_area_km2"]].round(2).to_dict("records")},
    "check_B_caution_anywhere_stays_caution": {
        "n": int(g.caution_anywhere_on_flowline.sum()), "delineated": len(cw),
        "still_caution_nldi": int((cw.nldi_ricon_class_total == "Caution").sum()),
        "exceptions": cw.loc[cw.nldi_ricon_class_total != "Caution",
                             ["review_id", "IDS", "da_pos_km2", "nldi_ricon_area_km2", "drainage_area_km2",
                              "nldi_ricon_comid", "COMID"]].round(2).to_dict("records")},
    "position_matters_17": {"n": len(pos), "class_nldi_ricon_total": pos.nldi_ricon_class_total.value_counts().to_dict(),
                            "class_interp_total": pos.interp_class_total.value_counts().to_dict()},
    "class_interp_vs_nldi_ricon_total": ct(g.interp_class_total[ok_r & T.notna()], g.nldi_ricon_class_total[ok_r & T.notna()]),
    "caution_75": {"n": len(cau),
                   "nldi_usgs_matches": cau.nldi_usgs_matches.value_counts().to_dict(),
                   "nldi_usgs_class_total": cau.nldi_usgs_class_total.value_counts().to_dict(),
                   "nldi_usgs_on_ricon_flowline": int(cau.nldi_usgs_on_ricon_flowline.sum()),
                   "nldi_usgs_on_best_reach": int(cau.nldi_usgs_on_best_reach.sum()),
                   "by_canal": ct(cau.canal_or_ditch, cau.nldi_usgs_matches)},
    "all_flagged_nldi_usgs_matches": g.nldi_usgs_matches.value_counts().to_dict(),
    "streamstats": g.loc[g.ss_status.notna(), ["review_id", "IDS", "monitoring_location_name", "drainage_area_km2",
                                               "contributing_drainage_area_km2", "da_pos_km2", "nldi_ricon_area_km2",
                                               "nldi_usgs_area_km2", "best_da_km2", "ss_drnarea_km2", "ss_poly_km2",
                                               "ss_role", "ss_status"]].round(1).to_dict("records"),
    "params": {"range_tol": RANGE_TOL, "match": MATCH,
               "classes": "High <5%, Medium 5-10%, Low 10-50%, Caution >=50% (errors against NWIS total and contributing separately)"},
}
dump_json(summ, "v1_gages_recheck_summary.json")
print(json.dumps(summ, indent=1, default=str))
