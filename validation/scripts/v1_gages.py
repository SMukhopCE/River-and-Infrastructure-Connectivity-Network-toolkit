"""
Step B3 (v2 plan), Task 1: gauge placement.

For each of the 1,656 RICON gauges:
  1. join the USGS drainage area (sq mi -> km2) and the SWIM COMID; report coverage;
  2. drainage area at the gauge's position on its flowline:
       DA_pos = TotDASqKM - AreaSqKM * DISTTONODE / (LengthKM * 1000)   (DISTTONODE in m, fraction clipped to [0, 1]);
  3. classes on |DA_pos - DA_usgs| / DA_usgs (GSIM thresholds): High < 5%, Medium 5-10%, Low 10-50%,
     Caution >= 50% or no USGS area; also by drainage-area size. Total and contributing areas are compared
     separately (B3b, Oct 16; USGS hydrofabric guidance): da_class / da_err are against the USGS total area,
     da_class_contrib / da_err_contrib against the contributing area where USGS gives one. Until Oct 16 the
     script used whichever of the two matched better (51 gauges used the contributing area);
  4. SWIM cross-check: same COMID, else adjacent reach (one link up or down), same river further along
     (same LevelPathID), or different branch; SWIM COMID -9999 = gauge dropped by SWIM;
  5. wrong-branch search, run for every gauge (a superset of the Low/Caution, near-confluence and item-6 gauges):
     every flowline within 2 km of the USGS location, DA interpolated at the closest point, best match kept.
     "Better reach" = a different flowline within 500 m, |err| < 10% and >= 5 points better than RICON's.
     "Near a confluence" = within 1 km of a junction where the joining branch drains >= 10% of this flowline;
  6. the 9 gauges snapped to side-channel flowlines (DIVERGENCE = 2), plus any A4 "re-snap" TO gauges.
Flagged for the B4 review: Caution against the total area (and, where USGS gives a contributing area, Caution
against it too), better reach, side channel, A4 re-snap, SWIM different branch.
Low alone is not flagged: if no nearby reach matches better, the mismatch is not explained by placement.

Inputs: Draingage_area_CO/CombinedPtsInfo.csv, results/flowline_attrs.csv,
        shapefiles_ricon_crb/linked_nhdflowlines.shp, 00_reference/usgs_sites_crb.parquet, swim_crb.parquet,
        divergence_review/divergence_review.csv (read only).
Outputs: results/v1_gages<OUT_TAG>.csv, results/v1_summary<OUT_TAG>.json
"""
import re
import sys
from collections import defaultdict
import numpy as np
from shapely import LineString, Point, STRtree, box
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries

REF = os.path.join(VAL, "00_reference")
SEARCH_KM = 2.0        # wrong-branch search radius
BETTER_MAX_M = 500     # a "better reach" must be this close to the USGS location
CONFLUENCE_KM = 1.0    # "near a confluence": within this distance of a junction ...
BRANCH_SHARE = 0.10    # ... where the joining branch drains at least this share of the gauge's flowline
SQMI_KM2 = 2.589988110336
# B3b plan step 4: write the total/contributing run next to the Oct 3 outputs; set to "" once Shana has reviewed it
OUT_TAG = "_v2method"

# ---------------------------------------------------------------------------------------------- inputs
fl = load_flowlines()
nodes = load_nodes()
g = nodes[nodes.POINTTYPE == "gage"].copy()
usgs = pd.read_parquet(os.path.join(REF, "usgs_sites_crb.parquet"))
swim = pd.read_parquet(os.path.join(REF, "swim_crb.parquet"))
FL = fl.set_index("COMID")
hs2c = dict(zip(fl.HYDROSEQ, fl.COMID))
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNMINORHYD)}
inflow = defaultdict(list)                                # flowlines draining into each flowline
for c, d in list(DN.items()) + list(DNMIN.items()):
    if d: inflow[d].append(c)
TOTDA = dict(zip(fl.COMID, fl.TOTDASQKM))

def da_at(comid, frac_from_up):
    """Drainage area (km2) at a point frac_from_up (0 = upstream end, 1 = downstream end) along a flowline."""
    r = FL.loc[comid]
    return r.TOTDASQKM - r.AREASQKM * (1 - min(max(frac_from_up, 0.0), 1.0))

def da_class(err):
    if pd.isna(err): return "Caution"
    a = abs(err)
    return "High" if a < 0.05 else "Medium" if a < 0.10 else "Low" if a < 0.50 else "Caution"

# ----------------------------------------------------------------------------- 1. joins and coverage
g = g.merge(usgs[["IDS", "in_usgs", "monitoring_location_name", "site_type_code", "drainage_area_km2",
                  "contributing_drainage_area_km2", "lon", "lat"]].rename(columns={"lon": "usgs_lon", "lat": "usgs_lat"}),
            on="IDS", how="left")
g = g.merge(swim[["IDS", "COMID", "QC_final", "SqKm_nwis"]].rename(columns={"COMID": "swim_comid", "QC_final": "swim_qc",
                                                                            "SqKm_nwis": "swim_da_km2"}),
            on="IDS", how="left")
g = g.merge(fl[["COMID", "GNIS_NAME", "LENGTHKM", "AREASQKM", "TOTDASQKM", "DIVERGENCE", "LEVELPATHI", "STREAMORDE"]],
            on="COMID", how="left")

# ------------------------------------------------------------------- 2-3. drainage area at the gauge
frac_to_dn = (g.DISTTONODE / (g.LENGTHKM * 1000)).clip(0, 1)
g["da_pos_km2"] = g.TOTDASQKM - g.AREASQKM * frac_to_dn
# total with total, contributing with contributing; da_ref_km2 / da_err / da_class keep their names (total area)
g["usgs_area_used"] = np.where(g.drainage_area_km2.isna(), "", "total")
g["da_ref_km2"] = g.drainage_area_km2
g["da_err"] = (g.da_pos_km2 - g.drainage_area_km2) / g.drainage_area_km2
g["da_class"] = g.da_err.map(da_class)
g["da_err_contrib"] = (g.da_pos_km2 - g.contributing_drainage_area_km2) / g.contributing_drainage_area_km2
g["da_class_contrib"] = np.where(g.contributing_drainage_area_km2.isna(), "", g.da_err_contrib.map(da_class))
# DA flag: Caution against the total area, and against the contributing area too where USGS gives one
g["da_flag"] = (g.da_class == "Caution") & g.drainage_area_km2.notna() & \
               (g.contributing_drainage_area_km2.isna() | (g.da_class_contrib == "Caution"))
g["da_size"] = pd.cut(g.drainage_area_km2, [0, 100, 1000, 10000, np.inf],
                      labels=["<100", "100-1,000", "1,000-10,000", ">=10,000"], right=False).astype(str)
g.loc[g.drainage_area_km2.isna(), "da_size"] = "no USGS area"

# --------------------------------------------------------------------------- 4. SWIM cross-check
def swim_relation(c, s):
    if pd.isna(s): return ""
    s = int(s)
    if s == -9999: return "swim_no_comid"
    if s == c: return "same_comid"
    if s not in FL.index: return "not_in_crb_flowlines"
    if DN.get(c) == s or DNMIN.get(c) == s or DN.get(s) == c or DNMIN.get(s) == c: return "adjacent_reach"
    if FL.at[s, "LEVELPATHI"] == FL.at[c, "LEVELPATHI"]: return "same_river_further"
    return "different_branch"
g["swim_relation"] = [swim_relation(c, s) for c, s in zip(g.COMID, g.swim_comid)]

# ------------------------------------------------------------------- 6. side channel and A4 re-snaps
g["on_side_channel"] = (g.DIVERGENCE == 2)
dv = pd.read_csv(os.path.join(VAL, "divergence_review", "divergence_review.csv"), dtype=str).fillna("")
resnap = set(dv.loc[dv.decision_add_skip_resnap_unsure.str.strip() == "re-snap", "TO_NODE"])
g["a4_resnap"] = g.IDS.isin(resnap)

# ------------------------------------------------------------ 5. near confluence + wrong-branch search
def up_conf(c):        # a sizeable branch joins at the upstream end (the smaller inflow vs this flowline)
    ins = sorted(TOTDA.get(x, 0) for x in inflow.get(c, []))
    return len(ins) >= 2 and ins[-2] >= BRANCH_SHARE * TOTDA[c]
def dn_conf(c):        # this flowline joins a sizeable other stream at its downstream end
    d = DN.get(c, 0)
    others = [TOTDA.get(x, 0) for x in inflow.get(d, []) if x != c]
    return bool(others) and max(others) >= BRANCH_SHARE * TOTDA[c]
g["near_confluence"] = ((g.DISTFROMNODE / 1000 <= CONFLUENCE_KM) & g.COMID.map(up_conf)) | \
                       ((g.DISTTONODE / 1000 <= CONFLUENCE_KM) & g.COMID.map(dn_conf))
g["searched"] = True   # cheap enough to search every gauge (superset of Low/Caution, near confluence, item 6)

print("Reading flowline geometry ...")
geoms = []
for parts in iter_shp_geometries(os.path.join(ROOT, "shapefiles_ricon_crb", "linked_nhdflowlines.shp")):
    pts = [p for part in parts for p in part]
    geoms.append(LineString(pts) if len(pts) >= 2 else None)
comids = fl.COMID.values
keep = [i for i, x in enumerate(geoms) if x is not None]
tree = STRtree([geoms[i] for i in keep])
digitized_down = (fl.FLOWDIR.values == "With Digitized")

def local_km(lon0, lat0):
    kx, ky = 111.32 * np.cos(np.radians(lat0)), 110.57
    return lambda xy: np.column_stack([(xy[:, 0] - lon0) * kx, (xy[:, 1] - lat0) * ky])

rows = []
for r in g[g.searched].itertuples():
    lon, lat = (r.usgs_lon, r.usgs_lat) if pd.notna(r.usgs_lon) else (r.LONGITUDE, r.LATITUDE)
    to_km = local_km(lon, lat)
    dlat = SEARCH_KM / 110.57; dlon = SEARCH_KM / (111.32 * np.cos(np.radians(lat)))
    idx = [keep[j] for j in tree.query(box(lon - dlon, lat - dlat, lon + dlon, lat + dlat))]
    ricon_i = int(np.flatnonzero(comids == r.COMID)[0])
    if ricon_i not in idx: idx.append(ricon_i)
    cands = []
    for i in idx:
        line = LineString(to_km(np.asarray(geoms[i].coords)))
        dist = line.distance(Point(0, 0))
        if dist > SEARCH_KM and i != ricon_i: continue
        f = line.project(Point(0, 0), normalized=True)
        if not digitized_down[i]: f = 1 - f
        da = da_at(comids[i], f)
        err = (da - r.da_ref_km2) / r.da_ref_km2 if pd.notna(r.da_ref_km2) else np.nan
        cands.append((comids[i], dist, da, err))
    c = pd.DataFrame(cands, columns=["comid", "dist_km", "da", "err"])
    if c.err.notna().any():
        best = c.loc[(c.err.abs() + 1e-9 * c.dist_km).idxmin()]
    else:
        best = c.loc[c.dist_km.idxmin()]           # no USGS area: report the nearest flowline only
    rows.append(dict(IDS=r.IDS, n_candidates=len(c), best_comid=int(best.comid), best_dist_m=round(best.dist_km * 1000, 1),
                     best_da_km2=best.da, best_err=best.err,
                     ricon_dist_m=round(c.loc[c.comid == r.COMID, "dist_km"].min() * 1000, 1)))
S = pd.DataFrame(rows)
g = g.merge(S, on="IDS", how="left")
g["best_gnis"] = g.best_comid.map(lambda c: FL.at[c, "GNIS_NAME"] if pd.notna(c) else "")
g["best_is_ricon"] = g.best_comid == g.COMID
g["best_is_swim"] = g.best_comid == g.swim_comid
# a better reach: a different flowline near the USGS location matches the area within 10%, >= 5 points better
g["better_reach_found"] = (~g.best_is_ricon & g.best_err.notna() & (g.best_err.abs() < 0.10)
                           & (g.best_err.abs() <= g.da_err.abs() - 0.05) & (g.best_dist_m <= BETTER_MAX_M)).fillna(False)

g["canal_or_ditch"] = g.site_type_code.isin(["ST-CA", "ST-DCH"])
# how far RICON's gauge coordinates (2020 inputs) are from the current USGS location
g["usgs_shift_m"] = (np.hypot((g.usgs_lon - g.LONGITUDE) * 111.32 * np.cos(np.radians(g.LATITUDE)),
                              (g.usgs_lat - g.LATITUDE) * 110.57) * 1000).round(1)
g["flagged"] = g.da_flag | g.better_reach_found | \
               g.on_side_channel | g.a4_resnap | (g.swim_relation == "different_branch")
def reasons(r):
    out = []
    if pd.notna(r.drainage_area_km2) and r.da_class in ("Low", "Caution"):
        con = f", contributing {r.da_err_contrib * 100:+.0f}% {r.da_class_contrib.lower()}" if r.da_class_contrib else ""
        out.append(f"DA {r.da_class.lower()} ({r.da_err * 100:+.0f}% of total{con})")
    if r.better_reach_found: out.append("better reach within 500 m")
    if r.on_side_channel: out.append("on side channel")
    if r.a4_resnap: out.append("A4 re-snap")
    if r.swim_relation == "different_branch": out.append("SWIM on different branch")
    if r.swim_qc in ("Drop", "Move"): out.append(f"SWIM QC {r.swim_qc}")
    if r.canal_or_ditch: out.append("canal/ditch site")
    if r.usgs_shift_m > 500: out.append(f"USGS location {r.usgs_shift_m / 1000:.1f} km from RICON's")
    return "; ".join(out)
g["flag_reasons"] = g.apply(reasons, axis=1)

cols = ["IDS", "NAME", "monitoring_location_name", "site_type_code", "canal_or_ditch", "LONGITUDE", "LATITUDE",
        "usgs_lon", "usgs_lat", "usgs_shift_m", "COMID", "GNIS_NAME", "STREAMORDE", "DIVERGENCE", "DISTFROMNODE", "DISTTONODE",
        "TOTDASQKM", "AREASQKM", "da_pos_km2", "drainage_area_km2", "contributing_drainage_area_km2", "usgs_area_used",
        "da_ref_km2", "da_err", "da_class", "da_err_contrib", "da_class_contrib", "da_flag",
        "da_size", "swim_comid", "swim_qc", "swim_da_km2", "swim_relation", "on_side_channel", "a4_resnap",
        "near_confluence", "searched", "n_candidates", "ricon_dist_m", "best_comid", "best_gnis", "best_dist_m",
        "best_da_km2", "best_err", "best_is_ricon", "best_is_swim", "better_reach_found", "flagged", "flag_reasons"]
g[cols].sort_values("IDS").to_csv(os.path.join(RES, f"v1_gages{OUT_TAG}.csv"), index=False)

# ------------------------------------------------------------------------------------------- summary
has = g.drainage_area_km2.notna()
sw = g[g.swim_comid.notna()]
summ = {
    "n_gauges": len(g),
    "coverage": {"usgs_record": int(g.in_usgs.fillna(False).sum()), "usgs_drainage_area": int(has.sum()),
                 "swim": int(len(sw)), "canal_or_ditch": int(g.canal_or_ditch.sum())},
    "da_class": g.da_class.value_counts().to_dict(),
    "da_class_with_usgs_area": g[has].da_class.value_counts().to_dict(),
    "da_class_by_size": pd.crosstab(g.da_size, g.da_class).to_dict(orient="index"),
    "da_class_contrib": g.loc[g.contributing_drainage_area_km2.notna(), "da_class_contrib"].value_counts().to_dict(),
    "da_class_total_vs_contrib": pd.crosstab(g.da_class[g.da_class_contrib != ""],
                                             g.da_class_contrib[g.da_class_contrib != ""]).to_dict(orient="index"),
    "n_contrib_area": int(g.contributing_drainage_area_km2.notna().sum()),
    "n_contrib_lt_total": int((g.contributing_drainage_area_km2 < g.drainage_area_km2).sum()),
    "da_flag": int(g.da_flag.sum()),
    "caution_total_not_caution_contrib": int(((g.da_class == "Caution") & g.drainage_area_km2.notna() & ~g.da_flag).sum()),
    "median_abs_err_pct": round(float(g.da_err.abs().median() * 100), 2),
    "swim": {"relation": sw.swim_relation.value_counts().to_dict(),
             "same_comid_share": round(float((sw.swim_relation == "same_comid").mean()), 4),
             "qc_final": sw.swim_qc.value_counts().to_dict()},
    "on_side_channel": int(g.on_side_channel.sum()), "a4_resnap": int(g.a4_resnap.sum()),
    "near_confluence": int(g.near_confluence.sum()), "searched": int(g.searched.sum()),
    "better_reach_found": int(g.better_reach_found.sum()),
    "flagged": int(g.flagged.sum()),
    "flag_reason_counts": pd.Series([re.sub(r"[\d.]+ km", "> 0.5 km", x.split(" (")[0]) for s in g.loc[g.flagged, "flag_reasons"] for x in s.split("; ")]).value_counts().to_dict(),
    "usgs_area_used": g.usgs_area_used.value_counts().to_dict(),
    "low_not_flagged": int(((g.da_class == "Low") & ~g.flagged).sum()),
    "usgs_shift_m": {"median": float(g.usgs_shift_m.median()), "over_500m": int((g.usgs_shift_m > 500).sum()),
                     "over_1km": int((g.usgs_shift_m > 1000).sum()),
                     "over_500m_flagged": int(((g.usgs_shift_m > 500) & g.flagged).sum())},
    "params": {"search_km": SEARCH_KM, "better_max_m": BETTER_MAX_M, "confluence_km": CONFLUENCE_KM,
               "branch_share": BRANCH_SHARE,
               "classes": "High <5%, Medium 5-10%, Low 10-50%, Caution >=50% or no USGS area",
               "better_reach": "different flowline within 500 m, |err| < 10% and >= 5 points better than RICON's"},
}
dump_json(summ, f"v1_summary{OUT_TAG}.json")
print(json.dumps(summ, indent=2, default=str))
