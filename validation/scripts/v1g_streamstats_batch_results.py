"""
v1g_streamstats_batch_results.py -- read the StreamStats Batch Processor results for the flagged gauges and compare areas.

Input: the result zips Shana saves in streamstats_batch/ (<ST>_ricon_flagged_gauges<batch>.zip, each with one file
geodatabase). Layers used: GlobalWatershedPoint (the point StreamStats delineated from) and GlobalWatershed (the basin,
DRNAREA in sq mi). `Name` is the ID field of the submitted shapefile, matched to the gauge through
streamstats_batch/streamstats_batch_points.csv. Re-run as more states come back.

Corrections: a result of a correction batch (<ST>_ricon_flagged_gauges_corrections<batch>.zip, from the file built by
v1h_streamstats_corrections.py) is matched through <ST>_corrections_points.csv (its IDs are 1..n, not the first file's)
and replaces the first-batch values of those gauges; the first-batch area, file and status are kept in first_* columns,
`corrected` marks them, and their basin in the GeoPackage is the corrected one (column `source`). One correction result
per state.

Per gauge: DRNAREA (km2), the basin polygon's geodesic area (a check on DRNAREA, and the area used when DRNAREA is
missing), the distance from the submitted point to the delineated point, and the comparison with:
  - USGS total and contributing area (results/v1_gages_recheck.csv, from usgs_sites_crb.parquet),
  - NHDPlusV2 at RICON's point (da_pos_km2, interpolated on RICON's flowline),
  - NLDI basins at RICON's point and at the USGS location (00_reference/nldi_gage_basins.gpkg, via the recheck table),
  - the 10-gauge StreamStats spot check (ss_drnarea_km2), where it exists.
Classes use the GSIM thresholds of v1_gages.py (High < 5%, Medium 5-10%, Low 10-50%, Caution >= 50%).

Usage (from validation/scripts/): python3 v1g_streamstats_batch_results.py [--zips DIR] [--out DIR]
  --zips: folder with the result zips (default streamstats_batch/); --out: write the csv, json and gpkg there instead
  (for tests; the manifest is then not touched).

Outputs: results/v1_gages_ssbatch.csv (all 111 gauges; status says which aren't back yet), v1_gages_ssbatch_summary.json,
00_reference/streamstats_batch_basins.gpkg (layer "basins", WGS 84) with a manifest row. Nothing in gage_review/ is written.
"""
import argparse, glob, hashlib, json, os, re, shutil, tempfile, zipfile
from datetime import date
import numpy as np
import pandas as pd
import geopandas as gpd
from pyproj import Geod

import sys
HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
from common import VAL                                    # $RICON_DATA/validation
REF = os.path.join(VAL, "00_reference")
SSB = os.path.join(VAL, "streamstats_batch")
RES = os.path.join(VAL, "results")
SQMI_KM2 = 2.589988110336
GEOD = Geod(ellps="WGS84")
MATCH = 0.10                                                   # "matches" = within 10%


def da_class(err):
    if pd.isna(err):
        return ""
    a = abs(err)
    return "High" if a < 0.05 else "Medium" if a < 0.10 else "Low" if a < 0.50 else "Caution"


def rel(a, b):
    return (a - b) / b if pd.notna(a) and pd.notna(b) and b > 0 else np.nan


def read_result(z, p):
    """Basins and points of one result zip; p = the submitted points (ID, review_id, site_no, lon, lat)."""
    st = os.path.basename(z)[:2]
    tmp = tempfile.mkdtemp(prefix=f"ssres_{st}_")
    try:
        with zipfile.ZipFile(z) as zf:
            zf.extractall(tmp)
        gdb = glob.glob(os.path.join(tmp, "*.gdb"))
        assert len(gdb) == 1, f"{z}: expected one .gdb"
        ws = gpd.read_file(gdb[0], layer="GlobalWatershed")
        wp = gpd.read_file(gdb[0], layer="GlobalWatershedPoint")
    finally:
        shutil.rmtree(tmp)
    ws = ws[ws.GlobalWshd == 1].copy()
    for d in (ws, wp):
        d["ID"] = pd.to_numeric(d.Name, errors="coerce").astype("Int64")
    assert ws.ID.is_unique and wp.ID.is_unique, f"{z}: duplicate IDs"
    p = p.copy()
    p["ID"] = p.ID.astype("Int64")
    unknown = set(ws.ID) - set(p.ID)
    assert not unknown, f"{z}: IDs not in the submitted file: {sorted(unknown)}"
    w84 = ws.to_crs("EPSG:4326")
    ws["bp_poly_km2"] = w84["bp_poly_km2"] = [abs(GEOD.geometry_area_perimeter(g)[0]) / 1e6 for g in w84.geometry]
    wp84 = wp.to_crs("EPSG:4326")
    wp["bp_lon"], wp["bp_lat"] = wp84.geometry.x, wp84.geometry.y
    out = p[["review_id", "ID", "lon", "lat"]].merge(
        ws[["ID", "DRNAREA", "bp_poly_km2", "WarningMsg", "Edited"]], on="ID", how="left").merge(
        wp[["ID", "bp_lon", "bp_lat", "WarningMsg"]].rename(columns={"WarningMsg": "point_warning"}), on="ID", how="left")
    out["bp_point_shift_m"] = [GEOD.inv(a, b, c, d)[2] if pd.notna(c) else np.nan
                               for a, b, c, d in zip(out.lon, out.lat, out.bp_lon, out.bp_lat)]
    out["result_file"] = os.path.basename(z)
    basins = w84.merge(p[["ID", "review_id", "site_no"]], on="ID")[["review_id", "site_no", "ID", "DRNAREA", "bp_poly_km2", "geometry"]]
    basins["state"] = st
    return out.drop(columns=["lon", "lat"]), basins


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--zips", default=SSB)
    ap.add_argument("--out", default=None)
    args = ap.parse_args()
    out_res = args.out or RES
    out_ref = args.out or REF
    pts = pd.read_csv(os.path.join(SSB, "streamstats_batch_points.csv"), dtype={"site_no": str})
    rc = pd.read_csv(os.path.join(RES, "v1_gages_recheck.csv"), dtype={"IDS": str})
    names = sorted(os.listdir(args.zips))
    zips = [os.path.join(args.zips, n) for n in names if re.fullmatch(r"[A-Z]{2}_ricon_flagged_gauges\d+\.zip", n)]
    czips = [os.path.join(args.zips, n) for n in names if re.fullmatch(r"[A-Z]{2}_ricon_flagged_gauges_corrections\d+\.zip", n)]
    assert zips, f"no result zips in {args.zips}"

    def summary(z, o):
        print(f"{os.path.basename(z)}: {o.DRNAREA.notna().sum()} basins with DRNAREA, "
              f"{(o.DRNAREA.isna() & o.bp_poly_km2.notna()).sum()} without, {o.bp_poly_km2.isna().sum()} with no basin, of {len(o)} points")

    got, basins = [], []
    for z in zips:
        st = os.path.basename(z)[:2]
        o, b = read_result(z, pts[(pts.state == st) & pts.in_shapefile])
        summary(z, o)
        got.append(o); basins.append(b.assign(source="first batch"))
    got = pd.concat(got, ignore_index=True)
    assert got.review_id.is_unique, "a gauge appears in two result files"

    corr_pts = []
    assert len({os.path.basename(z)[:2] for z in czips}) == len(czips), "more than one correction result for a state"
    for z in czips:
        st = os.path.basename(z)[:2]
        cp = pd.read_csv(os.path.join(SSB, f"{st}_corrections_points.csv"), dtype={"site_no": str})
        o, b = read_result(z, cp)
        summary(z, o)
        first = got.set_index("review_id").loc[o.review_id]               # every corrected gauge must have a first result
        keep = first[["result_file", "DRNAREA", "bp_poly_km2"]].rename(columns=lambda c: f"first_{c}").reset_index()
        got = pd.concat([got[~got.review_id.isin(o.review_id)], o.merge(keep, on="review_id")], ignore_index=True)
        basins = [bb[~bb.review_id.isin(o.review_id)] for bb in basins] + [b.assign(source=f"correction {os.path.basename(z)}")]
        corr_pts.append(cp.assign(state=st))
    got["corrected"] = got.review_id.isin(pd.concat(corr_pts).review_id) if corr_pts else False

    d = pts[["review_id", "IDS", "site_no", "name", "state", "in_shapefile", "shift_m", "snap_method", "exclude_code", "flags"]].merge(
        rc[["review_id", "drainage_area_km2", "contributing_drainage_area_km2", "COMID", "GNIS_NAME", "da_pos_km2",
            "interp_class_total", "nldi_ricon_area_km2", "nldi_usgs_area_km2", "nldi_usgs_comid", "nldi_usgs_gnis",
            "nldi_usgs_on_ricon_flowline", "best_da_km2", "best_dist_m", "ss_drnarea_km2"]],
        on="review_id", how="left").merge(got, on="review_id", how="left")
    if corr_pts:                                                       # corrected gauges: the point in the correction file
        cp = pd.concat(corr_pts).set_index("review_id")
        i = d.review_id.isin(cp.index)
        d.loc[i, "shift_m"] = d.loc[i, "review_id"].map(cp.shift_m)
        d.loc[i, "snap_method"] = "correction point " + d.loc[i, "review_id"].map(cp.candidate) + " (v1h_streamstats_corrections.py)"
    d["corrected"] = d.corrected.fillna(False).astype(bool)
    d["first_bp_area_km2"] = (d.first_DRNAREA * SQMI_KM2).fillna(d.first_bp_poly_km2) if "first_DRNAREA" in d else np.nan
    d["bp_drnarea_km2"] = d.DRNAREA * SQMI_KM2
    d["bp_area_km2"] = d.bp_drnarea_km2.fillna(d.bp_poly_km2)          # polygon area where DRNAREA is missing
    d["bp_area_source"] = np.where(d.bp_drnarea_km2.notna(), "DRNAREA", np.where(d.bp_poly_km2.notna(), "polygon", ""))
    d["bp_poly_vs_drnarea"] = [rel(a, b) for a, b in zip(d.bp_poly_km2, d.bp_drnarea_km2)]
    returned = set(got.result_file.str[:2])
    d["status"] = np.select(
        [~d.in_shapefile, ~d.state.isin(returned), d.bp_poly_km2.isna(), d.bp_drnarea_km2.isna()],
        ["not submitted (left out of the batch file)", "state not returned yet", "no basin returned", "basin, no DRNAREA"],
        "delineated")
    d.loc[d.corrected & (d.status == "delineated"), "status"] = "delineated (corrected point)"
    for col, ref in [("usgs_total", "drainage_area_km2"), ("usgs_contrib", "contributing_drainage_area_km2"),
                     ("ricon", "da_pos_km2"), ("nldi_ricon", "nldi_ricon_area_km2"), ("nldi_usgs", "nldi_usgs_area_km2"),
                     ("spotcheck", "ss_drnarea_km2")]:
        d[f"bp_err_{col}"] = [rel(a, b) for a, b in zip(d.bp_area_km2, d[ref])]
    d["bp_class_total"] = d.bp_err_usgs_total.map(da_class)
    d["bp_class_contrib"] = d.bp_err_usgs_contrib.map(da_class)

    def verdict(r):
        if pd.isna(r.bp_area_km2):
            return ""
        m_usgs = (abs(r.bp_err_usgs_total) < MATCH) if pd.notna(r.bp_err_usgs_total) else None
        m_con = pd.notna(r.bp_err_usgs_contrib) and abs(r.bp_err_usgs_contrib) < MATCH
        m_ricon = pd.notna(r.bp_err_ricon) and abs(r.bp_err_ricon) < MATCH
        m_nldi = pd.notna(r.bp_err_nldi_usgs) and abs(r.bp_err_nldi_usgs) < MATCH
        if m_usgs is None and not m_con:
            return "no USGS area; " + ("agrees with RICON's NHDPlusV2 area" if m_ricon else "differs from RICON's NHDPlusV2 area")
        if m_usgs or m_con:
            what = "USGS total" if m_usgs else "USGS contributing"
            return f"agrees with {what}; " + ("RICON also agrees" if m_ricon else "RICON's area differs: placement or NHDPlusV2 area")
        if m_ricon:
            return "agrees with RICON's NHDPlusV2 area, not USGS: USGS area is the outlier (definition)"
        if m_nldi:
            return "agrees with NHDPlusV2 at the USGS location, not USGS or RICON"
        return "agrees with none (USGS, RICON, NLDI at USGS)"
    d["bp_verdict"] = d.apply(verdict, axis=1)

    for c in ("first_result_file",):
        if c not in d:
            d[c] = ""
    cols = ["review_id", "IDS", "site_no", "name", "state", "status", "corrected", "result_file", "ID", "shift_m", "snap_method",
            "exclude_code", "bp_point_shift_m", "bp_drnarea_km2", "bp_poly_km2", "bp_poly_vs_drnarea", "bp_area_km2",
            "bp_area_source", "WarningMsg", "point_warning", "Edited",
            "drainage_area_km2", "contributing_drainage_area_km2", "da_pos_km2", "interp_class_total", "COMID", "GNIS_NAME",
            "nldi_ricon_area_km2", "nldi_usgs_area_km2", "nldi_usgs_comid", "nldi_usgs_gnis", "nldi_usgs_on_ricon_flowline",
            "best_da_km2", "best_dist_m", "ss_drnarea_km2",
            "bp_err_usgs_total", "bp_class_total", "bp_err_usgs_contrib", "bp_class_contrib", "bp_err_ricon",
            "bp_err_nldi_ricon", "bp_err_nldi_usgs", "bp_err_spotcheck", "bp_verdict", "first_result_file", "first_bp_area_km2", "flags"]
    d = d[cols].sort_values("review_id")
    d.to_csv(os.path.join(out_res, "v1_gages_ssbatch.csv"), index=False)

    b = pd.concat(basins, ignore_index=True)
    b = gpd.GeoDataFrame(b, geometry="geometry", crs="EPSG:4326")
    gpkg = os.path.join(out_ref, "streamstats_batch_basins.gpkg")
    if os.path.exists(gpkg):
        os.remove(gpkg)
    b.to_file(gpkg, layer="basins", driver="GPKG")
    if args.out is None:                                               # tests (--out) leave the manifest alone
        man_path = os.path.join(REF, "manifest.csv")
        man = pd.read_csv(man_path, dtype=str)
        man = man[man.dataset != "streamstats_batch_basins"]
        note = "GlobalWatershed layers, reprojected to WGS 84; DRNAREA in sq mi"
        if d.corrected.any():
            note += f"; corrected points for {', '.join(sorted(d.review_id[d.corrected]))}"
        man = pd.concat([man, pd.DataFrame([dict(
            dataset="streamstats_batch_basins", file="streamstats_batch_basins.gpkg",
            source_url="https://streamstats.usgs.gov/ss/ (Batch Processor; result zips in validation/streamstats_batch/)",
            citation="U.S. Geological Survey StreamStats Batch Processor", access_date=str(date.today()),
            filter=f"flagged gauges, states returned: {', '.join(sorted(returned))}", n_rows=str(len(b)),
            size_mb=f"{os.path.getsize(gpkg) / 1e6:.3f}", md5=hashlib.md5(open(gpkg, 'rb').read()).hexdigest(),
            script="v1g_streamstats_batch_results.py", note=note)])])
        man.to_csv(man_path, index=False, quoting=1)

    s = d[d.bp_area_km2.notna()]
    summ = dict(
        date=str(date.today()), result_files=[os.path.basename(z) for z in zips], states_returned=sorted(returned),
        correction_files=[os.path.basename(z) for z in czips], corrected=sorted(d.review_id[d.corrected]),
        status=d.status.value_counts().to_dict(),
        submitted_in_returned_states=int((d.state.isin(returned) & ~d.status.str.startswith("not submitted")).sum()),
        max_bp_point_shift_m=round(float(s.bp_point_shift_m.max()), 2),
        poly_vs_drnarea_max_abs=round(float(s.bp_poly_vs_drnarea.abs().max()), 4),
        class_vs_usgs_total=s.bp_class_total.value_counts().to_dict(),
        verdict=s.bp_verdict.value_counts().to_dict(),
        spotcheck_agreement=s.loc[s.ss_drnarea_km2.notna(), ["review_id", "bp_area_km2", "ss_drnarea_km2"]].round(2).to_dict(orient="records"))
    json.dump(summ, open(os.path.join(out_res, "v1_gages_ssbatch_summary.json"), "w"), indent=1)
    print(json.dumps(summ, indent=1))
