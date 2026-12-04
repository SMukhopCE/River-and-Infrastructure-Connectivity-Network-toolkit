"""
v1h_streamstats_corrections.py -- candidate batch points for gauges whose StreamStats batch point is on the wrong branch.

Shana's request (after the CO batch results): for GR005, GR015, GR024 and GR088, find candidate stream cells on the
gauged branch, delineate each with the StreamStats single-point service, map the options, and build a CO correction
zip once she picks. The service gives the same basin as the Batch Processor for the same point (checked on GR024:
8,538,800 m2 both ways).

Usage (from validation/scripts/):
    python3 v1h_streamstats_corrections.py candidates CO GR005 GR015 GR024 GR088
    python3 v1h_streamstats_corrections.py candidates UT GR016 GR028 --centre usgs --rings 20-60,60-100,100-140,140-200 --nldi
    python3 v1h_streamstats_corrections.py map CO                             # redraw the map only
    python3 v1h_streamstats_corrections.py build CO GR005=C2 GR015=C1 ...     # after Shana picks

Candidates: the stream cells (grid window saved by v1e_streamstats_batch.py) in rings (RINGS_M) around a centre
point; each 8-connected run of cells in a ring is one branch crossing it and gives one candidate, its cell nearest the
centre. Two rings, because branches that join just outside the inner ring cross it as one run (GR088). Candidates whose
basin is within SAME_AREA of an earlier candidate's are dropped (same branch). Centre = the submitted point (it sits on the confluence), or for a gauge in CENTRE_NLDI the
NLDI-route point (GR015: the submitted point is on a stub; the NLDI-route point is on the junction with the main
channel). The submitted point is kept as candidate C0 for comparison.
Second round (Shana, Oct 22: the 11 other batch snap errors, GR016 ... GR102): there the batch point sits on a gully or
side channel up to about 110 m from the river rather than at a confluence, so the rings are centred on the USGS location
(--centre usgs), reach 200 m (--rings), and the NLDI-route point (StreamStats snap from where the NLDI raindrop path meets
the NHDPlusV2 flowline, cached by v1e) is added as a candidate when it lies inside the gauge's grid window (--nldi).
Each candidate is delineated
(ss-delineate/v1/delineate/sshydro/<ST>); area = geodesic area of the global watershed polygon.

Outputs (streamstats_batch/): <ST>_corrections_candidates.csv, <ST>_corrections_candidates.gpkg (layers "candidates",
"basins"), <ST>_corrections_options.png; after "build": <ST>_ricon_flagged_gauges_corrections.zip (same fields as the
first batch file, ID 1..n, REVIEW_ID tells which gauge). Nothing in gage_review/ or results/ is written.
"""
import json, os, sys, time, urllib.parse, urllib.request
import numpy as np
import pandas as pd
import geopandas as gpd
import rasterio
from scipy import ndimage
from pyproj import CRS, Geod, Transformer
from shapely.geometry import shape, Point
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import v1e_streamstats_batch as v1e                       # write_zip, check_zip, paths

from common import VAL                                    # $RICON_DATA/validation
SSB = os.path.join(VAL, "streamstats_batch")
GRIDS = os.path.join(VAL, "00_reference", "streamstats_grids")
GEOD = Geod(ellps="WGS84")
RINGS_M = [(50, 90), (100, 140)]
SAME_AREA = 0.005                                        # candidates within 0.5% of an earlier one's area are dropped
CENTRE_NLDI = {"GR015"}


def delineate(st, lon, lat):
    q = urllib.parse.urlencode({"lat": f"{lat:.8f}", "lon": f"{lon:.8f}"})
    for attempt in (1, 2):
        try:
            with urllib.request.urlopen(f"https://streamstats.usgs.gov/ss-delineate/v1/delineate/sshydro/{st}?{q}", timeout=240) as r:
                d = json.loads(r.read())
            break
        except Exception as e:
            print(f"    delineate attempt {attempt}: {type(e).__name__} {str(e)[:100]}", flush=True)
            time.sleep(5 * attempt)
    else:
        return None, None, "request failed"
    ws = pt = None
    for fc in d.get("bcrequest", {}).get("wsresp", {}).get("featurecollection", [[]])[0]:
        for f in fc.get("feature", {}).get("features", []):
            if fc.get("name") == "globalwatershed" and f.get("properties", {}).get("GlobalWshd") == 1:
                ws = f
            if fc.get("name") == "globalwatershedpoint":
                pt = f
    if ws is None:
        return None, None, "no global watershed"
    msg = (ws["properties"].get("WarningMsg") or "").strip(", ")
    return shape(ws["geometry"]), (pt["geometry"]["coordinates"] if pt else None), msg


def candidates(st, ids, centre="submitted", rings=None, with_nldi=False):
    pts = pd.read_csv(os.path.join(SSB, "streamstats_batch_points.csv"), dtype={"site_no": str})
    info = json.load(open(os.path.join(GRIDS, st, "grid_info.json")))
    crs = CRS.from_wkt(info["crs_wkt"])
    to_grid = Transformer.from_crs("EPSG:4326", crs, always_xy=True)
    to_wgs = Transformer.from_crs(crs, "EPSG:4326", always_xy=True)
    rows, basins = [], []
    for rid in ids:
        r = pts[pts.review_id == rid].iloc[0]
        assert r.state == st, f"{rid} is in {r.state}"
        with rasterio.open(os.path.join(GRIDS, st, "windows", f"{r.site_no}.tif")) as w:
            a, t = w.read(1), w.transform
        if centre == "usgs":
            cx, cy = to_grid.transform(r.usgs_lon, r.usgs_lat)
        else:
            cx, cy = to_grid.transform(r.nldi_snap_lon, r.nldi_snap_lat) if rid in CENTRE_NLDI else (r.grid_x, r.grid_y)
        rr, cc = np.indices(a.shape)
        xs, ys = t * (cc + 0.5, rr + 0.5)
        dist = np.hypot(xs - cx, ys - cy)
        cands = [(r.grid_x, r.grid_y, "submitted point")]
        if with_nldi and pd.notna(r.nldi_snap_lon):
            nx, ny = to_grid.transform(r.nldi_snap_lon, r.nldi_snap_lat)
            c_, r_ = ~t * (nx, ny)
            if 0 <= c_ < a.shape[1] and 0 <= r_ < a.shape[0]:
                nx, ny = t * (np.floor(c_) + 0.5, np.floor(r_) + 0.5)          # centre of its cell
                if v1e.cell_value(a, t, nx, ny) != 1:
                    p = v1e.nearest_stream(a, t, nx, ny, v1e.FIX_M)
                    nx, ny = (p[0], p[1]) if p else (np.nan, np.nan)
                if nx == nx:
                    cands.append((float(nx), float(ny), "NLDI-route point"))
        for lo, hi in (rings or RINGS_M):
            lab, n = ndimage.label((a == 1) & (dist <= hi) & (dist > lo), structure=np.ones((3, 3)))
            for k in range(1, n + 1):
                m = lab == k
                if m.sum() < 2:                                # stray cell at the ring edge
                    continue
                i = np.argmin(np.where(m, dist, np.inf))
                cands.append((float(xs.flat[i]), float(ys.flat[i]), f"ring {lo}-{hi} m, branch {k}"))
        print(f"{rid} {r['name']}: {len(cands) - 1} ring crossings", flush=True)
        areas = []
        for x, y, how in cands:
            lon, lat = to_wgs.transform(x, y)
            geom, ptc, msg = delineate(st, lon, lat)
            area = abs(GEOD.geometry_area_perimeter(geom)[0]) / 1e6 if geom is not None else np.nan
            if any(abs(area - b0) <= SAME_AREA * b0 for b0 in areas):
                print(f"  ({how}: {area:.2f} km2, same basin as an earlier candidate)", flush=True)
                continue
            areas.append(area)
            cid = f"C{len(areas) - 1}"
            moved = GEOD.inv(lon, lat, ptc[0], ptc[1])[2] if ptc else np.nan
            shift = GEOD.inv(r.usgs_lon, r.usgs_lat, lon, lat)[2]
            rows.append(dict(review_id=rid, site_no=r.site_no, name=r["name"], candidate=cid, how=how, grid_x=x, grid_y=y,
                             lon=lon, lat=lat, shift_from_usgs_m=round(shift, 1), area_km2=round(area, 3),
                             service_moved_point_m=round(moved, 2) if moved == moved else np.nan, warning=msg))
            print(f"  {cid} {how}: {area:.2f} km2, {shift:.0f} m from USGS", flush=True)
            if geom is not None:
                basins.append(dict(review_id=rid, candidate=cid, area_km2=area, geometry=geom))
            time.sleep(0.5)
    c = pd.DataFrame(rows)
    rc = pd.read_csv(os.path.join(VAL, "results", "v1_gages_recheck.csv"))[["review_id", "drainage_area_km2", "da_pos_km2", "nldi_usgs_area_km2"]]
    c = c.merge(rc, on="review_id", how="left")
    c["err_usgs_total"] = ((c.area_km2 - c.drainage_area_km2) / c.drainage_area_km2).round(3)
    c.to_csv(os.path.join(SSB, f"{st}_corrections_candidates.csv"), index=False)
    gp = os.path.join(SSB, f"{st}_corrections_candidates.gpkg")
    if os.path.exists(gp):
        os.remove(gp)
    gpd.GeoDataFrame(c.drop(columns=["grid_x", "grid_y"]), geometry=gpd.points_from_xy(c.grid_x, c.grid_y), crs=crs) \
        .to_file(gp, layer="candidates", driver="GPKG")
    gpd.GeoDataFrame(pd.DataFrame(basins), geometry="geometry", crs="EPSG:4326").to_file(gp, layer="basins", driver="GPKG")
    options_map(st, c, gpd.GeoDataFrame(pd.DataFrame(basins), geometry="geometry", crs="EPSG:4326").to_crs(crs), pts, to_grid)
    return c


def options_map(st, c, b, pts, to_grid):
    ids = list(dict.fromkeys(c.review_id))
    fig, axs = plt.subplots(len(ids), 2, figsize=(11, 5.2 * len(ids) + 0.8), squeeze=False,
                            gridspec_kw=dict(width_ratios=[1, 1]))
    colours = plt.cm.tab20.colors
    for row, rid in zip(axs, ids):
        r = pts[pts.review_id == rid].iloc[0]
        cc = c[c.review_id == rid]
        with rasterio.open(os.path.join(GRIDS, st, "windows", f"{r.site_no}.tif")) as w:
            a, t = w.read(1), w.transform
        ux, uy = to_grid.transform(r.usgs_lon, r.usgs_lat)
        ax = row[0]                                            # close-up: candidates on the stream grid
        ax.imshow(np.where(a == 1, 1, np.nan), extent=[t.c, t.c + t.a * a.shape[1], t.f + t.e * a.shape[0], t.f],
                  cmap="Blues", vmin=0, vmax=1.3, interpolation="nearest")
        ax.plot(ux, uy, "k*", ms=14, zorder=5)
        for k, (_, q) in enumerate(cc.iterrows()):
            ax.plot(q.grid_x, q.grid_y, "o", ms=9, mfc=colours[k], mec="k", zorder=6)
            ax.annotate(q.candidate, (q.grid_x, q.grid_y), xytext=(6, 6), textcoords="offset points", fontsize=10, weight="bold",
                        color=colours[k])
        xx, yy = list(cc.grid_x) + [ux], list(cc.grid_y) + [uy]              # square view holding all candidates
        half = max(150, (max(xx) - min(xx)) / 2 + 80, (max(yy) - min(yy)) / 2 + 80)
        mx, my = (max(xx) + min(xx)) / 2, (max(yy) + min(yy)) / 2
        ax.set_xlim(mx - half, mx + half); ax.set_ylim(my - half, my + half); ax.set_xticks([]); ax.set_yticks([])
        ax.set_title(f"{rid} {r['name']}\nUSGS {cc.drainage_area_km2.iloc[0]:.1f} km², RICON {cc.da_pos_km2.iloc[0]:.1f}, "
                     f"NHDPlusV2 at USGS {cc.nldi_usgs_area_km2.iloc[0]:.1f}  ({2 * half:.0f} x {2 * half:.0f} m)", fontsize=9)
        ax = row[1]                                            # basins of the candidates
        for k, (_, q) in enumerate(cc.iterrows()):
            bb = b[(b.review_id == rid) & (b.candidate == q.candidate)]
            if len(bb):
                bb.boundary.plot(ax=ax, color=colours[k], lw=2.2 - 0.3 * k)
        ax.plot(ux, uy, "k*", ms=10)
        ax.set_aspect("equal"); ax.set_xticks([]); ax.set_yticks([])
        txt = "\n".join(f"{q.candidate}: {q.area_km2:.2f} km² ({q.err_usgs_total * 100:+.0f}% vs USGS), {q.shift_from_usgs_m:.0f} m from USGS"
                        for _, q in cc.iterrows())
        ax.set_title("StreamStats basin of each candidate", fontsize=9)
        ax.text(0.01, 0.01, txt, transform=ax.transAxes, fontsize=8, va="bottom",
                bbox=dict(facecolor="white", alpha=0.85, edgecolor="none"))
    fig.suptitle(f"{st}: candidate batch points (black star = USGS location; C0 = point in the first batch file)", fontsize=10)
    h = 5.2 * len(ids) + 0.8
    fig.subplots_adjust(left=0.01, right=0.99, top=1 - 1.0 / h, bottom=0.1 / h, wspace=0.04, hspace=0.25)
    fig.savefig(os.path.join(SSB, f"{st}_corrections_options.png"), dpi=105)
    plt.close(fig)


def build(st, picks):
    c = pd.read_csv(os.path.join(SSB, f"{st}_corrections_candidates.csv"), dtype={"site_no": str})
    pts = pd.read_csv(os.path.join(SSB, "streamstats_batch_points.csv"), dtype={"site_no": str})
    sel = []
    for p in picks:
        rid, cid = p.split("=")
        q = c[(c.review_id == rid) & (c.candidate == cid)]
        assert len(q) == 1, f"no candidate {cid} for {rid}"
        sel.append(q.iloc[0])
    d = pd.DataFrame(sel).reset_index(drop=True)
    d["ID"] = np.arange(1, len(d) + 1)
    d = d.rename(columns={"shift_from_usgs_m": "shift_m"})
    # the Batch Processor result only carries ID (as Name): this table links it back to the gauge
    d[["ID", "review_id", "site_no", "name", "candidate", "lon", "lat", "grid_x", "grid_y", "shift_m", "area_km2",
       "drainage_area_km2", "err_usgs_total"]].to_csv(os.path.join(SSB, f"{st}_corrections_points.csv"), index=False)
    info = json.load(open(os.path.join(GRIDS, st, "grid_info.json")))
    base_old = f"{st}_ricon_flagged_gauges"
    # write_zip/check_zip name the file <ST>_ricon_flagged_gauges.zip; write under a temporary state code, then rename
    tag = f"{st}_corr"
    v1e.write_zip(tag, d.assign(name=d["name"]), CRS.from_wkt(info["crs_wkt"]))
    src, dst = os.path.join(SSB, f"{tag}_ricon_flagged_gauges.zip"), os.path.join(SSB, f"{base_old}_corrections.zip")
    import zipfile, io
    with zipfile.ZipFile(src) as zin, zipfile.ZipFile(dst, "w", zipfile.ZIP_DEFLATED) as zout:   # rename members too
        for n in zin.namelist():
            zout.writestr(n.replace(f"{tag}_ricon_flagged_gauges", f"{base_old}_corrections"), zin.read(n))
    os.remove(src)
    names = sorted(zipfile.ZipFile(dst).namelist())
    g = gpd.read_file(f"zip://{dst}!{base_old}_corrections.shp")
    ok = dict(files=names == sorted(f"{base_old}_corrections{e}" for e in v1e.SHP_EXT), count=len(g) == len(d),
              crs=CRS.from_user_input(g.crs).equals(CRS.from_wkt(info["crs_wkt"]), ignore_axis_order=True),
              ids=sorted(g.ID) == list(range(1, len(g) + 1)))
    on = []
    for _, p in g.iterrows():
        site = pts[pts.review_id == p.REVIEW_ID].site_no.iloc[0]
        with rasterio.open(os.path.join(GRIDS, st, "windows", f"{site}.tif")) as w:
            on.append(v1e.cell_value(w.read(1), w.transform, p.geometry.x, p.geometry.y) == 1)
    ok["on_stream_cells"] = all(on)
    print(f"{os.path.basename(dst)}: {len(g)} points; " + ", ".join(f"{k} {'PASS' if v else 'FAIL'}" for k, v in ok.items()))
    print(g.drop(columns="geometry").to_string())


if __name__ == "__main__":
    mode, st, args = sys.argv[1], sys.argv[2].upper(), sys.argv[3:]
    if mode == "candidates":
        ids = [x for x in args if x.startswith("GR")]
        rings = next((args[i + 1] for i, x in enumerate(args) if x == "--rings"), None)
        candidates(st, ids, centre="usgs" if "--centre" in args and args[args.index("--centre") + 1] == "usgs" else "submitted",
                   rings=[tuple(int(v) for v in rg.split("-")) for rg in rings.split(",")] if rings else None,
                   with_nldi="--nldi" in args)
    elif mode == "build":
        build(st, args)
    elif mode == "map":                                        # redraw the options map from the saved candidates
        c = pd.read_csv(os.path.join(SSB, f"{st}_corrections_candidates.csv"), dtype={"site_no": str})
        info = json.load(open(os.path.join(GRIDS, st, "grid_info.json")))
        crs = CRS.from_wkt(info["crs_wkt"])
        b = gpd.read_file(os.path.join(SSB, f"{st}_corrections_candidates.gpkg"), layer="basins").to_crs(crs)
        pts = pd.read_csv(os.path.join(SSB, "streamstats_batch_points.csv"), dtype={"site_no": str})
        options_map(st, c, b, pts, Transformer.from_crs("EPSG:4326", crs, always_xy=True))
