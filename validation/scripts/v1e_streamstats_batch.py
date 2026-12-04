"""
v1e_streamstats_batch.py -- StreamStats Batch Processor input for the 111 flagged gauges (validation/docs/streamstats_batch_task.md).

One zipped point shapefile per state, in that state's StreamStats stream-grid CRS, every point on the centre of a
stream cell. Usage (from validation/scripts/):
    python3 v1e_streamstats_batch.py CO            # one or more states
    python3 v1e_streamstats_batch.py all

Snapping rule (Shana, after the Colorado test: starting from the NLDI flowline point left 10 of 36 CO gauges 200-940 m
away although the USGS location was on a stream cell). For each gauge (USGS location from results/v1_gages_v2method.csv,
state from 00_reference/usgs_sites_crb.parquet):
  1. StreamStats snap service pourpoint/v1/snap/str900 from the USGS location. If it can't snap, the nearest stream
     cell in the downloaded grid within SNAP_M of the USGS location.
  2. Reproject to the grid CRS, move to the centre of the cell; if that cell isn't a stream cell (value 1), take the
     nearest stream cell within FIX_M.
  3. Shift = geodesic distance from the USGS location. Points over MAX_SHIFT_M (or with no stream cell) are left out.
     The state's exclusion polygons (excludepolys.shp: ExcludeCod 1 = not allowed, 2 = not advised; NV uses 21 for
     not allowed, so the reason text is recorded too) are recorded.
  4. Check against the NLDI route (fetch/fetch_streamstats.py): NLDI raindrop trace from the USGS location to the
     NHDPlusV2 flowline, then str900 from there. If that point is more than CHECK_M from the chosen point (or can't be
     made), the gauge is flagged and drawn in <ST>_snap_check.png, to catch a snap into a side gully. So are all
     gauges placed by the nearest-grid-cell fallback (where str900 fails) and all left out.

Stream grids: https://streamstats.usgs.gov/streamgrids/<st>/<st>.zip (the "Download Stream Grids" tab). The zip saved
as 00_reference/streamstats_grids/<st>.zip is used if present, otherwise it is downloaded to a temp folder and deleted.
A 2 x 2 km window of the grid around each gauge is kept (00_reference/streamstats_grids/<ST>/windows/<site_no>.tif) for
the checks, with a manifest row per state. Service results are cached in 00_reference/streamstats_batch_snaps.csv
(delete a row to re-query it).

Outputs (streamstats_batch/): <ST>_ricon_flagged_gauges.zip (.shp .shx .prj .dbf only), <ST>_snap_check.png,
streamstats_batch_points.csv. Nothing in gage_review/ is written.
"""
import json, os, sys, time, shutil, hashlib, tempfile, zipfile, urllib.request, urllib.error, urllib.parse
from datetime import date
import numpy as np
import pandas as pd
import geopandas as gpd
import rasterio
from rasterio.windows import Window
from pyproj import CRS, Geod, Transformer
from shapely.geometry import Point
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
from common import VAL                                    # $RICON_DATA/validation
REF = os.path.join(VAL, "00_reference")
GRIDS = os.path.join(REF, "streamstats_grids")
OUT = os.path.join(VAL, "streamstats_batch")
CACHE = os.path.join(REF, "streamstats_batch_snaps.csv")
STATE = {"Arizona": "AZ", "Nevada": "NV", "Utah": "UT", "Colorado": "CO", "Wyoming": "WY", "New Mexico": "NM",
         "California": "CA"}
MAX_SHIFT_M, SNAP_M, FIX_M, CHECK_M, WIN_M, MAX_PTS = 200, 120, 30, 50, 1000, 250
GEOD = Geod(ellps="WGS84")
SHP_EXT = (".shp", ".shx", ".prj", ".dbf")


def call(url, data=None):
    for attempt in (1, 2, 3):
        try:
            req = urllib.request.Request(url, data=json.dumps(data).encode() if data is not None else None,
                                         headers={"Content-Type": "application/json"} if data is not None else {})
            with urllib.request.urlopen(req, timeout=300) as r:
                d = json.loads(r.read())
            time.sleep(0.5)
            return d
        except Exception as e:
            print(f"    {url.split('?')[0]} attempt {attempt}: {type(e).__name__} {str(e)[:120]}", flush=True)
            time.sleep(5 * attempt)
    return None


def nldi_point(lon, lat):
    body = {"inputs": [{"id": "lat", "type": "text/plain", "value": f"{lat:.7f}"},
                       {"id": "lon", "type": "text/plain", "value": f"{lon:.7f}"},
                       {"id": "direction", "type": "text/plain", "value": "up"}]}
    t = call("https://api.water.usgs.gov/nldi/pygeoapi/processes/nldi-flowtrace/execution", body)
    ip = [f["properties"]["intersection_point"] for f in (t or {}).get("features", []) if f.get("id") == "upstreamFlowline"]
    return (ip[0][0], ip[0][1]) if ip else (np.nan, np.nan)            # intersection_point is [lon, lat]


def str900(st, lon, lat):
    if np.isnan(lon):
        return (np.nan, np.nan)
    d = call(f"https://streamstats.usgs.gov/pourpoint/v1/snap/str900?{urllib.parse.urlencode({'region': st, 'lat': lat, 'lon': lon})}")
    return tuple(d["output"]["coordinates"][:2]) if d and d.get("couldSnap") else (np.nan, np.nan)


def gauges():
    r = pd.read_csv(os.path.join(VAL, "gage_review", "gage_review.csv"), dtype=str)[["review_id", "IDS"]]
    s = pd.read_parquet(os.path.join(REF, "usgs_sites_crb.parquet"))[["IDS", "site_no", "state_name", "monitoring_location_name"]]
    g = pd.read_csv(os.path.join(VAL, "results", "v1_gages_v2method.csv"), dtype={"IDS": str})[["IDS", "usgs_lon", "usgs_lat"]]
    m = r.merge(s, on="IDS", how="left").merge(g, on="IDS", how="left")
    assert len(m) == 111 and m.IDS.is_unique and m.notna().all().all(), "flagged gauges incomplete"
    m["state"] = m.state_name.map(STATE)
    return m


def snaps(m):
    """NLDI and str900 results per gauge, cached."""
    c = pd.read_csv(CACHE, dtype={"site_no": str}) if os.path.exists(CACHE) else pd.DataFrame(columns=["site_no"])
    todo = m[~m.site_no.isin(c.site_no)]
    for i, (_, u) in enumerate(todo.iterrows()):
        print(f"  services {u.site_no} ({i + 1}/{len(todo)})", flush=True)
        nl = nldi_point(u.usgs_lon, u.usgs_lat)
        row = dict(site_no=u.site_no, state=u.state, nldi_lon=nl[0], nldi_lat=nl[1],
                   **dict(zip(["snap_nldi_lon", "snap_nldi_lat"], str900(u.state, *nl))),
                   **dict(zip(["snap_usgs_lon", "snap_usgs_lat"], str900(u.state, u.usgs_lon, u.usgs_lat))),
                   queried=str(date.today()))
        c = pd.concat([c, pd.DataFrame([row])], ignore_index=True).sort_values("site_no")
        c.to_csv(CACHE, index=False)                                  # saved after each gauge
    return c


class Grid:
    """The state's full stream grid (local zip or download); windows around the gauges are saved for the checks."""
    def __init__(self, st):
        self.st, self.dir = st, os.path.join(GRIDS, st)
        self.windir = os.path.join(self.dir, "windows")
        self.tmp = tempfile.mkdtemp(prefix=f"ssgrid_{st}_")
        self.url = f"https://streamstats.usgs.gov/streamgrids/{st.lower()}/{st.lower()}.zip"
        z = os.path.join(GRIDS, f"{st.lower()}.zip")
        self.local = os.path.exists(z)
        if not self.local:
            print(f"  downloading {self.url}", flush=True)
            z = os.path.join(self.tmp, "dl", f"{st.lower()}.zip"); os.makedirs(os.path.dirname(z))
            urllib.request.urlretrieve(self.url, z)
        self.zip_md5, self.zip_mb = hashlib.md5(open(z, "rb").read()).hexdigest(), os.path.getsize(z) / 1e6
        with zipfile.ZipFile(z) as zf:
            zf.extractall(os.path.join(self.tmp, "x"))
        x = os.path.join(self.tmp, "x")
        self.src = rasterio.open(os.path.join(x, "streamgrid.tif"))
        self.crs = CRS.from_wkt(self.src.crs.to_wkt())
        ex = os.path.join(x, "excludepolys.shp")
        self.excl = gpd.read_file(ex).to_crs(self.crs) if os.path.exists(ex) else None
        self.to_grid = Transformer.from_crs("EPSG:4326", self.crs, always_xy=True)
        self.to_wgs = Transformer.from_crs(self.crs, "EPSG:4326", always_xy=True)
        if os.path.isdir(self.windir):
            shutil.rmtree(self.windir)
        os.makedirs(self.windir)

    def window(self, site, x, y):
        """(array, transform) of the stream grid within WIN_M of (x, y), saved to windows/<site>.tif."""
        r, c = self.src.index(x, y)
        n = int(WIN_M / self.src.res[0])
        win = Window(c - n, r - n, 2 * n + 1, 2 * n + 1)
        a = self.src.read(1, window=win, boundless=True, fill_value=0)
        t = self.src.window_transform(win)
        prof = dict(driver="GTiff", dtype="uint8", nodata=0, width=a.shape[1], height=a.shape[0], count=1,
                    crs=self.src.crs, transform=t, compress="lzw")
        with rasterio.open(os.path.join(self.windir, f"{site}.tif"), "w", **prof) as w:
            w.write(a, 1)
        return a, t

    def exclusion(self, x, y):
        """(ExcludeCod, reason) of the exclusion polygon at (x, y); (0, "") outside. NV uses code 21 for "not allowed"."""
        if self.excl is None:
            return np.nan, ""
        hit = self.excl[self.excl.contains(Point(x, y))]
        if not len(hit):
            return 0, ""
        rea = [c for c in hit.columns if c.lower().startswith(("excluderea", "excludenam"))]
        h = hit.iloc[0]
        return int(h.ExcludeCod), str(h[rea[0]]).strip() if rea else ""

    def close(self, n_pts):
        info = dict(state=self.st, url=self.url, crs_wkt=self.crs.to_wkt(), res=list(self.src.res),
                    zip_md5=self.zip_md5, zip_mb=round(self.zip_mb, 1), read=str(date.today()))
        json.dump(info, open(os.path.join(self.dir, "grid_info.json"), "w"), indent=1)
        man_path = os.path.join(REF, "manifest.csv")
        man = pd.read_csv(man_path, dtype=str)
        ds = f"streamstats_grid_{self.st}"
        man = man[man.dataset != ds]
        kept = f"zip kept as streamstats_grids/{self.st.lower()}.zip" if self.local else "zip deleted"
        man = pd.concat([man, pd.DataFrame([dict(
            dataset=ds, file=f"streamstats_grids/{self.st}/windows/", source_url=self.url,
            citation="U.S. Geological Survey StreamStats stream grid (Batch Processor 'Download Stream Grids')",
            access_date=str(date.today()), filter=f"2 x 2 km windows around the {n_pts} flagged gauges (v1e_streamstats_batch.py)",
            n_rows=str(n_pts), size_mb=f"{sum(os.path.getsize(os.path.join(self.windir, f)) for f in os.listdir(self.windir)) / 1e6:.3f}",
            md5=self.zip_md5, script="v1e_streamstats_batch.py",
            note=f"md5 is of the state zip ({self.zip_mb:.1f} MB, {kept}); grid CRS {self.crs.name}, {self.src.res[0]:g} m cells; exclusion codes in streamstats_batch_points.csv")])])
        man.to_csv(man_path, index=False, quoting=1)
        self.src.close()
        shutil.rmtree(self.tmp)


def nearest_stream(a, t, x, y, maxd):
    """Centre of the nearest stream cell (value 1) to (x, y) within maxd metres, or None."""
    rr, cc = np.nonzero(a == 1)
    if not len(rr):
        return None
    xs, ys = t * (cc + 0.5, rr + 0.5)
    d = np.hypot(xs - x, ys - y)
    i = int(np.argmin(d))
    return (float(xs[i]), float(ys[i]), float(d[i])) if d[i] <= maxd else None


def cell_value(a, t, x, y):
    c, r = ~t * (x, y)
    r, c = int(np.floor(r)), int(np.floor(c))
    return int(a[r, c]) if 0 <= r < a.shape[0] and 0 <= c < a.shape[1] else 0


def build_state(st, m, c):
    g = Grid(st)
    rows = []
    for _, u in m[m.state == st].sort_values("review_id").iterrows():
        s = c[c.site_no == u.site_no].iloc[0]
        ux, uy = g.to_grid.transform(u.usgs_lon, u.usgs_lat)
        a, t = g.window(u.site_no, ux, uy)
        flags = []
        if not np.isnan(s.snap_usgs_lon):
            method = "str900 from USGS location"
            x, y = g.to_grid.transform(s.snap_usgs_lon, s.snap_usgs_lat)
        else:
            method = "nearest grid stream cell to USGS location"
            p = nearest_stream(a, t, ux, uy, SNAP_M)
            x, y = (p[0], p[1]) if p else (np.nan, np.nan)
        if np.isnan(x):
            flags.append(f"str900 could not snap and no grid stream cell within {SNAP_M} m: left out")
            fx = fy = np.nan
        else:
            c_, r_ = ~t * (x, y)
            fx, fy = t * (np.floor(c_) + 0.5, np.floor(r_) + 0.5)        # centre of the cell the point falls in
            if cell_value(a, t, fx, fy) != 1:
                p = nearest_stream(a, t, fx, fy, FIX_M)
                if p:
                    flags.append(f"snapped cell not a stream cell; moved {p[2]:.0f} m to the nearest one")
                    fx, fy = p[0], p[1]
                else:
                    flags.append(f"snapped cell not a stream cell, none within {FIX_M} m: left out")
                    fx = fy = np.nan
        near_usgs = nearest_stream(a, t, ux, uy, WIN_M)
        row = dict(review_id=u.review_id, IDS=u.IDS, site_no=u.site_no, name=u.monitoring_location_name, state=st,
                   usgs_lon=u.usgs_lon, usgs_lat=u.usgs_lat, snap_method=method,
                   nearest_stream_to_usgs_m=round(near_usgs[2], 1) if near_usgs else np.nan,
                   nldi_lon=s.nldi_lon, nldi_lat=s.nldi_lat, nldi_snap_lon=s.snap_nldi_lon, nldi_snap_lat=s.snap_nldi_lat)
        if not np.isnan(fx):
            lon, lat = g.to_wgs.transform(fx, fy)
            shift = GEOD.inv(u.usgs_lon, u.usgs_lat, lon, lat)[2]
            ec, er = g.exclusion(fx, fy)
            if shift > MAX_SHIFT_M:
                flags.append(f"shift {shift:.0f} m > {MAX_SHIFT_M} m: left out")
            if ec and ec == ec:
                flags.append(f"exclusion zone: {er or 'no reason given'} (ExcludeCod {ec})")
            row.update(lon=lon, lat=lat, grid_x=fx, grid_y=fy, shift_m=round(shift, 1), exclude_code=ec, exclude_reason=er,
                       on_stream_cell=cell_value(a, t, fx, fy) == 1)
            if np.isnan(s.snap_nldi_lon):
                row["nldi_snap_dist_m"] = np.nan
                flags.append("NLDI route gave no point to compare" if np.isnan(s.nldi_lon) else "NLDI flowline point could not be snapped")
            else:
                row["nldi_snap_dist_m"] = round(GEOD.inv(lon, lat, s.snap_nldi_lon, s.snap_nldi_lat)[2], 1)
                if row["nldi_snap_dist_m"] > CHECK_M:
                    flags.append(f"NLDI-route snap {row['nldi_snap_dist_m']:.0f} m away: check map")
        row.update(in_shapefile=(not np.isnan(fx)) and row["shift_m"] <= MAX_SHIFT_M, flags="; ".join(flags))
        if row["in_shapefile"] and method != "str900 from USGS location":
            flags.append("str900 could not snap; nearest grid stream cell used: check map")
        row["check_map"] = ((not row["in_shapefile"]) or method != "str900 from USGS location"
                            or not (row.get("nldi_snap_dist_m", np.nan) <= CHECK_M))
        rows.append(row)
    d = pd.DataFrame(rows)
    d["file"] = np.where(d.in_shapefile, f"{st}_ricon_flagged_gauges.zip", "")
    d["ID"] = pd.Series(pd.NA, index=d.index, dtype="Int64")
    d.loc[d.in_shapefile, "ID"] = np.arange(1, d.in_shapefile.sum() + 1)
    assert d.in_shapefile.sum() <= MAX_PTS
    write_zip(st, d[d.in_shapefile], g.crs)
    check_map(st, d, g)
    g.close(len(d))
    return d


def write_zip(st, d, crs):
    os.makedirs(OUT, exist_ok=True)
    base = f"{st}_ricon_flagged_gauges"
    tmp = tempfile.mkdtemp(prefix=f"ssbatch_{st}_")
    gdf = gpd.GeoDataFrame(dict(ID=d.ID.astype("int32").values, REVIEW_ID=d.review_id.values, SITE_NO=d.site_no.values,
                                NAME=d.name.str.slice(0, 254).values, SHIFT_M=d.shift_m.values),
                           geometry=gpd.points_from_xy(d.grid_x, d.grid_y), crs=crs)
    gdf.to_file(os.path.join(tmp, base + ".shp"), driver="ESRI Shapefile", engine="pyogrio", encoding="UTF-8")
    with open(os.path.join(tmp, base + ".prj"), "w") as f:
        f.write(crs.to_wkt("WKT1_ESRI"))
    z = os.path.join(OUT, base + ".zip")
    with zipfile.ZipFile(z, "w", zipfile.ZIP_DEFLATED) as zf:
        for e in SHP_EXT:
            zf.write(os.path.join(tmp, base + e), arcname=base + e)
    shutil.rmtree(tmp)


def check_map(st, d, g):
    """Panels for the gauges left out or whose NLDI-route snap is more than CHECK_M away."""
    f = os.path.join(OUT, f"{st}_snap_check.png")
    sel = d[d.check_map]
    if os.path.exists(f):
        os.remove(f)
    if not len(sel):
        return
    cols = min(5, len(sel)); rows = int(np.ceil(len(sel) / cols))
    fig, axs = plt.subplots(rows, cols, figsize=(cols * 3.6, rows * 4.3 + 1.5), squeeze=False)
    for ax, (_, r) in zip(axs.flat, sel.iterrows()):
        with rasterio.open(os.path.join(g.windir, f"{r.site_no}.tif")) as w:
            a, t = w.read(1), w.transform
        ax.imshow(np.where(a == 1, 1, np.nan), extent=[t.c, t.c + t.a * a.shape[1], t.f + t.e * a.shape[0], t.f],
                  cmap="Blues", vmin=0, vmax=1.3, interpolation="nearest")
        ux, uy = g.to_grid.transform(r.usgs_lon, r.usgs_lat)

        def pt(lon, lat, **k):
            if lon == lon:
                ax.plot(*g.to_grid.transform(lon, lat), ls="none", **k)
        pt(r.usgs_lon, r.usgs_lat, marker="*", ms=13, color="k", label="USGS location")
        pt(r.nldi_lon, r.nldi_lat, marker="o", ms=7, mfc="none", mec="tab:orange", mew=2, label="NLDI flowline point")
        pt(r.nldi_snap_lon, r.nldi_snap_lat, marker="s", ms=6, color="tab:orange", label="snap from NLDI point (check)")
        if r.in_shapefile:
            ax.plot(r.grid_x, r.grid_y, ls="none", marker="^", ms=8, color="tab:green", label="point in shapefile")
        ax.set_xlim(ux - 800, ux + 800); ax.set_ylim(uy - 800, uy + 800); ax.set_xticks([]); ax.set_yticks([])
        nl = f"NLDI snap {r.nldi_snap_dist_m:.0f} m away" if r.nldi_snap_dist_m == r.nldi_snap_dist_m else "no NLDI snap"
        near = f"{r.nearest_stream_to_usgs_m:.0f} m" if r.nearest_stream_to_usgs_m == r.nearest_stream_to_usgs_m else f"> {WIN_M} m"
        what = f"shift {r.shift_m:.0f} m, {nl}" if r.in_shapefile else f"LEFT OUT (nearest stream {near})"
        ax.set_title(f"{r.review_id} {r.site_no}\n{r['name'][:36]}\n{what}", fontsize=8)
    for ax in list(axs.flat)[len(sel):]:
        ax.axis("off")
    from matplotlib.lines import Line2D
    h = [Line2D([], [], ls="none", marker="*", ms=12, color="k"), Line2D([], [], ls="none", marker="^", ms=8, color="tab:green"),
         Line2D([], [], ls="none", marker="o", ms=7, mfc="none", mec="tab:orange", mew=2),
         Line2D([], [], ls="none", marker="s", ms=6, color="tab:orange")]
    fig.legend(h, ["USGS location", "point in shapefile", "NLDI flowline point", "snap from NLDI point (check)"],
               loc="lower center", ncol=4, fontsize=9)
    fig.suptitle(f"{st}: gauges left out, placed by the nearest-cell fallback, or with the NLDI-route snap > {CHECK_M} m away.\n"
                 f"Blue = StreamStats stream cells ({g.src.res[0]:g} m). Each panel 1.6 x 1.6 km.", fontsize=9)
    h_in = rows * 4.3 + 1.5
    fig.subplots_adjust(left=0.01, right=0.99, top=1 - 1.05 / h_in, bottom=0.45 / h_in, wspace=0.08, hspace=0.32 * 4.3 / 3.6)
    fig.savefig(f, dpi=110)
    plt.close(fig)


def check_zip(st, d):
    """Re-open the zip and check files, count, CRS, IDs and that every point is on a stream cell."""
    base = f"{st}_ricon_flagged_gauges"
    z = os.path.join(OUT, base + ".zip")
    names = sorted(zipfile.ZipFile(z).namelist())
    ok = {"files": names == sorted(base + e for e in SHP_EXT)}
    gdf = gpd.read_file(f"zip://{z}!{base}.shp")
    exp = d[d.in_shapefile]
    info = json.load(open(os.path.join(GRIDS, st, "grid_info.json")))
    ok["count"] = len(gdf) == len(exp) <= MAX_PTS
    ok["points_only"] = bool((gdf.geom_type == "Point").all())
    ok["crs_equals_grid"] = CRS.from_user_input(gdf.crs).equals(CRS.from_wkt(info["crs_wkt"]), ignore_axis_order=True)
    ok["ids_1_to_n"] = sorted(gdf.ID.tolist()) == list(range(1, len(gdf) + 1))
    ok["fields"] = list(gdf.columns) == ["ID", "REVIEW_ID", "SITE_NO", "NAME", "SHIFT_M", "geometry"]
    on = []
    for _, p in gdf.iterrows():
        with rasterio.open(os.path.join(GRIDS, st, "windows", f"{p.SITE_NO}.tif")) as w:
            a = w.read(1)
            on.append(cell_value(a, w.transform, p.geometry.x, p.geometry.y) == 1)
            on[-1] &= abs(((p.geometry.x - w.transform.c) / w.transform.a) % 1 - 0.5) < 1e-6   # cell centre
            on[-1] &= abs(((p.geometry.y - w.transform.f) / w.transform.e) % 1 - 0.5) < 1e-6
    ok["all_on_stream_cell_centre"] = all(on)
    ok["matches_table"] = set(gdf.REVIEW_ID) == set(exp.review_id)
    print(f"  {base}.zip: {len(gdf)} points; " + ", ".join(f"{k} {'PASS' if v else 'FAIL'}" for k, v in ok.items()))
    return all(ok.values())


if __name__ == "__main__":
    m = gauges()
    states = sorted(m.state.unique()) if sys.argv[1:] == ["all"] else [s.upper() for s in sys.argv[1:]]
    assert states and set(states) <= set(m.state), f"states must be from {sorted(m.state.unique())}"
    c = snaps(m[m.state.isin(states)])
    pts_path = os.path.join(OUT, "streamstats_batch_points.csv")
    allpts = pd.read_csv(pts_path, dtype={"site_no": str}) if os.path.exists(pts_path) else pd.DataFrame(columns=["state"])
    passed = True
    for st in states:
        print(st, flush=True)
        d = build_state(st, m, c)
        passed &= check_zip(st, d)
        allpts = pd.concat([allpts[allpts.state != st], d], ignore_index=True)
    cols = ["review_id", "IDS", "site_no", "name", "state", "file", "ID", "in_shapefile", "usgs_lon", "usgs_lat",
            "snap_method", "lon", "lat", "grid_x", "grid_y", "shift_m", "nearest_stream_to_usgs_m", "on_stream_cell",
            "exclude_code", "exclude_reason", "nldi_lon", "nldi_lat", "nldi_snap_lon", "nldi_snap_lat", "nldi_snap_dist_m", "check_map", "flags"]
    allpts = allpts[cols].sort_values("review_id")
    allpts.to_csv(pts_path, index=False)
    inn = allpts.in_shapefile.astype(bool)
    print(f"\npoints table: {len(allpts)} gauges ({', '.join(f'{k} {v}' for k, v in allpts.state.value_counts().items())})")
    print(f"in shapefiles: {int(inn.sum())}; left out: {int((~inn).sum())}; on check maps: {int(allpts.check_map.astype(bool).sum())}")
    print("ALL CHECKS PASS" if passed else "SOME CHECKS FAILED")
