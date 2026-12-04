"""
fetch_nldi_basins.py -- B3b step 2: point delineation on NHDPlusV2 for the gauges flagged in B3 (USGS NLDI).

For each flagged gauge (results/v1_gages_v2method.csv, flagged = True; the 111 of the B4 sheet), two points:
  ricon: RICON's position, i.e. the gauge snapped to its RICON flowline (snap_points.snap, as in 2020);
  usgs:  the current USGS location (00_reference/usgs_sites_crb.parquet).
For each point, two NLDI processes (https://api.water.usgs.gov/nldi/pygeoapi, checked Oct 16, 2026):
  1. nldi-flowtrace (direction "up"): follows the raindrop path from the point to the NHDPlusV2 flowline and returns
     the flowline's COMID and the intersection point. The split-catchment process only returns the whole upstream
     basin when its point is on the flowline (Lees Ferry at the USGS point: only a 0.0 km2 split catchment), so
  2. nldi-splitcatchment at the intersection point (upstream "true", simplified "False"): the local catchment is split
     at the point on the 3DEP-derived flow grid and merged with the NHDPlusV2 catchments upstream ("drainageBasin";
     "splitCatchment" when the basin fits inside the local catchment).
Area: geodesic (pyproj.Geod, WGS84 ellipsoid) on the full-resolution polygon, km2.
Check on Lees Ferry (09380000, USGS point): 276,439.6 km2; NHDPlusV2 TotDASqKM of COMID 20733845 = 276,437.5.

Responses are cached as JSON in a working folder (argument 1, default: a folder next to this script's output,
deleted at the end) so an interrupted run resumes. Pauses 1 s between requests; tries a request up to 4 times
(the split-catchment process has an internal 5 s timeout on its NLDI basin call that a repeat usually gets past).
Outputs (00_reference/, with a row in manifest.csv):
  nldi_gage_basins.gpkg            layer "basins": one polygon per gauge and point (geometry simplified to 0.0002 deg,
                                   about 20 m, for size; the area column is from the full-resolution polygon)
  nldi_gage_basins_requests.csv    one row per request: date, endpoint, point, status, seconds
"""
import json, os, sys, time, shutil, hashlib, urllib.request, urllib.error
from datetime import date
import pandas as pd
import geopandas as gpd
from pyproj import Geod, Transformer
from shapely.geometry import shape, Point

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "scripts"))
from common import VAL                                         # $RICON_DATA/validation
from snap_points import snap                                  # noqa: E402

REF = os.path.join(VAL, "00_reference")
API = "https://api.water.usgs.gov/nldi/pygeoapi/processes"
WORK = sys.argv[1] if len(sys.argv) > 1 else os.path.join(REF, "_nldi_cache")
os.makedirs(WORK, exist_ok=True)
LOG = os.path.join(WORK, "requests.csv")
GEOD = Geod(ellps="WGS84")
from_utm = Transformer.from_crs("+proj=utm +zone=12 +ellps=WGS84", "EPSG:4326", always_xy=True)


def area_km2(geom):
    return abs(GEOD.geometry_area_perimeter(geom)[0]) / 1e6


def post(process, inputs, tag):
    """POST an OGC process execution; cached by tag; returns (json or None, status)."""
    path = os.path.join(WORK, f"{tag}.json")
    if os.path.exists(path):
        return json.load(open(path)), "cached"
    body = json.dumps({"inputs": [{"id": k, "type": "text/plain", "value": str(v)} for k, v in inputs.items()]}).encode()
    status = ""
    for attempt in (1, 2, 3, 4):
        t0 = time.time()
        try:
            req = urllib.request.Request(f"{API}/{process}/execution", data=body,
                                         headers={"Content-Type": "application/json"})
            with urllib.request.urlopen(req, timeout=900) as r:
                d = json.loads(r.read())
            status = "200"
        except urllib.error.HTTPError as e:
            d, status = None, f"{e.code} {e.read()[:200].decode(errors='replace')}"
        except Exception as e:                                # timeout, connection reset
            d, status = None, f"error {type(e).__name__}: {e}"
        rec = dict(date=str(date.today()), endpoint=f"{API}/{process}/execution", tag=tag,
                   inputs=json.dumps(inputs), attempt=attempt, status=status, seconds=round(time.time() - t0, 1))
        pd.DataFrame([rec]).to_csv(LOG, mode="a", header=not os.path.exists(LOG), index=False)   # kept across restarts
        if d is not None and "features" in d:
            time.sleep(1)
            json.dump(d, open(path, "w"))
            return d, status
        time.sleep(10 * attempt)
    return None, status


g = pd.read_csv(os.path.join(VAL, "results", "v1_gages_v2method.csv"), dtype={"IDS": str})
g = g[g.flagged].sort_values("IDS").reset_index(drop=True)
if os.environ.get("NLDI_REVERSE"):                            # a second worker sharing the cache runs from the end
    g = g.iloc[::-1].reset_index(drop=True)
sheet = pd.read_csv(os.path.join(VAL, "gage_review", "gage_review.csv"), dtype=str)[["review_id", "IDS"]]
g = g.merge(sheet, on="IDS", how="left")
print(f"{len(g)} flagged gauges, {g.review_id.notna().sum()} in the B4 sheet")

rows, geoms = [], []
for i, r in enumerate(g.itertuples(), 1):
    s = snap(r.LONGITUDE, r.LATITUDE, r.COMID)
    sx, sy = [float(v) for v in s["GEOMETRY"][2:-1].split(",")]
    rlon, rlat = from_utm.transform(sx, sy)
    for which, lon, lat in [("ricon", rlon, rlat), ("usgs", r.usgs_lon, r.usgs_lat)]:
        site = r.IDS.replace("Point.", "")
        row = dict(review_id=r.review_id, IDS=r.IDS, point=which, lon=lon, lat=lat, ricon_comid=int(r.COMID))
        if pd.isna(lon):
            rows.append(dict(row, status="no USGS location")); geoms.append(None); continue
        t, st = post("nldi-flowtrace", {"lat": f"{lat:.7f}", "lon": f"{lon:.7f}", "direction": "up"}, f"{site}_{which}_trace")
        up = [f for f in (t or {}).get("features", []) if f.get("id") == "upstreamFlowline"]
        if not up:
            rows.append(dict(row, status=f"flowtrace failed: {st}")); geoms.append(None); continue
        p = up[0]["properties"]
        ilon, ilat = p["intersection_point"]
        row.update(nldi_comid=int(p["comid"]), nldi_gnis=p.get("gnis_name") or "", raindrop_m=p.get("raindrop_pathDist"),
                   int_lon=ilon, int_lat=ilat)
        b, st = post("nldi-splitcatchment", {"lat": f"{ilat:.9f}", "lon": f"{ilon:.9f}", "upstream": "true",
                                             "simplified": "False"}, f"{site}_{which}_basin")
        feats = {f.get("id"): f for f in (b or {}).get("features", [])}
        use = "drainageBasin" if "drainageBasin" in feats else "splitCatchment" if "splitCatchment" in feats else None
        if use is None:
            rows.append(dict(row, status=f"splitcatchment failed: {st}")); geoms.append(None); continue
        geom = shape(feats[use]["geometry"])
        cat = feats.get("catchment", {}).get("properties", {}).get("catchmentID")
        row.update(basin_feature=use, catchment_id=int(cat) if cat else None, nldi_area_km2=round(area_km2(geom), 3),
                   status="ok")
        rows.append(row); geoms.append(geom.simplify(0.0002, preserve_topology=True))
    print(f"{i}/{len(g)} {r.IDS}: " + ", ".join(f"{x['point']} {x.get('nldi_area_km2', x['status'])}" for x in rows[-2:]),
          flush=True)

out = gpd.GeoDataFrame(pd.DataFrame(rows), geometry=geoms, crs="EPSG:4326").sort_values(["IDS", "point"])
gpkg = os.path.join(REF, "nldi_gage_basins.gpkg")
if os.path.exists(gpkg): os.remove(gpkg)
out.to_file(gpkg, layer="basins", driver="GPKG")
shutil.copy(LOG, os.path.join(REF, "nldi_gage_basins_requests.csv"))

ok = (out.status == "ok").sum()
man_path = os.path.join(REF, "manifest.csv")
man = pd.read_csv(man_path, dtype=str)
man = man[man.dataset != "nldi_gage_basins"]
md5 = hashlib.md5(open(gpkg, "rb").read()).hexdigest()
man = pd.concat([man, pd.DataFrame([dict(
    dataset="nldi_gage_basins", file="nldi_gage_basins.gpkg", source_url=API + "/{nldi-flowtrace,nldi-splitcatchment}",
    citation="U.S. Geological Survey Network-Linked Data Index (NLDI), NHDPlusV2 with 3DEP split catchments",
    access_date=str(date.today()), filter=f"{len(g)} gauges flagged in B3 (results/v1_gages_v2method.csv), RICON and USGS points",
    n_rows=str(len(out)), size_mb=f"{os.path.getsize(gpkg) / 1e6:.3f}", md5=md5, script="fetch_nldi_basins.py",
    note=f"{ok} of {len(out)} delineated; requests logged in nldi_gage_basins_requests.csv")])])
man.to_csv(man_path, index=False, quoting=1)
print(f"\n{ok} of {len(out)} points delineated -> {gpkg}")
print(out.status.value_counts().to_string())
if ok == (out.lon.notna()).sum() and len(sys.argv) <= 1:
    shutil.rmtree(WORK)                                         # everything delineated: drop the response cache
