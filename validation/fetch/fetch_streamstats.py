"""
fetch_streamstats.py -- B3b step 3: StreamStats drainage area for 10 "area-definition" gauges, at the USGS location.

StreamStats delineates on 3DEP elevation hydro-conditioned to NHD High Resolution and WBD, so it is a third value
next to NWIS and NHDPlusV2. Services (checked Oct 16, 2026; https://streamstats.usgs.gov/ss-delineate/openapi.json and
the USGS "Flow Statistics Workflow" notebook):
  1. pourpoint/v1/snap/str900   snap to the StreamStats stream grid (within 120 m), from the point where the NLDI
                                raindrop path from the USGS location meets the NHDPlusV2 flowline (nldi-flowtrace), so
                                the basin is the mapped river's. (Snapping the USGS location directly can catch a small
                                gully: Las Vegas Wash at Pabco Rd, 09419700, gave 0.5 km2 that way in the Oct 16 trial.)
  2. ss-delineate/v1/delineate/sshydro/{state}   the watershed ("globalwatershed", GlobalWshd = 1)
  3. ss-hydro/v1/basin-characteristics/calculate (bcLabels = DRNAREA)   drainage area, sq mi -> km2
The polygon's geodesic area is computed too, as a check on DRNAREA.
A gauge is used only if the snapped point is within MAX_SHIFT_M of the USGS location (so the basin is the gauge's)
and StreamStats allows delineation there (no "Delineation not allowed" exclusion zone). Otherwise it is kept in the
output with the reason, and replaced by the next gauge of the same group: the Caution gauges (not canals) with no
reach within 2 km matching USGS within 10% and Caution anywhere on their flowline (results/v1_gages_v2method.csv),
in order of how close RICON's coordinates are to USGS's (usgs_shift_m), one substitute per gauge that fails.
The choice never looks at the StreamStats area itself.

Outputs (00_reference/, with a row in manifest.csv): streamstats_gage_basins.gpkg (layer "basins"),
streamstats_gage_basins_requests.csv (one row per request).
"""
import json, os, sys, time, hashlib, urllib.request, urllib.error, urllib.parse
from datetime import date
import pandas as pd
import geopandas as gpd
from pyproj import Geod
from shapely.geometry import shape

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(HERE), "scripts"))
from common import VAL                                         # $RICON_DATA/validation
REF = os.path.join(VAL, "00_reference")
SQMI_KM2 = 2.589988110336
GEOD = Geod(ellps="WGS84")
SITES = ["09386300", "09456200", "09419700", "09400583", "09513910", "09419649", "09301000", "09136500", "09149400",
         "09195500"]                                  # the plan's 10 (ricon_gauge_area_recheck_plan.md, step 3)
MAX_SHIFT_M = 200
STATE = {"Arizona": "AZ", "Nevada": "NV", "Utah": "UT", "Colorado": "CO", "Wyoming": "WY", "New Mexico": "NM",
         "California": "CA"}
log = []


def call(url, data=None, tag=""):
    """GET (or POST json) with up to 3 tries; returns (json or None, status)."""
    status = ""
    for attempt in (1, 2, 3):
        t0 = time.time()
        try:
            req = urllib.request.Request(url, data=json.dumps(data).encode() if data is not None else None,
                                         headers={"Content-Type": "application/json"} if data is not None else {})
            with urllib.request.urlopen(req, timeout=600) as r:
                d = json.loads(r.read()); status = "200"
        except urllib.error.HTTPError as e:
            d, status = None, f"{e.code} {e.read()[:200].decode(errors='replace')}"
        except Exception as e:
            d, status = None, f"error {type(e).__name__}: {e}"
        log.append(dict(date=str(date.today()), url=url.split("?")[0], query=url.split("?")[1] if "?" in url else "",
                        tag=tag, attempt=attempt, status=status, seconds=round(time.time() - t0, 1)))
        time.sleep(1)
        if d is not None:
            return d, status
        time.sleep(10 * attempt)
    return None, status


def snap(st, lat, lon, tag):
    q = urllib.parse.urlencode({"region": st, "lat": lat, "lon": lon})
    d, s = call(f"https://streamstats.usgs.gov/pourpoint/v1/snap/str900?{q}", tag=tag)
    if d and d.get("couldSnap"):
        return d["output"]["coordinates"]
    return None


usgs = pd.read_parquet(os.path.join(REF, "usgs_sites_crb.parquet"))
g = pd.read_csv(os.path.join(VAL, "results", "v1_gages_v2method.csv"), dtype={"IDS": str})
grp = g[(g.da_class == "Caution") & g.drainage_area_km2.notna() & ~g.canal_or_ditch]
grp = grp[~((grp.best_err.abs() < 0.10) & ~grp.best_is_ricon)
          & ((grp.TOTDASQKM < 0.5 * grp.drainage_area_km2) | (grp.TOTDASQKM - grp.AREASQKM > 1.5 * grp.drainage_area_km2))]
queue = [x.replace("Point.", "") for x in grp.sort_values(["usgs_shift_m", "IDS"]).IDS if x.replace("Point.", "") not in SITES]
print(f"group: {len(grp)} gauges; plan's 10 all in it: {set(SITES) <= set(x.replace('Point.', '') for x in grp.IDS)}")


def try_site(site):
    """Returns (row, geometry or None); row status is 'ok' or the reason the gauge can't be used."""
    u = usgs[usgs.site_no == site].iloc[0]
    st = STATE.get(u.state_name, "")
    row = dict(site_no=site, IDS=f"Point.{site}", name=u.monitoring_location_name, state=st, usgs_lon=u.lon,
               usgs_lat=u.lat, nwis_total_km2=u.drainage_area_km2, nwis_contrib_km2=u.contributing_drainage_area_km2)
    body = {"inputs": [{"id": "lat", "type": "text/plain", "value": f"{u.lat:.7f}"},
                       {"id": "lon", "type": "text/plain", "value": f"{u.lon:.7f}"},
                       {"id": "direction", "type": "text/plain", "value": "up"}]}
    t, _ = call("https://api.water.usgs.gov/nldi/pygeoapi/processes/nldi-flowtrace/execution", body, f"{site}_nldi_trace")
    ip = [f["properties"]["intersection_point"] for f in (t or {}).get("features", []) if f.get("id") == "upstreamFlowline"]
    if not ip:
        return dict(row, status="NLDI flowtrace failed"), None
    pt = snap(st, ip[0][1], ip[0][0], f"{site}_snap_nldi")
    if pt is None:
        return dict(row, status="NLDI flowline point can't be snapped to the StreamStats stream grid"), None
    row.update(ss_lon=pt[0], ss_lat=pt[1], snap_shift_m=round(GEOD.inv(u.lon, u.lat, pt[0], pt[1])[2], 1))
    if row["snap_shift_m"] > MAX_SHIFT_M:
        return dict(row, status=f"snapped point {row['snap_shift_m']:.0f} m from the USGS location"), None
    msg, _ = call(f"https://streamstats.usgs.gov/pourpoint/v2/exclude/messages/{st}?{urllib.parse.urlencode({'pt': f'POINT({pt[0]} {pt[1]})'})}",
                  tag=f"{site}_exclude")
    if msg:
        return dict(row, status=f"StreamStats exclusion zone: {'; '.join(map(str, msg))}"), None
    q = urllib.parse.urlencode({"lat": pt[1], "lon": pt[0]})
    d, s = call(f"https://streamstats.usgs.gov/ss-delineate/v1/delineate/sshydro/{st}?{q}", tag=f"{site}_delineate")
    ws = None
    for fc in (d or {}).get("bcrequest", {}).get("wsresp", {}).get("featurecollection", [[]])[0]:
        if fc.get("name") == "globalwatershed":
            for f in fc["feature"]["features"]:
                if f.get("properties", {}).get("GlobalWshd") == 1:
                    ws = f
    if ws is None:
        return dict(row, status=f"delineation failed: {s}"), None
    geom = shape(ws["geometry"])
    row.update(ss_poly_km2=round(abs(GEOD.geometry_area_perimeter(geom)[0]) / 1e6, 3),
               ss_warning=(ws["properties"].get("WarningMsg") or "").strip(", "), ss_edited=ws["properties"].get("Edited"))
    d["bcrequest"]["bcLabels"] = "DRNAREA"
    bc, s = call("https://streamstats.usgs.gov/ss-hydro/v1/basin-characteristics/calculate", d, f"{site}_drnarea")
    v = [p.get("value") for p in (bc or []) if str(p.get("code", "")).upper() == "DRNAREA"] if isinstance(bc, list) else []
    if not v:
        return dict(row, status=f"DRNAREA failed: {s} {str(bc)[:200]}"), geom
    return dict(row, ss_drnarea_sqmi=v[0], ss_drnarea_km2=round(v[0] * SQMI_KM2, 3), status="ok"), geom


rows, geoms = [], []
todo = [(s, "plan") for s in SITES]
while todo:
    site, role = todo.pop(0)
    row, geom = try_site(site)
    rows.append(dict(row, role=role)); geoms.append(geom)
    print(site, role, row.get("ss_drnarea_km2"), row.get("ss_poly_km2"), row["status"], flush=True)
    if row["status"] != "ok" and queue:
        todo.append((queue.pop(0), f"substitute for {site}"))
SITES = [r["site_no"] for r in rows]

out = gpd.GeoDataFrame(pd.DataFrame(rows), geometry=geoms, crs="EPSG:4326")
gpkg = os.path.join(REF, "streamstats_gage_basins.gpkg")
if os.path.exists(gpkg): os.remove(gpkg)
out.to_file(gpkg, layer="basins", driver="GPKG")
pd.DataFrame(log).to_csv(os.path.join(REF, "streamstats_gage_basins_requests.csv"), index=False)
ok = int((out.status == "ok").sum())
man_path = os.path.join(REF, "manifest.csv")
man = pd.read_csv(man_path, dtype=str)
man = man[man.dataset != "streamstats_gage_basins"]
man = pd.concat([man, pd.DataFrame([dict(
    dataset="streamstats_gage_basins", file="streamstats_gage_basins.gpkg",
    source_url="https://streamstats.usgs.gov/{pourpoint/v1/snap/str900,ss-delineate/v1/delineate/sshydro,ss-hydro/v1/basin-characteristics/calculate}",
    citation="U.S. Geological Survey StreamStats (ss-delineate 1.2.0)", access_date=str(date.today()),
    filter=f"B3 area-definition gauges at the USGS location (plan's 10 + substitutes): {', '.join(SITES)}", n_rows=str(len(out)),
    size_mb=f"{os.path.getsize(gpkg) / 1e6:.3f}", md5=hashlib.md5(open(gpkg, 'rb').read()).hexdigest(),
    script="fetch_streamstats.py", note=f"{ok} of {len(out)} with DRNAREA; requests in streamstats_gage_basins_requests.csv")])])
man.to_csv(man_path, index=False, quoting=1)
print(f"\n{ok} of {len(out)} with DRNAREA")
