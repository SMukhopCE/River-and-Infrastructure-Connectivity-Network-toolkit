"""
snap_points.py -- place a RICON point on a given NHDPlusV2 flowline, the way the 2020 toolkit did.

The toolkit's data prep (vignettes/dataprep_CRB.Rmd) sets COMID / NEAREST_LINE_ID, then
  distance_fromNodes()     projects the point and the flowline to UTM zone 12, snaps the point to the nearest point
                           of the line (maptools::snapPointsToLines), DISTFROMNODE = length along the line from its
                           first vertex to that point (lengthToPoint), DISTTONODE = projected line length - DISTFROMNODE
                           (metres);
  distance_FromHeadWater() ARBOLATESU of the flowline, DIST_FROMHWKM = max(ARBOLATESU - DISTTONODE / 1000, 0) (km);
  SNAP_DIST                distance from the point to the line (metres).
maptools and rgeos are no longer on CRAN, so this module redoes the same geometry with pyproj + shapely.
validate() recomputes every published v1 node on its own flowline and compares (run this file to see it).

snap(lon, lat, comid) -> dict with COMID, NEAREST_LINE_ID, ARBOLATESU, SNAP_DIST, DISTFROMNODE, DISTTONODE,
                         DIST_FROMHWKM, GEOMETRY (UTM 12 snapped point, written like the v1 inputs)
"""
import sys
from functools import lru_cache
from pyproj import Transformer
from shapely import LineString, Point
from common import *
sys.path.insert(0, HERE)                  # shp_reader, gpkg_writer
from shp_reader import iter_shp_geometries

UTM = "+proj=utm +zone=12 +ellps=WGS84"        # as in the toolkit (zone 12 for the whole basin)
_to_utm = Transformer.from_crs("EPSG:4326", UTM, always_xy=True)


@lru_cache(maxsize=1)
def _flowlines():
    fl = load_flowlines()
    geoms = {}
    for c, parts in zip(fl.COMID.values, iter_shp_geometries(os.path.join(ROOT, "shapefiles_ricon_crb", "linked_nhdflowlines.shp"))):
        pts = [p for part in parts for p in part]
        if len(pts) >= 2:
            geoms[int(c)] = pts
    return fl.set_index("COMID"), geoms


@lru_cache(maxsize=4096)
def _line_utm(comid):
    fl, geoms = _flowlines()
    pts = geoms[int(comid)]
    x, y = _to_utm.transform([p[0] for p in pts], [p[1] for p in pts])
    return LineString(list(zip(x, y)))


def snap(lon, lat, comid):
    fl, geoms = _flowlines()
    comid = int(comid)
    if comid not in geoms:
        raise KeyError(f"COMID {comid} is not a flowline in the basin")
    line = _line_utm(comid)
    px, py = _to_utm.transform(lon, lat)
    p = Point(px, py)
    d_from = line.project(p)
    sp = line.interpolate(d_from)
    d_to = line.length - d_from
    arb = float(fl.at[comid, "ARBOLATESU"])
    return {"COMID": comid, "NEAREST_LINE_ID": comid, "ARBOLATESU": arb, "SNAP_DIST": p.distance(line),
            "DISTFROMNODE": d_from, "DISTTONODE": d_to, "DIST_FROMHWKM": max(arb - 0.001 * d_to, 0.0),
            "GEOMETRY": f"c({sp.x!r}, {sp.y!r})"}


def validate():
    """Recompute every v1 node on its published flowline; returns a table of differences."""
    tk = V1_IN                                 # the 2020 point inputs
    v1 = pd.concat([pd.read_csv(os.path.join(tk, "nid_df.csv")), pd.read_csv(os.path.join(tk, "sites_df.csv"))])
    rows = []
    for r in v1.itertuples():
        s = snap(r.LONGITUDE, r.LATITUDE, r.COMID)
        gx, gy = [float(v) for v in r.GEOMETRY[2:-1].split(",")]
        sx, sy = [float(v) for v in s["GEOMETRY"][2:-1].split(",")]
        rows.append(dict(IDS=r.IDS, POINTTYPE=r.POINTTYPE,
                         d_snap=s["SNAP_DIST"] - r.SNAP_DIST, d_from=s["DISTFROMNODE"] - r.DISTFROMNODE,
                         d_to=s["DISTTONODE"] - r.DISTTONODE, d_hw=s["DIST_FROMHWKM"] - r.DIST_FROMHWKM,
                         d_arb=s["ARBOLATESU"] - r.ARBOLATESU, d_geom=float(np.hypot(sx - gx, sy - gy))))
    return pd.DataFrame(rows)


if __name__ == "__main__":
    t = validate()
    q = lambda c: t[c].abs().quantile([0.5, 0.99, 1.0]).round(4).tolist()
    print(f"{len(t)} v1 nodes recomputed on their own flowline; |difference| at the 50th / 99th percentile / max:")
    for c, u in [("d_snap", "m  SNAP_DIST"), ("d_from", "m  DISTFROMNODE"), ("d_to", "m  DISTTONODE"),
                 ("d_hw", "km DIST_FROMHWKM"), ("d_arb", "km ARBOLATESU"), ("d_geom", "m  snapped point vs GEOMETRY")]:
        print(f"  {u:32s} {q(c)}")
