"""
far_snap_review.py -- review package for CONUS nodes snapped more than 5 km from their NHDPlusV2 flowline
(Nov 24, 2026). Snap distances from work/inputs_v2pos/<REGION>/position_changes.csv (conus_positions.py);
combined runs (MS/full_10, SA/full) are left out, so each node is counted once.

Writes far_snap_review/: far_snap_nodes.csv (one row per node, decision/note columns) and far_snap_review.gpkg:
  fs_node       the node's own coordinates (CombinedPtsInfo LONGITUDE/LATITUDE)
  fs_snapped    the nearest point on the flowline it is assigned to
  fs_snap_link  line from the node to that point
  fs_flowline   the assigned flowline (geometry from work/geom/<REGION>.csv)
  fs_v1_edges   v1 edges into or out of the node (straight lines, v1 EDGE_LENGTHKM)
Refuses to overwrite the sheet once a decision is filled in. Data in $RICON_DATA/validation/conus/.
"""
import csv, glob, math, os, shutil, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts"))
from common import VAL                       # $RICON_DATA/validation (see validation/README.md)
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob
C = os.path.join(VAL, "conus")
BAG = os.path.join(C, "00_hydroshare", "d31bf19dbd5042b5960e374e9c9b2e94", "data", "contents")
OUT = os.path.join(C, "far_snap_review"); os.makedirs(OUT, exist_ok=True)
SHEET = os.path.join(OUT, "far_snap_nodes.csv")
LIMIT_M = 5000
if os.path.exists(SHEET) and any(r["decision"].strip() for r in csv.DictReader(open(SHEET))):
    sys.exit("far_snap_nodes.csv already has answers; not overwriting.")

def region_dir(reg):
    a, *b = reg.split("/")
    return os.path.join(BAG, "Draingage_area_" + a, *b)

def nearest_on_line(lon, lat, pts):
    kx, ky = 111.320 * math.cos(math.radians(lat)), 110.574
    best = None
    for (x1, y1), (x2, y2) in zip(pts, pts[1:]):
        ax, ay = (x1 - lon) * kx, (y1 - lat) * ky; bx, by = (x2 - lon) * kx, (y2 - lat) * ky
        dx, dy = bx - ax, by - ay; L = dx * dx + dy * dy
        t = 0 if L == 0 else max(0, min(1, -(ax * dx + ay * dy) / L))
        px, py = ax + t * dx, ay + t * dy; d = math.hypot(px, py)
        if best is None or d < best[0]: best = (d, lon + px / kx, lat + py / ky)
    return best

rows, flow_need = [], {}
for p in sorted(glob.glob(os.path.join(C, "work", "inputs_v2pos", "*", "position_changes.csv")) +
                glob.glob(os.path.join(C, "work", "inputs_v2pos", "*", "*", "position_changes.csv"))):
    reg = os.path.relpath(os.path.dirname(p), os.path.join(C, "work", "inputs_v2pos"))
    if "full" in reg: continue
    for r in csv.DictReader(open(p)):
        if float(r["SNAP_new"] or 0) > LIMIT_M:
            rows.append(dict(region=reg, IDS=r["IDS"], POINTTYPE=r["POINTTYPE"], COMID=int(r["COMID"]),
                             FLOWLINE_KM=float(r["LENGTHKM"]), snap_v1_km=round(float(r["SNAP_v1"]) / 1000, 2),
                             snap_km=round(float(r["SNAP_new"]) / 1000, 2)))
            flow_need.setdefault(reg, set()).add(int(r["COMID"]))

pts_info, geoms = {}, {}
for reg in flow_need:
    with open(os.path.join(region_dir(reg), "CombinedPtsInfo.csv"), encoding="latin-1") as f:
        for r in csv.DictReader(f): pts_info[(reg, r["IDS"])] = r
    parts = {}
    with open(os.path.join(C, "work", "geom", reg.replace("/", "_") + ".csv")) as f:
        for r in csv.DictReader(f):
            c = int(r["COMID"])
            if c in flow_need[reg]:
                parts.setdefault((c, int(r["PART"])), []).append((int(r["VERTEX"]), float(r["LON"]), float(r["LAT"])))
    for (c, part), v in parts.items():
        geoms.setdefault((reg, c), []).append([(x, y) for _, x, y in sorted(v)])

edges = []
for row in rows:
    reg, n = row["region"], row["IDS"]; pi = pts_info[(reg, n)]
    row.update(NAME=pi["NAME"], LONGITUDE=float(pi["LONGITUDE"]), LATITUDE=float(pi["LATITUDE"]), LEVELPATHI=pi.get("LEVELPATHI", ""))
    best = min((nearest_on_line(row["LONGITUDE"], row["LATITUDE"], part) for part in geoms[(reg, row["COMID"])] if len(part) > 1),
               key=lambda b: b[0])
    row.update(check_km=round(best[0], 2), snapped_lon=round(best[1], 6), snapped_lat=round(best[2], 6),
               flowline_mid_lon=round(geoms[(reg, row["COMID"])][0][len(geoms[(reg, row["COMID"])][0]) // 2][0], 6),
               flowline_mid_lat=round(geoms[(reg, row["COMID"])][0][len(geoms[(reg, row["COMID"])][0]) // 2][1], 6))
    ins, outs = [], []
    with open(os.path.join(region_dir(reg), "EdgeList.csv"), encoding="latin-1") as f:
        for e in csv.DictReader(f):
            if n in (e["FROM_NODE"], e["TO_NODE"]):
                other = e["TO_NODE"] if e["FROM_NODE"] == n else e["FROM_NODE"]
                o = pts_info.get((reg, other))
                km = float(e["EDGE_LENGTHKM"])
                (outs if e["FROM_NODE"] == n else ins).append(f"{other} {e['TO_NODE_NAME'] if e['FROM_NODE'] == n else e['FROM_NODE_NAME']} ({km:.1f} km)")
                if o: edges.append((reg, n, e["FROM_NODE"], e["TO_NODE"], km, float(pts_info[(reg, e['FROM_NODE'])]["LONGITUDE"]),
                                    float(pts_info[(reg, e['FROM_NODE'])]["LATITUDE"]), float(pts_info[(reg, e['TO_NODE'])]["LONGITUDE"]),
                                    float(pts_info[(reg, e['TO_NODE'])]["LATITUDE"])))
    row.update(v1_edges_out="; ".join(outs) or "none", v1_edges_in="; ".join(ins) or "none", decision="", note="")

cols = ["region", "IDS", "NAME", "POINTTYPE", "LONGITUDE", "LATITUDE", "COMID", "LEVELPATHI", "FLOWLINE_KM", "snap_v1_km",
        "snap_km", "check_km", "snapped_lon", "snapped_lat", "v1_edges_out", "v1_edges_in", "decision", "note"]
rows.sort(key=lambda r: -r["snap_km"])
with open(SHEET, "w", newline="") as f:
    w = csv.DictWriter(f, fieldnames=cols, extrasaction="ignore"); w.writeheader(); w.writerows(rows)

tmp = os.path.join(os.path.expanduser("~"), "far_snap_review_tmp.gpkg")
g = GeoPackageWriter(tmp, overwrite=True)
nf = [("region", "TEXT"), ("IDS", "TEXT"), ("NAME", "TEXT"), ("POINTTYPE", "TEXT"), ("COMID", "INTEGER"), ("snap_km", "REAL")]
def ext(layer, xs, ys): g.update_extent(layer, min(xs), min(ys), max(xs), max(ys))
for layer, lx, ly in (("fs_node", "LONGITUDE", "LATITUDE"), ("fs_snapped", "snapped_lon", "snapped_lat")):
    g.create_layer(layer, "POINT", 4326, nf)
    g.insert_rows(layer, [f[0] for f in nf], [(point_blob(r[lx], r[ly], 4326), r["region"], r["IDS"], r["NAME"], r["POINTTYPE"], r["COMID"], r["snap_km"]) for r in rows])
    ext(layer, [r[lx] for r in rows], [r[ly] for r in rows])
g.create_layer("fs_snap_link", "LINESTRING", 4326, nf)
g.insert_rows("fs_snap_link", [f[0] for f in nf], [(linestring_blob([(r["LONGITUDE"], r["LATITUDE"]), (r["snapped_lon"], r["snapped_lat"])], 4326),
              r["region"], r["IDS"], r["NAME"], r["POINTTYPE"], r["COMID"], r["snap_km"]) for r in rows])
ext("fs_snap_link", [r["LONGITUDE"] for r in rows] + [r["snapped_lon"] for r in rows], [r["LATITUDE"] for r in rows] + [r["snapped_lat"] for r in rows])
ff = [("region", "TEXT"), ("COMID", "INTEGER"), ("assigned_to", "TEXT")]
g.create_layer("fs_flowline", "LINESTRING", 4326, ff); fr, bx = [], []
for (reg, c), parts in geoms.items():
    who = "; ".join(r["IDS"] for r in rows if r["region"] == reg and r["COMID"] == c)
    for part in parts:
        if len(part) > 1: fr.append((linestring_blob(part, 4326), reg, c, who)); bx += part
g.insert_rows("fs_flowline", [f[0] for f in ff], fr); ext("fs_flowline", [p[0] for p in bx], [p[1] for p in bx])
ef = [("region", "TEXT"), ("review_node", "TEXT"), ("FROM_NODE", "TEXT"), ("TO_NODE", "TEXT"), ("EDGE_LENGTHKM_v1", "REAL")]
g.create_layer("fs_v1_edges", "LINESTRING", 4326, ef)
g.insert_rows("fs_v1_edges", [f[0] for f in ef], [(linestring_blob([(a, b), (c, d)], 4326), reg, n, fr_, to, km) for reg, n, fr_, to, km, a, b, c, d in edges])
if edges: ext("fs_v1_edges", [e[5] for e in edges] + [e[7] for e in edges], [e[6] for e in edges] + [e[8] for e in edges])
g.close(); shutil.copyfile(tmp, os.path.join(OUT, "far_snap_review.gpkg")); os.remove(tmp)
for r in rows:
    print(f"{r['region']:11s} {r['IDS']:16s} {r['NAME'][:38]:38s} {r['POINTTYPE']:4s} snap {r['snap_km']:6.1f} km (check {r['check_km']:6.1f}) | out: {r['v1_edges_out'][:70]} | in: {r['v1_edges_in'][:60]}")
