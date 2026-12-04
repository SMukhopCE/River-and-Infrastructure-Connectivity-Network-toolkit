"""
conus_to_geopackage.py -- CONUS RICON as one GeoPackage, the way ricon_to_geopackage.py does it for the CRB.

Layers (WGS 84):
  ricon_nodes  (Point)       every node row of each region's CombinedPtsInfo.csv (its own LONGITUDE/LATITUDE), + region
  ricon_edges  (LineString)  each region's EdgeList.csv as straight node-to-node lines, + region
Run units: the 18 drainage areas, with the combined runs MS/full_10 (VPU 10L + 10U) and SA/full (03N + 03S + 03W) used
in place of their parts, since they carry the edges that cross between those VPUs. Exact duplicate node rows are kept
once (SA/full lists 4 Altamaha gauges twice). Flowlines are not included yet: the linked flowlines are in each region's
joined_flowline.rds, which needs R to export.

Usage (from anywhere; data in $RICON_DATA/validation/conus/):
  python3 -I conus_to_geopackage.py v1                       # published CONUS v1 (HydroShare bag)
  python3 -I conus_to_geopackage.py v2 <runs_root> <out.gpkg>  # later, for the v2 runs (same layout per region)
"""
import os, sys, shutil
import pandas as pd
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts"))
from common import VAL                       # $RICON_DATA/validation (see validation/README.md)
from gpkg_writer import GeoPackageWriter, point_blob, linestring_blob
C = os.path.join(VAL, "conus")
BAG = os.path.join(C, "00_hydroshare", "d31bf19dbd5042b5960e374e9c9b2e94", "data", "contents")
UNITS = ["CA", "CO", "GB", "GL", "MA", "NE", "PN", "RG", "SR", "TX",
         "MS/VPU_05", "MS/VPU_06", "MS/VPU_07", "MS/VPU_08", "MS/full_10", "MS/VPU_11", "SA/full"]

def unit_dir(root, u):
    a, *b = u.split("/")
    return os.path.join(root, "Draingage_area_" + a, *b)

def sql_type(s):
    if pd.api.types.is_integer_dtype(s): return "INTEGER"
    if pd.api.types.is_float_dtype(s): return "REAL"
    return "TEXT"

def clean(v):
    if pd.isna(v): return None
    return v.item() if hasattr(v, "item") else v

def main():
    which = sys.argv[1] if len(sys.argv) > 1 else "v1"
    root = BAG if which == "v1" else sys.argv[2]
    out = os.path.join(C, "gis", "ricon_conus_v1.gpkg") if which == "v1" else sys.argv[3]
    N, E = [], []
    for u in UNITS:
        d = unit_dir(root, u)
        n = pd.read_csv(os.path.join(d, "CombinedPtsInfo.csv"), dtype={"IDS": str, "NAME": str}, encoding="latin-1")
        k = len(n); n = n.drop_duplicates(); 
        if len(n) < k: print(f"  {u}: {k - len(n)} exact duplicate node rows kept once")
        e = pd.read_csv(os.path.join(d, "EdgeList.csv"), dtype={"FROM_NODE": str, "TO_NODE": str}, encoding="latin-1")
        n.insert(0, "region", u); e.insert(0, "region", u)
        N.append(n); E.append(e)
    N = pd.concat(N, ignore_index=True); E = pd.concat(E, ignore_index=True)
    xy = {(r.region, r.IDS): (float(r.LONGITUDE), float(r.LATITUDE)) for r in N.itertuples()}
    tmp = os.path.join(os.path.expanduser("~"), "ricon_conus_tmp.gpkg")
    g = GeoPackageWriter(tmp, overwrite=True)
    nf = [(c, sql_type(N[c])) for c in N.columns]
    g.create_layer("ricon_nodes", "POINT", 4326, nf)
    rows = [(point_blob(float(r["LONGITUDE"]), float(r["LATITUDE"]), 4326), *[clean(r[c]) for c, _ in nf]) for _, r in N.iterrows()]
    g.insert_rows("ricon_nodes", [c for c, _ in nf], rows)
    g.update_extent("ricon_nodes", N.LONGITUDE.min(), N.LATITUDE.min(), N.LONGITUDE.max(), N.LATITUDE.max())
    ef = [(c, sql_type(E[c])) for c in E.columns]
    g.create_layer("ricon_edges", "LINESTRING", 4326, ef)
    rows, miss = [], 0
    for _, r in E.iterrows():
        a, b = xy.get((r.region, r.FROM_NODE)), xy.get((r.region, r.TO_NODE))
        if a is None or b is None: miss += 1; continue
        rows.append((linestring_blob([a, b], 4326), *[clean(r[c]) for c, _ in ef]))
    g.insert_rows("ricon_edges", [c for c, _ in ef], rows)
    g.update_extent("ricon_edges", N.LONGITUDE.min(), N.LATITUDE.min(), N.LONGITUDE.max(), N.LATITUDE.max())
    g.close(); os.makedirs(os.path.dirname(out), exist_ok=True); shutil.copyfile(tmp, out); os.remove(tmp)
    print(f"{out}: {len(N)} nodes, {len(rows)} edges ({miss} edges with an endpoint missing from the node table, left out)")
    print(N.groupby("region").size().to_string())

if __name__ == "__main__":
    main()
