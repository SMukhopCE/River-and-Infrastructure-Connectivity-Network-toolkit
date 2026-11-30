"""
conus_positions.py -- recompute each CONUS node's position on its existing v1 flowline (Shana, Nov 24).

Not a re-snap: COMID and NEAREST_LINE_ID stay as in v1. Modelled on validation/scripts/snap_points.py, but
 - in the UTM zone (NAD83) of the flowline's mean longitude, not one zone for the whole region;
 - DISTFROMNODE = fraction * LENGTHKM * 1000 and DISTTONODE = (1 - fraction) * LENGTHKM * 1000, where fraction is the
   share of the flowline (from its first vertex, the upstream end) up to the point on it nearest the node's coordinates.
 Then DIST_FROMHWKM = max(ARBOLATESU - DISTTONODE / 1000, 0) and SNAP_DIST = distance from the coordinates to the line (m).

Usage: python3 -I conus_positions.py <REGION> [<REGION> ...] | all     (geometry from export_geom.R in work/geom/)
Points whose COMID is not in the region's flowline table are left out and listed (as run_conus_v2.R --drop-outside);
exact duplicate rows are kept once. Writes work/inputs_v2pos/<REGION>/: nodes_v2pos.csv (v1 columns, for
conus_min_checks.py --nodes), dams_v2.csv and sites_v2.csv (for run_conus_v2.R --inputs), dropped_not_in_vaa.csv,
position_changes.csv. Summary of the tests over all regions run: results/v2pos_summary.csv.
"""
import os, sys
import numpy as np, pandas as pd
from pyproj import Transformer
from shapely import LineString, Point
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import conus_min_checks as cm

CONUS = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
OUT = os.path.join(CONUS, "work", "inputs_v2pos")
_tr = {}


def to_utm(zone):
    if zone not in _tr:                                   # NAD83 / UTM zone
        _tr[zone] = Transformer.from_crs("EPSG:4269", f"EPSG:{26900 + zone}", always_xy=True)
    return _tr[zone]


def load_geom(region):
    g = pd.read_csv(os.path.join(CONUS, "work", "geom", region.replace("/", "_") + ".csv"))
    assert (g.PART == 1).all(), "multi-part flowline"
    assert (g.FLOWDIR == "With Digitized").all(), "flowline not digitised with the flow"
    return {c: d for c, d in g.groupby("COMID", sort=False)}


def place(lon, lat, d):
    """fraction from the first vertex, distance to the line (m), distance to the nearest end of the line (m)."""
    x, y = d.LON.values, d.LAT.values
    tr = to_utm(int((x.mean() + 180) // 6) + 1)
    line = LineString(np.c_[tr.transform(x, y)])
    p = Point(tr.transform(lon, lat))
    s = line.project(p)
    return s / line.length, p.distance(line)


def v1_pattern(n, d, fr):
    """how v1's two distances relate to the geometry: forward/reversed, along the line or straight-line (chord), or none."""
    x, y = d.LON.values, d.LAT.values
    tr = to_utm(int((x.mean() + 180) // 6) + 1)
    X, Y = tr.transform(x, y); line = LineString(np.c_[X, Y])
    s = fr * line.length; t = line.length - s; q = line.interpolate(s)
    c1, c2 = np.hypot(q.x - X[0], q.y - Y[0]), np.hypot(q.x - X[-1], q.y - Y[-1])
    tol = max(30.0, 0.01 * line.length); f, o = n.DISTFROMNODE, n.DISTTONODE
    hit = lambda a, b: abs(a - f) < tol and abs(b - o) < tol
    fw, rv = min(abs(s - f) + abs(t - o), abs(c1 - f) + abs(c2 - o)), min(abs(t - f) + abs(s - o), abs(c2 - f) + abs(c1 - o))
    clear = abs(fr - 0.5) > 0.15 and abs(fw - rv) > 2 * tol
    return dict(adds_up=abs(f + o - d.LENGTHKM.iloc[0] * 1000) < max(50, 0.005 * d.LENGTHKM.iloc[0] * 1000),
                fits_any=hit(s, t) or hit(t, s) or hit(c1, c2) or hit(c2, c1),
                clear_forward=clear and fw < rv, clear_reversed=clear and rv < fw)


def run(region, quiet=False):
    n = cm.rcsv(os.path.join(cm.region_dir(region), "CombinedPtsInfo.csv"), dtype=cm.STR)
    cols = list(n.columns); n_rows = len(n)
    n = n.drop_duplicates().reset_index(drop=True)
    assert not n.IDS.duplicated().any(), "node IDs listed twice with different attributes"
    num = ["LONGITUDE", "LATITUDE", "NEAREST_LINE_ID", "COMID", "ARBOLATESU", "SNAP_DIST", "DISTFROMNODE", "DISTTONODE", "DIST_FROMHWKM"]
    v1 = n.copy(); v1[num] = v1[num].apply(pd.to_numeric)
    assert (v1.COMID == v1.NEAREST_LINE_ID).all()
    G = load_geom(region)
    inside = v1.COMID.isin(list(G))
    vaa = cm.load_vaa(region)
    assert set(v1.COMID[~inside]).isdisjoint(vaa.COMID), "a COMID is in the flowline table but has no geometry"
    dropped = n[~inside]; v = v1[inside].reset_index(drop=True); raw = n[inside].reset_index(drop=True)
    rows = []
    for p in v.itertuples():
        d = G[p.COMID]; fr, snap = place(p.LONGITUDE, p.LATITUDE, d)
        m = float(d.LENGTHKM.iloc[0]) * 1000
        rows.append(dict(FRAC=fr, LENGTHKM=m / 1000, VAA_ARB=float(d.ARBOLATESU.iloc[0]), SNAP_DIST=snap,
                         DISTFROMNODE=fr * m, DISTTONODE=(1 - fr) * m, **v1_pattern(p, d, fr)))
    r = pd.DataFrame(rows)
    assert (r.VAA_ARB - v.ARBOLATESU).abs().max() < 1e-6, "ARBOLATESU differs from PlusFlowlineVAA"
    new = raw.copy()
    new["SNAP_DIST"], new["DISTFROMNODE"], new["DISTTONODE"] = r.SNAP_DIST, r.DISTFROMNODE, r.DISTTONODE
    new["DIST_FROMHWKM"] = np.maximum(v.ARBOLATESU - r.DISTTONODE / 1000, 0)
    for c in ("COMID", "NEAREST_LINE_ID"):
        assert (pd.to_numeric(new[c]) == v[c]).all()
    ch = pd.DataFrame(dict(IDS=v.IDS, POINTTYPE=v.POINTTYPE, COMID=v.COMID, LENGTHKM=r.LENGTHKM, FRAC=r.FRAC,
        DFN_v1=v.DISTFROMNODE, DFN_new=r.DISTFROMNODE, DTN_v1=v.DISTTONODE, DTN_new=r.DISTTONODE,
        SNAP_v1=v.SNAP_DIST, SNAP_new=r.SNAP_DIST, HW_v1=v.DIST_FROMHWKM, HW_new=new.DIST_FROMHWKM))
    ch["shift_m"] = (r.DISTFROMNODE - v.DISTFROMNODE).abs()
    ch["changed"] = np.maximum(ch.shift_m, (r.DISTTONODE - v.DISTTONODE).abs()) > 10
    # v1 position after undoing its swapped ends (v1's two distances, rescaled to the flowline)
    tot = v.DISTFROMNODE + v.DISTTONODE
    ch["shift_if_v1_ends_swapped_m"] = ((1 - v.DISTFROMNODE / tot.where(tot > 0)) * r.LENGTHKM * 1000 - r.DISTFROMNODE).abs()
    for c in ("adds_up", "fits_any", "clear_forward", "clear_reversed"):
        ch[c] = r[c]
    # order of nodes on one flowline
    o = ch[ch.groupby("COMID").IDS.transform("size") > 1]
    flips = sum(tuple(g.sort_values("HW_v1").IDS) != tuple(g.sort_values("HW_new").IDS) for _, g in o.groupby("COMID"))
    s = (r.DISTFROMNODE + r.DISTTONODE) / 1000 - r.LENGTHKM
    S = dict(region=region, rows=n_rows, exact_dups=n_rows - len(n), outside=int((~inside).sum()), nodes=len(v),
             max_sum_err_km=s.abs().max(), n_changed=int(ch.changed.sum()), shift_median_m=ch.shift_m.median(), shift_p95_m=ch.shift_m.quantile(.95),
             shift_max_m=ch.shift_m.max(), swapfix_median_m=ch.shift_if_v1_ends_swapped_m.median(), clear_forward=int(r.clear_forward.sum()),
             clear_reversed=int(r.clear_reversed.sum()), adds_up=int(r.adds_up.sum()), adds_up_fwd=int((r.adds_up & r.clear_forward).sum()),
             adds_up_rev=int((r.adds_up & r.clear_reversed).sum()), fits_no_pattern=int((~r.fits_any).sum()),
             flowlines_2plus=int(o.COMID.nunique()), order_flips=int(flips), snap_gt500m=int((r.SNAP_DIST > 500).sum()),
             snap_gt1000m=int((r.SNAP_DIST > 1000).sum()), snap_max_m=r.SNAP_DIST.max(), at_end=int(((r.FRAC < 1e-9) | (r.FRAC > 1 - 1e-9)).sum()))
    d = os.path.join(OUT, region); os.makedirs(d, exist_ok=True)
    new[cols].to_csv(os.path.join(d, "nodes_v2pos.csv"), index=False)
    inp = new[[c for c in cols if c not in ("NODENAME", "LEVELPATHI")]].copy(); inp["GEOMETRY"] = "NA"
    inp[inp.POINTTYPE == "dam"].to_csv(os.path.join(d, "dams_v2.csv"), index=False)
    inp[inp.POINTTYPE == "gage"].to_csv(os.path.join(d, "sites_v2.csv"), index=False)
    assert inp.POINTTYPE.isin(["dam", "gage"]).all()
    dropped.to_csv(os.path.join(d, "dropped_not_in_vaa.csv"), index=False)
    ch.to_csv(os.path.join(d, "position_changes.csv"), index=False)
    return S, ch


if __name__ == "__main__":
    regs = list(cm.REGIONS) if sys.argv[1:] == ["all"] else sys.argv[1:]
    T = pd.DataFrame([run(r)[0] for r in regs])
    pd.set_option("display.width", 300); pd.set_option("display.max_columns", 40)
    print(T.round(3).to_string(index=False))
    if sys.argv[1:] == ["all"]:
        T.to_csv(os.path.join(cm.RESULTS, "v2pos_summary.csv"), index=False)
