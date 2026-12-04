"""
Step B7 (v2 plan), P2: build the v2 toolkit inputs (nid_df_v2.csv, sites_df_v2.csv) from the approved node edits.

How a re-snap is applied in the toolkit: create_network() reads only IDS, NAME, POINTTYPE, COMID, NEAREST_LINE_ID,
DISTFROMNODE, DISTTONODE and DIST_FROMHWKM from each point (LEVELPATHI and the rest come from the flowline table by
COMID; GEOMETRY is dropped). So a re-snap needs no code change: the point's row in the input files gets the new
flowline and the distances recomputed the 2020 way (snap_points.py; reproduces all 3,000 v1 nodes to < 1e-7 m).

Base inputs: validation/v1_inputs/ (the 2020 nid_df.csv and sites_df.csv; see validation/README.md).
Source of edits: validation/pending_edits.csv, the approved list (the review sheets reach it in B7: B4 through
v1c_gage_review_summary.py, A4 and B6 by hand, since those sheets name no COMID). Rows used:
  drop_node    FROM_NODE                  the node is removed from the inputs
  resnap_node  FROM_NODE, NEW_COMID       the node moves to flowline NEW_COMID; with NEW_LONGITUDE / NEW_LATITUDE
                                          its coordinates are corrected too (e.g. a wrong longitude)
Coordinates of a re-snapped node (Shana, Oct 9: re-snapped gauges take the USGS coordinates), in this order:
  NEW_LONGITUDE / NEW_LATITUDE if given; for a gauge, else its current USGS location
  (00_reference/usgs_sites_crb.parquet); else the node's own v1 coordinates. changes.csv records the source.
Rows whose status starts with "proposed" are not applied yet (listed). A re-snap without NEW_COMID stops the build and
the nearest flowlines are listed as suggestions; --allow-incomplete skips such rows and marks the build incomplete.
Checks: every edited node exists, at most one node edit per node, NEW_COMID is a basin flowline, unchanged rows are
identical to v1. For re-snapped gauges the drainage-area error against USGS is reported before and after.

Outputs (validation/v2_inputs/ by default): nid_df_v2.csv, sites_df_v2.csv (same columns and order as v1),
changes.csv (one row per node edit, old and new values), build_summary.json.
Options: --edits PATH, --out DIR, --allow-incomplete.
"""
import argparse
from common import *
import snap_points as SP

TK_IN = V1_IN             # the 2020 nid_df.csv and sites_df.csv the edits apply to (not the v2 files in vignettes/)
SNAP_FIELDS = ["COMID", "NEAREST_LINE_ID", "ARBOLATESU", "SNAP_DIST", "DISTFROMNODE", "DISTTONODE", "DIST_FROMHWKM", "GEOMETRY"]
SNAP_CAP_M = 1000          # the toolkit's snap tolerance; a larger snap is reported, not refused


def usgs_coords():
    u = pd.read_parquet(os.path.join(VAL, "00_reference", "usgs_sites_crb.parquet"))
    u = u[u.lon.notna() & u.lat.notna()]
    return dict(zip(u.IDS, zip(u.lon.astype(float), u.lat.astype(float))))


def blank(v):
    return pd.isna(v) or str(v).strip() == ""


def suggestions(lon, lat, k=4, radius_m=1500):
    """Nearest flowlines to a point (for a re-snap without a target)."""
    fl, geoms = SP._flowlines()
    px, py = SP._to_utm.transform(lon, lat)
    out = []
    dlat, dlon = radius_m / 110570, radius_m / (111320 * np.cos(np.radians(lat)))
    for c, pts in geoms.items():
        xs = [p[0] for p in pts]; ys = [p[1] for p in pts]
        if max(xs) < lon - dlon or min(xs) > lon + dlon or max(ys) < lat - dlat or min(ys) > lat + dlat:
            continue
        d = SP._line_utm(c).distance(SP.Point(px, py))
        if d <= radius_m:
            r = fl.loc[c]
            out.append((round(d, 1), int(c), r.GNIS_NAME if isinstance(r.GNIS_NAME, str) else "", int(r.DIVERGENCE),
                        round(float(r.TOTDASQKM), 1)))
    return [dict(dist_m=d, COMID=c, name=n, DIVERGENCE=v, TOTDASQKM=a) for d, c, n, v, a in sorted(out)[:k]]


def da_at(row, fl):
    r = fl.loc[int(row["COMID"])]
    frac = min(max(row["DISTTONODE"] / (r.LENGTHKM * 1000), 0.0), 1.0)
    return float(r.TOTDASQKM - r.AREASQKM * frac)


def build(edits_path, allow_incomplete=False):
    nid = pd.read_csv(os.path.join(TK_IN, "nid_df.csv"), dtype={"IDS": str})
    sites = pd.read_csv(os.path.join(TK_IN, "sites_df.csv"), dtype={"IDS": str})
    v1 = {"dam": nid, "gage": sites}
    allv1 = pd.concat([nid, sites], ignore_index=True).set_index("IDS")
    ed = pd.read_csv(edits_path, dtype=str)
    for c in ["NEW_COMID", "NEW_LONGITUDE", "NEW_LATITUDE"]:
        if c not in ed.columns:
            ed[c] = ""
    ed["status"] = ed["status"].fillna("")
    node = ed[ed.action.isin(["drop_node", "resnap_node"])].copy()
    proposed = node[node.status.str.lower().str.startswith("proposed")]
    node = node[~node.index.isin(proposed.index)]
    problems, incomplete, changes = [], [], []

    unknown = node[~node.FROM_NODE.isin(allv1.index)]
    for r in unknown.itertuples():
        problems.append(f"{r.action} {r.FROM_NODE}: not a v1 node")
    dup = node[node.FROM_NODE.duplicated(keep=False)]
    if len(dup):
        problems.append(f"more than one node edit for {sorted(dup.FROM_NODE.unique())}")
    fl, geoms = SP._flowlines()

    new = {k: v.copy().set_index("IDS") for k, v in v1.items()}
    usgs = usgs_coords()
    for r in node[node.FROM_NODE.isin(allv1.index)].itertuples():
        ids = r.FROM_NODE; old = allv1.loc[ids]; t = old.POINTTYPE
        if r.action == "drop_node":
            new[t] = new[t].drop(index=ids)
            changes.append(dict(IDS=ids, NAME=old.NAME, POINTTYPE=t, action="drop_node", reason=r.reason))
            continue
        if blank(r.NEW_COMID):
            incomplete.append(dict(IDS=ids, NAME=old.NAME, current_COMID=int(old.COMID),
                                   nearest_flowlines=suggestions(old.LONGITUDE, old.LATITUDE)))
            continue
        try:
            target = int(float(r.NEW_COMID))
        except ValueError:
            problems.append(f"resnap_node {ids}: NEW_COMID '{r.NEW_COMID}' is not a number"); continue
        if target not in geoms:
            problems.append(f"resnap_node {ids}: COMID {target} is not a basin flowline"); continue
        if not blank(r.NEW_LONGITUDE) and not blank(r.NEW_LATITUDE):
            lon, lat, src = float(r.NEW_LONGITUDE), float(r.NEW_LATITUDE), "edit row"
        elif not blank(r.NEW_LONGITUDE) or not blank(r.NEW_LATITUDE):
            problems.append(f"resnap_node {ids}: give both NEW_LONGITUDE and NEW_LATITUDE, or neither"); continue
        elif t == "gage" and ids in usgs:
            (lon, lat), src = usgs[ids], "USGS"
        else:
            lon, lat, src = float(old.LONGITUDE), float(old.LATITUDE), "v1 (no USGS location)" if t == "gage" else "v1"
        s = SP.snap(lon, lat, target)
        for f in SNAP_FIELDS:
            new[t].at[ids, f] = s[f]
        new[t].at[ids, "LONGITUDE"], new[t].at[ids, "LATITUDE"] = lon, lat
        c = dict(IDS=ids, NAME=old.NAME, POINTTYPE=t, action="resnap_node", reason=r.reason,
                 coordinates_from=src, moved_coordinates=bool((lon, lat) != (float(old.LONGITUDE), float(old.LATITUDE))),
                 coordinate_shift_m=float(np.hypot((lon - old.LONGITUDE) * 111320 * np.cos(np.radians(lat)),
                                                   (lat - old.LATITUDE) * 110570)),
                 old_COMID=int(old.COMID), new_COMID=target, old_SNAP_DIST=float(old.SNAP_DIST), new_SNAP_DIST=s["SNAP_DIST"],
                 old_DIST_FROMHWKM=float(old.DIST_FROMHWKM), new_DIST_FROMHWKM=s["DIST_FROMHWKM"],
                 snap_over_cap=s["SNAP_DIST"] > SNAP_CAP_M)
        if t == "gage":
            c["old_DA_km2"] = da_at(old, fl); c["new_DA_km2"] = da_at(s, fl)
        changes.append(c)

    if incomplete and not allow_incomplete:
        problems.append(f"{len(incomplete)} re-snap(s) without NEW_COMID: " + ", ".join(i["IDS"] for i in incomplete))
    out = {k: v.reset_index()[v1[k].columns] for k, v in new.items()}
    # unchanged rows must be identical to v1
    touched = {c["IDS"] for c in changes}
    for k in out:
        a = v1[k][~v1[k].IDS.isin(touched)].reset_index(drop=True)
        b = out[k][~out[k].IDS.isin(touched)].reset_index(drop=True)
        if not a.equals(b):
            problems.append(f"{k}: unchanged rows differ from v1 (internal error)")
    return out, pd.DataFrame(changes), problems, incomplete, proposed


def gauge_da_report(ch):
    if ch.empty or "old_DA_km2" not in ch:
        return ch
    g = pd.read_csv(os.path.join(RES, "v1_gages.csv"), dtype={"IDS": str})[["IDS", "da_ref_km2"]]
    ch = ch.merge(g, on="IDS", how="left")
    ch["old_DA_err"] = (ch.old_DA_km2 - ch.da_ref_km2) / ch.da_ref_km2
    ch["new_DA_err"] = (ch.new_DA_km2 - ch.da_ref_km2) / ch.da_ref_km2
    return ch


def main(argv=None):
    ap = argparse.ArgumentParser()
    ap.add_argument("--edits", default=os.path.join(VAL, "pending_edits.csv"))
    ap.add_argument("--out", default=os.path.join(VAL, "v2_inputs"))
    ap.add_argument("--allow-incomplete", action="store_true")
    args = ap.parse_args(argv)
    out, ch, problems, incomplete, proposed = build(args.edits, args.allow_incomplete)
    ch = gauge_da_report(ch)
    if len(proposed):
        print(f"{len(proposed)} node edit(s) still 'proposed', not applied: {', '.join(proposed.FROM_NODE)}")
    for i in incomplete:
        print(f"re-snap without NEW_COMID: {i['IDS']} {i['NAME']} (now on COMID {i['current_COMID']}). Nearest flowlines:")
        for s in i["nearest_flowlines"]:
            print(f"    COMID {s['COMID']}  {s['dist_m']:7.1f} m  {s['name'] or '(no name)'}  DIVERGENCE {s['DIVERGENCE']}  "
                  f"TotDA {s['TOTDASQKM']} km2")
    if problems:
        print("Can't build:\n  " + "\n  ".join(problems))
        return None
    os.makedirs(args.out, exist_ok=True)
    out["dam"].to_csv(os.path.join(args.out, "nid_df_v2.csv"), index=False)
    out["gage"].to_csv(os.path.join(args.out, "sites_df_v2.csv"), index=False)
    ch.to_csv(os.path.join(args.out, "changes.csv"), index=False)
    summ = {"edits_file": os.path.relpath(args.edits, ROOT), "complete": not incomplete,
            "dams": len(out["dam"]), "gauges": len(out["gage"]),
            "applied": ch.action.value_counts().to_dict() if len(ch) else {},
            "not_applied_proposed": proposed.FROM_NODE.tolist(),
            "skipped_without_target": [i["IDS"] for i in incomplete],
            "snaps_over_1km": (ch.loc[ch["snap_over_cap"].astype("boolean").fillna(False).astype(bool), "IDS"].tolist()
                               if "snap_over_cap" in ch.columns else [])}
    with open(os.path.join(args.out, "build_summary.json"), "w") as f:
        json.dump(summ, f, indent=2)
    print(f"{summ['dams']} dams, {summ['gauges']} gauges; applied {summ['applied']}"
          + ("" if summ["complete"] else f"; INCOMPLETE, skipped {summ['skipped_without_target']}") + f" -> {args.out}")
    for r in ch[ch.action == "resnap_node"].itertuples():
        msg = f"  {r.IDS}: COMID {int(r.old_COMID)} -> {int(r.new_COMID)}, snap {r.old_SNAP_DIST:.0f} -> {r.new_SNAP_DIST:.0f} m"
        if r.moved_coordinates:
            msg += f", coordinates from {r.coordinates_from} ({r.coordinate_shift_m:.0f} m from v1)"
        if r.POINTTYPE == "gage" and pd.notna(getattr(r, "new_DA_err", np.nan)):
            msg += f", drainage-area error {r.old_DA_err:+.0%} -> {r.new_DA_err:+.0%}"
        print(msg + ("  (snap over 1 km)" if r.snap_over_cap else ""))
    return summ


if __name__ == "__main__":
    main()
