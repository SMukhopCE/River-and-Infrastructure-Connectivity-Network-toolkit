"""
test_build_inputs.py -- tests for snap_points.py and v2_build_inputs.py (P2 in the action plan).

Made-up edit files go to a temporary folder; validation/pending_edits.csv and the v1 inputs are only read, and the
test checks at the end that they are unchanged. Run from validation/scripts/:  python3 test_build_inputs.py
"""
import hashlib, io, contextlib, tempfile, shutil, re
from common import *
import snap_points as SP
import v2_build_inputs as B
import v1c_gage_review_summary as G

PE = os.path.join(VAL, "pending_edits.csv")
TK = B.TK_IN
md5 = lambda p: hashlib.md5(open(p, "rb").read()).hexdigest()
watch = [PE, os.path.join(TK, "nid_df.csv"), os.path.join(TK, "sites_df.csv"), os.path.join(VAL, "gage_review", "gage_review.csv")]
before = {p: md5(p) for p in watch}
results = []
def check(name, ok, detail=""):
    results.append(bool(ok)); print(f"  [{'ok' if ok else 'FAIL'}] {name}" + (f": {detail}" if detail != "" else ""))
def run(argv):
    buf = io.StringIO()
    with contextlib.redirect_stdout(buf):
        r = B.main(argv)
    return r, buf.getvalue()
tmp = tempfile.mkdtemp(prefix="ricon_build_test_")
nid = pd.read_csv(os.path.join(TK, "nid_df.csv"), dtype={"IDS": str})
sites = pd.read_csv(os.path.join(TK, "sites_df.csv"), dtype={"IDS": str})
hdr = list(pd.read_csv(PE, nrows=0).columns)
def edits(rows, name):
    p = os.path.join(tmp, name)
    pd.DataFrame([{**{c: "" for c in hdr}, **r} for r in rows], columns=hdr).to_csv(p, index=False)
    return p
def out(name): return os.path.join(tmp, name)
def read(d):
    return (pd.read_csv(os.path.join(d, "nid_df_v2.csv"), dtype={"IDS": str}),
            pd.read_csv(os.path.join(d, "sites_df_v2.csv"), dtype={"IDS": str}),
            pd.read_csv(os.path.join(d, "changes.csv"), dtype={"IDS": str}))
geom = lambda s: np.array([float(v) for v in s[2:-1].split(",")])

print("Snap reimplementation (snap_points.py)")
t = SP.validate()
worst = max(t[c].abs().max() for c in ["d_snap", "d_from", "d_to", "d_geom"])
check("all 3,000 v1 nodes recomputed on their own flowline match the published values", worst < 1e-6 and t.d_hw.abs().max() < 1e-9,
      f"max {worst:.1e} m")

print("\nBuild from the current pending_edits.csv")
# since B4 and B6 every re-snap row has a NEW_COMID, so the build is complete: dropped nodes are gone, re-snapped
# nodes carry their NEW_COMID, every other row equals v1
r, txt = run(["--out", out("cur")])
pe = pd.read_csv(PE, dtype=str); pe["status"] = pe.status.fillna("")
pe = pe[pe.action.isin(["drop_node", "resnap_node"]) & ~pe.status.str.lower().str.startswith("proposed")]
exp = pe.action.value_counts().to_dict()
check("builds complete: every approved drop and re-snap applied, none skipped",
      r is not None and r["complete"] is True and r["skipped_without_target"] == [] and r["applied"] == exp, str(exp))
n2, s2, ch = read(out("cur"))
drop = set(pe[pe.action == "drop_node"].FROM_NODE)
rs = pe[pe.action == "resnap_node"].set_index("FROM_NODE").NEW_COMID.astype(int)
def same_but_edits(new, v1):
    v1 = v1[~v1.IDS.isin(drop)]
    moved = new.IDS.isin(rs.index)
    return (new.IDS.tolist() == v1.IDS.tolist()
            and new[~moved].reset_index(drop=True).equals(v1[~v1.IDS.isin(rs.index)].reset_index(drop=True))
            and (new[moved].set_index("IDS").COMID.astype(float).astype(int).sort_index() == rs[rs.index.isin(new.IDS)].sort_index()).all()), int(moved.sum())
okn, mn = same_but_edits(n2, nid); oks, ms = same_but_edits(s2, sites)
check("nid_df_v2 / sites_df_v2 = v1 minus the drops, re-snapped rows on their NEW_COMID, every other row unchanged",
      okn and oks and mn + ms == len(rs), f"{mn} dams and {ms} gauges re-snapped, {len(drop)} dropped")
# a re-snap without NEW_COMID still stops the build (made-up row; the real file no longer has one)
p_nc = edits([dict(action="resnap_node", FROM_NODE="Point.1209", status="approved", reason="test: no NEW_COMID"),
              dict(action="drop_node", FROM_NODE="Point.09196960", status="approved", reason="test: drop Highland Ditch")],
             "nocomid.csv")
r, txt = run(["--edits", p_nc, "--out", out("nc")])
check("stops: a re-snap without NEW_COMID, nearest flowlines listed", r is None and "Point.1209" in txt
      and "COMID 21746183" in txt and not os.path.exists(out("nc")))
r, txt = run(["--edits", p_nc, "--out", out("nc"), "--allow-incomplete"])
check("--allow-incomplete: builds, marked incomplete, the row listed as skipped",
      r is not None and r["complete"] is False and r["skipped_without_target"] == ["Point.1209"])

print("\nRe-snaps on made-up edits")
# every node re-snapped to its own flowline must give back its v1 values (gauges get their v1 coordinates explicitly,
# which also shows that coordinates in the edit row take precedence over the USGS location)
own = [dict(action="resnap_node", FROM_NODE=x.IDS, NEW_COMID=str(x.COMID), status="approved",
            **({"NEW_LONGITUDE": repr(x.LONGITUDE), "NEW_LATITUDE": repr(x.LATITUDE)} if x.POINTTYPE == "gage" else {}))
       for x in pd.concat([nid, sites]).itertuples()]
r, txt = run(["--edits", edits(own, "own.csv"), "--out", out("own")])
n3, s3, ch3 = read(out("own"))
num = ["LONGITUDE", "LATITUDE", "NEAREST_LINE_ID", "COMID", "ARBOLATESU", "SNAP_DIST", "DISTFROMNODE", "DISTTONODE", "DIST_FROMHWKM"]
dn = max((n3[num] - nid[num]).abs().max().max(), (s3[num] - sites[num]).abs().max().max())
dg = max(np.abs(np.stack(n3.GEOMETRY.map(geom)) - np.stack(nid.GEOMETRY.map(geom))).max(),
         np.abs(np.stack(s3.GEOMETRY.map(geom)) - np.stack(sites.GEOMETRY.map(geom))).max())
check("all 3,000 nodes re-snapped to their own flowline (gauges with their v1 coordinates given): values unchanged",
      len(ch3) == 3000 and dn < 1e-6 and dg < 1e-6, f"max {max(dn, dg):.1e}")

g = pd.read_csv(os.path.join(RES, "v1_gages.csv"), dtype={"IDS": str}).set_index("IDS")
cases = [dict(action="resnap_node", FROM_NODE="Point.09033500", NEW_COMID="1234301", status="approved",
              reason="test: GR001 Strawberry Creek to the best-match reach"),
         dict(action="resnap_node", FROM_NODE="Point.09434500", NEW_COMID=str(int(g.at["Point.09434500", "best_comid"])),
              NEW_LONGITUDE="-108.955556", NEW_LATITUDE="32.655556", status="approved",
              reason="test: GR056 Gila R at Virden, longitude 1 degree off"),
         dict(action="drop_node", FROM_NODE="Point.09196960", status="approved", reason="test: drop Highland Ditch"),
         dict(action="resnap_node", FROM_NODE="Point.1209", NEW_COMID="21746183", status="approved",
              reason="test: Clear Creek #2 to the main channel"),
         dict(action="resnap_node", FROM_NODE="Point.820", NEW_COMID="99", status="proposed (B7)", reason="test: proposed only"),
         dict(action="resnap_node", FROM_NODE="Point.09489082", NEW_COMID=str(int(sites.set_index("IDS").at["Point.09489082", "COMID"])),
              status="approved", reason="test: gauge with no USGS record")]
r, txt = run(["--edits", edits(cases, "cases.csv"), "--out", out("cases")])
n4, s4, ch4 = read(out("cases"))
c = ch4.set_index("IDS")
row = s4.set_index("IDS").loc["Point.09033500"]
line_len = SP._line_utm(1234301).length
check("GR001: COMID and NEAREST_LINE_ID move to 1234301; distances consistent with the new line",
      row.COMID == 1234301 and row.NEAREST_LINE_ID == 1234301 and abs(row.DISTFROMNODE + row.DISTTONODE - line_len) < 1e-6
      and abs(row.DIST_FROMHWKM - max(row.ARBOLATESU - row.DISTTONODE / 1000, 0)) < 1e-12)
u = pd.read_parquet(os.path.join(VAL, "00_reference", "usgs_sites_crb.parquet")).set_index("IDS")
check("GR001: no coordinates in the row, so the USGS location is used; the snap is short",
      c.at["Point.09033500", "coordinates_from"] == "USGS" and row.LONGITUDE == u.at["Point.09033500", "lon"]
      and row.LATITUDE == u.at["Point.09033500", "lat"] and row.SNAP_DIST < 100,
      f"moved {c.at['Point.09033500', 'coordinate_shift_m']:.0f} m from v1, snap {row.SNAP_DIST:.1f} m")
nu = s4.set_index("IDS").loc["Point.09489082"]; v1g = sites.set_index("IDS").loc["Point.09489082"]
check("gauge with no USGS record keeps its v1 coordinates",
      c.at["Point.09489082", "coordinates_from"] == "v1 (no USGS location)" and nu.LONGITUDE == v1g.LONGITUDE and nu.LATITUDE == v1g.LATITUDE)
check("GR001: drainage-area error against USGS improves", abs(c.at["Point.09033500", "new_DA_err"]) < abs(c.at["Point.09033500", "old_DA_err"]),
      f"{c.at['Point.09033500', 'old_DA_err']:+.0%} -> {c.at['Point.09033500', 'new_DA_err']:+.0%}")
v = s4.set_index("IDS").loc["Point.09434500"]
check("GR056: corrected coordinates are written and used for the snap", v.LONGITUDE == -108.955556 and v.LATITUDE == 32.655556
      and abs(v.SNAP_DIST - SP.snap(-108.955556, 32.655556, v.COMID)["SNAP_DIST"]) < 1e-9 and bool(c.at["Point.09434500", "moved_coordinates"])
      and c.at["Point.09434500", "coordinates_from"] == "edit row",
      f"snap {v.SNAP_DIST:.0f} m" + (" (over 1 km, reported)" if c.at["Point.09434500", "snap_over_cap"] else ""))
check("drop_node removes the gauge; proposed rows are not applied", "Point.09196960" not in set(s4.IDS) and len(s4) == 1655
      and n4.set_index("IDS").loc["Point.820"].COMID == nid.set_index("IDS").loc["Point.820"].COMID and "still 'proposed'" in txt)
d = n4.set_index("IDS").loc["Point.1209"]
check("Point.1209 to Clear Creek main channel: new COMID, short snap, DIVERGENCE 0 flowline",
      d.COMID == 21746183 and d.SNAP_DIST < 100 and int(SP._flowlines()[0].at[21746183, "DIVERGENCE"]) == 0, f"snap {d.SNAP_DIST:.1f} m")
others_n = n4[~n4.IDS.isin(["Point.1209", "Point.1036"])].reset_index(drop=True)
others_s = s4[~s4.IDS.isin(["Point.09033500", "Point.09434500", "Point.09489082"])].reset_index(drop=True)
check("every other row identical to v1", others_n.equals(nid[~nid.IDS.isin(["Point.1209", "Point.1036"])].reset_index(drop=True))
      and others_s.equals(sites[~sites.IDS.isin(["Point.09033500", "Point.09434500", "Point.09196960", "Point.09489082"])].reset_index(drop=True)))
check("columns and order as in v1", list(n4.columns) == list(nid.columns) and list(s4.columns) == list(sites.columns))

print("\nErrors are caught")
bad = [dict(action="resnap_node", FROM_NODE="Point.99999", NEW_COMID="1234301", status="approved"),
       dict(action="resnap_node", FROM_NODE="Point.5", NEW_COMID="12345", status="approved"),
       dict(action="resnap_node", FROM_NODE="Point.6", NEW_COMID="abc", status="approved"),
       dict(action="resnap_node", FROM_NODE="Point.7", NEW_COMID="3230397", status="approved"),
       dict(action="drop_node", FROM_NODE="Point.7", status="approved"),
       dict(action="resnap_node", FROM_NODE="Point.09010500", NEW_COMID="1235809", NEW_LONGITUDE="-105.85", status="approved")]
r, txt = run(["--edits", edits(bad, "bad.csv"), "--out", out("bad")])
check("unknown node, unknown COMID, non-numeric COMID, two edits for one node, only one coordinate: refused, nothing written",
      r is None and all(x in txt for x in ["Point.99999: not a v1 node", "12345 is not a basin flowline", "'abc' is not a number",
                                           "more than one node edit for ['Point.7']", "give both NEW_LONGITUDE and NEW_LATITUDE"])
      and not os.path.exists(out("bad")))

print("\nFrom the gauge review to the inputs")
gs = pd.read_csv(os.path.join(VAL, "gage_review", "gage_review.csv"), dtype={"IDS": str})
gs["decision_keep_resnap_drop"] = "keep"; gs["resnap_to"] = ""; gs["note"] = ""
gs.loc[0, "decision_keep_resnap_drop"] = "re-snap"; gs.loc[0, "resnap_to"] = "green"          # GR001
gs.loc[2, "decision_keep_resnap_drop"] = "drop"; gs.loc[2, "note"] = "test"
gp = os.path.join(tmp, "gage.csv"); gs.to_csv(gp, index=False)
buf = io.StringIO()
with contextlib.redirect_stdout(buf):
    G.main(["--sheet", gp, "--out", out("g")])
ge = pd.read_csv(os.path.join(out("g"), "v1_gage_review_edits.csv"), dtype=str)
check("proposed gauge re-snap carries the USGS coordinates", float(ge[ge.action == "resnap_node"].NEW_LONGITUDE.iloc[0]) == u.at[gs.IDS[0], "lon"]
      and float(ge[ge.action == "resnap_node"].NEW_LATITUDE.iloc[0]) == u.at[gs.IDS[0], "lat"])
ge["status"] = "approved"
r, txt = run(["--edits", (ge.to_csv(os.path.join(tmp, "g_edits.csv"), index=False), os.path.join(tmp, "g_edits.csv"))[1],
              "--out", out("g_build")])
n5, s5, ch5 = read(out("g_build"))
check("gauge-review edits (after approval) build directly: GR001 re-snapped to the best match, GR003 dropped",
      r is not None and s5.set_index("IDS").loc[gs.IDS[0]].COMID == int(float(gs.best_comid[0])) and gs.IDS[2] not in set(s5.IDS),
      r["applied"] if r else txt[-200:])

after = {p: md5(p) for p in watch}
check("pending_edits.csv, the v1 inputs and the gauge sheet unchanged", before == after)
shutil.rmtree(tmp)
print(f"\n{sum(results)} of {len(results)} checks passed")
