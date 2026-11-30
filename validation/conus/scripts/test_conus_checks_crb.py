"""
test_conus_checks_crb.py -- run conus_min_checks.analyse() on the CONUS CO region (= published CRB v1) and compare with the Phase A results
(validation/results/v3_edges_final.csv). Usage: python3 -I test_conus_checks_crb.py

Expected (validation report): 3,092 edges; 14 skip, 14 isolated-start; topology class identical edge by edge;
one-levelpath edges all within tolerance (1,379); cross-levelpath 397 of 1,699; M3 status ok equals v3 length_ok
edge by edge; both M3 references agree (CRB positions add up to LENGTHKM).
"""
import os, sys
import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import conus_min_checks as cm

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(HERE)))
# The bag's CO region is the published CRB v1 (identical to the top-level Draingage_area_CO/), so this runs the same
# code path as any CONUS region: CombinedPtsInfo.csv nodes, VAA from NHD_data_14 + NHD_data_15.
nodes = pd.read_csv(os.path.join(cm.region_dir("CO"), "CombinedPtsInfo.csv"), dtype=cm.STR)
nodes["COMID"] = pd.to_numeric(nodes.COMID).astype("int64")
vaa = cm.load_vaa("CO")
edges, term, iso = cm.load_run("CO", "v1")
net = cm.Net(vaa, nodes)
m1, E, S = cm.analyse(net, nodes, edges, term, iso)
ref = pd.read_csv(os.path.join(ROOT, "validation", "results", "v3_edges_final.csv"), dtype=cm.STR)
ref["length_ok"] = ref.length_ok.astype(str).eq("True")
M = E.merge(ref[["FROM_NODE", "TO_NODE", "topology_class", "length_ok", "ref_len_km", "n_levelpaths"]],
            on=["FROM_NODE", "TO_NODE"], suffixes=("", "_v3"))
M["ref_len_km_v3"] = pd.to_numeric(M.ref_len_km_v3)
M["n_levelpaths_v3"] = pd.to_numeric(M.n_levelpaths_v3)

res = []
def check(name, ok, detail=""):
    res.append(ok); print(f"  [{'ok' if ok else 'FAIL'}] {name}: {detail}")

m3 = S["M3"]
check("edges", len(E) == 3092 and len(M) == 3092, f"{len(E)} edges, {len(M)} matched to v3")
check("skip edges = 14", S["M2"]["skip_edges"] == 14, S["M2"]["skip_edges"])
check("isolated-start edges = 14", S["M2"]["isolated_start_edges"] == 14, S["M2"]["isolated_start_edges"])
check("topology class equal to v3e edge by edge", (M.topology_class == M.topology_class_v3).all(),
      M[M.topology_class != M.topology_class_v3][["FROM_NODE", "TO_NODE", "topology_class", "topology_class_v3"]]
      .head(5).to_dict("records"))
both = M.ref_len_km.notna() & M.ref_len_km_v3.notna()
d = (M.ref_len_km - M.ref_len_km_v3)[both].abs()
check("route length equal to v3 ref_len_km (<= 0.1 km)", (d <= 0.1).all(),
      f"{both.sum()} compared, max {d.max():.4f} km, {(d > 0.1).sum()} over 0.1 km")
okm = (M.m3_status == "ok")
check("M3 ok equals v3 length_ok edge by edge", (okm[both] == M.length_ok_v3[both]).all(),
      f"{(okm[both] != M.length_ok_v3[both]).sum()} differ")
check("one-levelpath edges: all ok (1,379)", m3["one_levelpath"]["n"] == m3["one_levelpath"]["n_ok"],
      f"{m3['one_levelpath']['n_ok']} of {m3['one_levelpath']['n']}")
check("cross-levelpath edges: 397 of 1,699 ok", (m3["cross_confluence"]["n_ok"], m3["cross_confluence"]["n"]) == (397, 1699),
      f"{m3['cross_confluence']['n_ok']} of {m3['cross_confluence']['n']}")
check("no position errors in the CRB (both references agree)", m3["all"]["n_position_error"] == 0,
      m3["all"]["n_position_error"])
print(f"\n{sum(res)} of {len(res)} checks passed")
sys.exit(0 if all(res) else 1)
