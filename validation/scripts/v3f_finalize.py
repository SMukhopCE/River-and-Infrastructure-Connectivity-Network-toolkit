"""
Task 3, final consolidation.
- Reference length = summed NHDPlusV2 LengthKM along the downstream route (len_pathsum_km),
  cross-checked against the Pathlength difference for main-path edges.
- Length agreement, error mechanism, node-to-outlet distance impact, figure, final summary.
"""
from collections import defaultdict
from common import *
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

R = pd.read_csv(os.path.join(RES, "v3_edges_final.csv"))
N = load_nodes().set_index("IDS")
def hav(lon1, lat1, lon2, lat2):
    lon1, lat1, lon2, lat2 = map(np.radians, (lon1, lat1, lon2, lat2))
    a = np.sin((lat2 - lat1) / 2) ** 2 + np.cos(lat1) * np.cos(lat2) * np.sin((lon2 - lon1) / 2) ** 2
    return 6371.0088 * 2 * np.arcsin(np.sqrt(a))
R["straight_km"] = hav(N.loc[R.FROM_NODE, "LONGITUDE"].values, N.loc[R.FROM_NODE, "LATITUDE"].values,
                       N.loc[R.TO_NODE, "LONGITUDE"].values, N.loc[R.TO_NODE, "LATITUDE"].values)
R["ref_len_km"] = R.len_pathsum_km
R["diff_km"] = R.EDGE_LENGTHKM - R.ref_len_km
R["rel_diff"] = R.diff_km / R.ref_len_km.where(R.ref_len_km > 0)
R["length_ok"] = (R.diff_km.abs() <= 0.1) | (R.rel_diff.abs() <= 0.01)
R["mechanism"] = np.select(
    [R.ref_len_km.isna(), R.length_ok, (R.extra_km > 0) & (R.missing_km > 0), R.extra_km > 0, R.missing_km > 0],
    ["no_route", "ok", "both", "over_count", "under_count"], "other")
R.to_csv(os.path.join(RES, "v3_edges_final.csv"), index=False)

ok = R[R.ref_len_km.notna()]
pl = R.len_pathsum_km - R.len_pathlength_km
S = {}
S["reference_consistency"] = {
    "n_main_path_edges_with_both": int(pl.notna().sum()),
    "pathsum_vs_pathlength_abs_km_p50_p99_max": [round(pl.abs().median(), 4), round(pl.abs().quantile(.99), 4), round(pl.abs().max(), 4)],
    "n_over_0.1km": int((pl.abs() > 0.1).sum()),
}
S["length_overall"] = {"n_compared": len(ok), "share_ok": round(ok.length_ok.mean(), 4),
                       "sum_ricon_km": round(ok.EDGE_LENGTHKM.sum(), 1), "sum_reference_km": round(ok.ref_len_km.sum(), 1)}
def blk(g):
    r = g.rel_diff.abs()
    return {"n": len(g), "share_ok": round(g.length_ok.mean(), 4),
            "median_abs_rel_err": round(r.median(), 4), "p90_abs_rel_err": round(r.quantile(.9), 3),
            "share_rel_err_gt_10pct": round((r > .1).mean(), 4), "share_rel_err_gt_50pct": round((r > .5).mean(), 4),
            "n_too_long": int((g.rel_diff > .01).sum() & 10**9) if False else int(((~g.length_ok) & (g.diff_km > 0)).sum()),
            "n_too_short": int(((~g.length_ok) & (g.diff_km < 0)).sum())}
S["length_by_ricon_branch"] = {k: blk(g) for k, g in ok.groupby("ricon_branch")}
S["length_by_n_levelpaths"] = {str(int(k)) if k < 5 else "5+": blk(g) for k, g in ok.assign(k=ok.n_levelpaths.clip(upper=5)).groupby("k")}
sd = R[R.ref_len_km.notna() & (R.straight_km > 0.5)]
S["straight_line_check_(edges_>0.5km_apart)"] = {"n": len(sd),
    "ref_sinuosity_q": (sd.ref_len_km / sd.straight_km).quantile([.5, .95, .99]).round(2).to_dict(),
    "ricon_sinuosity_q": (sd.EDGE_LENGTHKM / sd.straight_km).quantile([.5, .95, .99]).round(2).to_dict(),
    "ref_shorter_than_straight": int((sd.ref_len_km / sd.straight_km < 0.98).sum()),
    "ricon_shorter_than_straight": int((sd.EDGE_LENGTHKM / sd.straight_km < 0.98).sum()),
    "ricon_sinuosity_gt3_share": round(float((sd.EDGE_LENGTHKM / sd.straight_km > 3).mean()), 4)}
S["mechanism_counts"] = R.mechanism.value_counts().to_dict()
S["mechanism_medians_km"] = ok.groupby("mechanism")[["extra_km", "missing_km"]].median().round(2).to_dict("index")

# ---- impact on node-to-outlet distances (follow one downstream edge per node, main path first)
pref = {"adjacent_main": 0, "internal_colocated": 1, "adjacent_divergence": 2, "skip": 3, "isolated_from": 4}
R["_p"] = R.topology_class.map(pref)
nxt = R.sort_values("_p", kind="stable").drop_duplicates("FROM_NODE").set_index("FROM_NODE")   # ties: edge-list order
rows = []
for n0 in N.index:
    a, Lr, Lt, k, seen = n0, 0.0, 0.0, 0, set()
    while a in nxt.index and a not in seen:
        seen.add(a); e = nxt.loc[a]
        if pd.isna(e.ref_len_km): Lt = np.nan
        Lr += e.EDGE_LENGTHKM; Lt += e.ref_len_km; a = e.TO_NODE; k += 1
    if k > 0:
        rows.append((n0, N.at[n0, "POINTTYPE"], a, k, Lr, Lt))
O = pd.DataFrame(rows, columns=["node", "type", "outlet_node", "n_edges", "ricon_km", "reference_km"])
O["rel_err"] = O.ricon_km / O.reference_km - 1
O.to_csv(os.path.join(RES, "v3_node_to_outlet_distance.csv"), index=False)
r = O.rel_err.abs()
S["node_to_outlet_distance"] = {"n_nodes": len(O), "median_abs_rel_err": round(r.median(), 4),
    "share_within_1pct": round((r <= .01).mean(), 4), "share_within_10pct": round((r <= .1).mean(), 4),
    "share_gt_2x": round((O.rel_err > 1).mean(), 4),
    "by_type_median_abs_rel_err": O.groupby("type").rel_err.apply(lambda s: round(s.abs().median(), 4)).to_dict()}

# ---- Glen Canyon -> Hoover
gc = ["Point.820"]; hv = "Point.339"
# walk RICON edges along chosen next-edge
a, Lr, Lt, k = "Point.820", 0, 0, 0
while a != hv and a in nxt.index and k < 50:
    e = nxt.loc[a]; Lr += e.EDGE_LENGTHKM; Lt += e.ref_len_km; a = e.TO_NODE; k += 1
S["glen_canyon_to_hoover"] = {"reached": a == hv, "n_edges": k, "ricon_km": round(Lr, 2), "reference_km": round(Lt, 2)}

# ---- figure: RICON edge length vs reference, one panel per RICON length branch
BG, INK, INK2, MUTED = "#FAF9F6", "#0b0b0b", "#52514e", "#898781"
COL = {"same_comid": "#2a78d6", "same_levelpath": "#1baf7a", "diff_levelpath": "#eb6834"}
TITLE = {"same_comid": "Same reach", "same_levelpath": "Same river (levelpath)", "diff_levelpath": "Crosses a confluence"}
plt.rcParams.update({"font.family": "sans-serif", "font.size": 10})
fig, axes = plt.subplots(1, 3, figsize=(11, 4), facecolor=BG, sharex=True, sharey=True)
d = ok[(ok.ref_len_km > 0.01) & (ok.EDGE_LENGTHKM > 0.01)]
lo, hi = 0.01, 3000
for ax, br in zip(axes, ["same_comid", "same_levelpath", "diff_levelpath"]):
    g = d[d.ricon_branch == br]
    ax.set_facecolor(BG)
    ax.plot([lo, hi], [lo, hi], color=MUTED, lw=1, zorder=1)
    ax.scatter(g.ref_len_km, g.EDGE_LENGTHKM, s=10, color=COL[br], alpha=0.55, lw=0, zorder=2)
    ax.set_xscale("log"); ax.set_yscale("log"); ax.set_xlim(lo, hi); ax.set_ylim(lo, hi)
    share = ok[ok.ricon_branch == br].length_ok.mean()
    ax.set_title(f"{TITLE[br]}\n{len(ok[ok.ricon_branch == br]):,} edges, {share:.0%} within tolerance", fontsize=11, color=INK, loc="left")
    for s in ["top", "right"]: ax.spines[s].set_visible(False)
    for s in ["left", "bottom"]: ax.spines[s].set_color(MUTED)
    ax.tick_params(colors=INK2, labelsize=10)
    ax.grid(True, which="major", color="#e6e4df", lw=0.6, zorder=0)
axes[0].set_ylabel("RICON EDGE_LENGTHKM (km)", color=INK2, fontsize=10.5)
for ax in axes: ax.set_xlabel("Reference length along NHDPlusV2 route (km)", color=INK2, fontsize=10.5)
axes[0].annotate("1:1 line", xy=(300, 300), xytext=(120, 25), color=MUTED, fontsize=10)
fig.suptitle("RICON edge lengths vs. independently recomputed route lengths (CRB, 3,078 routable edges)", x=0.01, ha="left", fontsize=12, color=INK)
fig.tight_layout()
fig.savefig(os.path.join(RES, "v3_edge_length_scatter.png"), dpi=200, facecolor=BG)

S["topology"] = json.load(open(os.path.join(RES, "v3_topology_summary.json")))
S["integrity"] = json.load(open(os.path.join(RES, "v3_summary.json")))["integrity"]
dump_json(S, "v3_final_summary.json")
print(json.dumps({k: v for k, v in S.items() if k not in ("topology", "integrity")}, indent=1, default=str))
