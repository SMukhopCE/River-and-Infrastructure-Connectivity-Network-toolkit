"""
Task 5: Dendritic Connectivity Index (Cote et al. 2009) on the CRB NHDPlusV2 network,
with RICON dams as barriers.

Network  : all 187,007 CRB flowlines (StreamRiver, ArtificialPath, Connector, CanalDitch,
           Pipeline), connected through DnHydroseq and DnMinorHyd (divergences).
Barriers : the 1,344 RICON dams, placed at their snapped position on the reach
           (reach split by DISTFROMNODE / (DISTFROMNODE + DISTTONODE)). Gages are ignored.
Segments : maximal pieces of network not separated by a dam (union-find).
c_ij     : (p_u * p_d) ** k, k = fewest barriers on any segment path between i and j
           (Cote et al. 2009, eq. for DCI_P/DCI_D: c = prod_m p_m^u p_m^d). Here the same
           per-direction passability p = p_u = p_d is used for every dam, so c = p ** (2k).
           This matches riverconn (dir_fragmentation_type = "symmetric"). p = 0 is the binary DCI.
DCI_p    = 100 * sum_i sum_j c_ij * l_i * l_j / L^2
DCI_d    = 100 * sum_i c_i,outlet * l_i / L
Per terminal basin (TerminalPa). Basins without dams have DCI = 100 and are not listed.
"""
from collections import defaultdict, deque
import sys
from common import *

fl = load_flowlines()
N = load_nodes()
hs2c = dict(zip(fl.HYDROSEQ, fl.COMID))
DN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNHYDROSEQ)}
DNMIN = {c: hs2c.get(h, 0) for c, h in zip(fl.COMID, fl.DNMINORHYD)}
LEN = dict(zip(fl.COMID, fl.LENGTHKM))
TP = dict(zip(fl.COMID, fl.TERMINALPA))
TERMFL = set(fl.COMID[fl.TERMINALFL == 1])
TDA = dict(zip(fl.COMID, fl.TOTDASQKM))
DAMS_ALL = N[N.POINTTYPE == "dam"].copy()
DAMS_ALL["frac"] = (DAMS_ALL.DISTFROMNODE / (DAMS_ALL.DISTFROMNODE + DAMS_ALL.DISTTONODE)).clip(0, 1)
DAMS_ALL = DAMS_ALL.merge(fl[["COMID", "TOTDASQKM"]], on="COMID")


def build_segments(dams):
    """return piece->segment map, segment lengths, segment terminal, barrier list."""
    on = defaultdict(list)
    for r in dams.sort_values("DIST_FROMHWKM", kind="stable").itertuples():   # ties keep row order
        on[r.COMID].append((r.frac, r.IDS))
    parent = {}
    def find(x):
        while parent[x] != x:
            parent[x] = parent[parent[x]]; x = parent[x]
        return x
    def union(a, b):
        ra, rb = find(a), find(b)
        if ra != rb: parent[ra] = rb
    plen = {}
    for c in fl.COMID:
        ds = on.get(c, [])
        fr = [0.0] + [f for f, _ in ds] + [1.0]
        for k in range(len(ds) + 1):
            parent[(c, k)] = (c, k)
            plen[(c, k)] = LEN[c] * max(fr[k + 1] - fr[k], 0.0)
    last = {c: len(on.get(c, [])) for c in fl.COMID}
    for c in fl.COMID:
        for d in (DN[c], DNMIN[c]):
            if d:
                union((c, last[c]), (d, 0))
    seg_len = defaultdict(float)
    for p, L in plen.items():
        seg_len[find(p)] += L
    barriers = []   # (upstream_seg, downstream_seg, dam_id)
    for c, ds in on.items():
        for k, (_, dam) in enumerate(ds):
            barriers.append((find((c, k)), find((c, k + 1)), dam))
    # basins = connected components of segments joined through barriers
    # (divergences can join TerminalPa networks, so components are used instead of TerminalPa)
    comp = {s: s for s in seg_len}
    def cf(x):
        while comp[x] != x:
            comp[x] = comp[comp[x]]; x = comp[x]
        return x
    for u, d, _ in barriers:
        ru, rd = cf(u), cf(d)
        if ru != rd: comp[ru] = rd
    # outlet of each component = terminal flowline with the largest drainage area
    best = {}
    for c in TERMFL:
        s = find((c, last[c])); k = cf(s)
        if k not in best or TDA[c] > TDA[best[k]]:
            best[k] = c
    outlet, seg_tp = {}, {}
    for k, c in best.items():
        outlet[TP[c]] = find((c, last[c]))
    for s in seg_len:
        k = cf(s)
        seg_tp[s] = TP[best[k]] if k in best else ("no_terminal_" + str(k))
    return seg_len, seg_tp, barriers, outlet


def dci(seg_len, segs, barriers, outlet_seg, p):
    """p = per-direction passability (p_u = p_d = p); each barrier crossing contributes p_u * p_d."""
    pc = p * p
    L = sum(seg_len[s] for s in segs)
    idx = {s: i for i, s in enumerate(segs)}
    adj = defaultdict(set)
    for u, d, _ in barriers:
        if u in idx and d in idx and u != d:
            adj[u].add(d); adj[d].add(u)
    w = np.array([seg_len[s] / L for s in segs])
    if p == 0:
        dcip = float((w ** 2).sum()) * 100
        dcid = float(w[idx[outlet_seg]]) * 100 if outlet_seg in idx else np.nan
        return dcip, dcid, L
    tot = 0.0; dcid = np.nan
    for s in segs:
        dist = {s: 0}; q = deque([s])
        while q:
            x = q.popleft()
            for y in adj[x]:
                if y not in dist:
                    dist[y] = dist[x] + 1; q.append(y)
        tot += w[idx[s]] * sum(w[idx[t]] * pc ** k for t, k in dist.items())
        if s == outlet_seg:
            dcid = sum(w[idx[t]] * pc ** k for t, k in dist.items()) * 100
    return tot * 100, dcid, L


def run(dams, ps=(0.0,), label="base"):
    seg_len, seg_tp, barriers, outlet = build_segments(dams)
    by_tp = defaultdict(list)
    for s, t in seg_tp.items(): by_tp[t].append(s)
    rows = []
    seg_of_dam = {dam: u for u, d, dam in barriers}
    dam_tp = pd.Series([seg_tp[seg_of_dam[i]] for i in dams.IDS]).value_counts()
    for t, nd in dam_tp.items():
        segs = by_tp[t]
        for p in ps:
            a, b, L = dci(seg_len, segs, barriers, outlet.get(t), p)
            rows.append(dict(run=label, TERMINALPA=t, n_dams=int(nd), n_segments=len(segs), network_km=round(L, 3),
                             passability=p, DCI_p=a, DCI_d=b))
    return pd.DataFrame(rows), (seg_len, seg_tp, barriers, outlet)


if __name__ == "__main__":
    base, (seg_len, seg_tp, barriers, outlet) = run(DAMS_ALL, ps=(0.0, 0.1, 0.5), label="base")
    MAIN = 720000024
    base.to_csv(os.path.join(RES, "v5_dci_by_basin.csv"), index=False)
    # consistency checks
    chk = {"total_network_km": round(fl.LENGTHKM.sum(), 1),
           "sum_segment_km": round(sum(seg_len.values()), 1),
           "n_segments_total": len(seg_len), "n_barriers": len(barriers),
           "barriers_not_separating (same segment both sides, e.g. braids)": sum(u == d for u, d, _ in barriers),
           "basins_with_dams": int(base.TERMINALPA.nunique()),
           "basins_with_dams_missing_outlet": base[base.DCI_d.isna()].TERMINALPA.unique().tolist()}
    # leave-one-out on the 10 dams with the largest drainage area (storage comes in Phase B)
    top = DAMS_ALL.drop_duplicates("IDS").sort_values("TOTDASQKM", ascending=False).head(10)
    loo = []
    for r in top.itertuples():
        df, _ = run(DAMS_ALL[DAMS_ALL.IDS != r.IDS], ps=(0.0, 0.5), label=f"without {r.IDS}")
        df = df[df.TERMINALPA == MAIN]
        for q in df.itertuples():
            b0 = base[(base.TERMINALPA == MAIN) & (base.passability == q.passability)].iloc[0]
            loo.append(dict(removed_dam=r.IDS, name=r.NAME, drainage_km2=round(r.TOTDASQKM), passability=q.passability,
                            DCI_p=q.DCI_p, DCI_d=q.DCI_d, dDCI_p=q.DCI_p - b0.DCI_p, dDCI_d=q.DCI_d - b0.DCI_d))
    LOO = pd.DataFrame(loo)
    LOO.to_csv(os.path.join(RES, "v5_sensitivity_leave_one_out.csv"), index=False)
    m = base[base.TERMINALPA == MAIN]
    S = {"checks": chk, "main_basin_720000024": m.round(4).to_dict("records"),
         "other_basins_with_dams_DCI_p_binary_quantiles": base[(base.TERMINALPA != MAIN) & (base.passability == 0)].DCI_p.quantile([0, .25, .5, .75, 1]).round(2).to_dict(),
         "leave_one_out_top": LOO.round(3).to_dict("records")}
    dump_json(S, "v5_summary.json")
    print(json.dumps(S, indent=1, default=str)[:5000])
