"""
conus_min_checks.py -- minimum checks M1 to M4 for one CONUS RICON region (one run per region).

  M1  node accounting: every input node is on an edge, in the terminal list or in the isolated list.
  M2  topology: no cycles, self-loops, duplicate edges, skip edges or isolated-start edges.
  M3  edge length vs an independent route length from NHDPlusV2 (ref_len_km):
        each point sits at fraction f = DISTTONODE / (DISTFROMNODE + DISTTONODE) of its flowline above the
        flowline's downstream end, so its distance to the terminal is PATHLENGTH + f * LENGTHKM.
        main-path route:  pos(from) - pos(to); where PATHLENGTH and the summed LENGTHKM of the same route differ by
                          more than the tolerance (a PATHLENGTH step in NHDPlusV2), the summed length is used and
                          the edge is flagged pathlength_break
        same flowline:    (f_from - f_to) * LENGTHKM
        divergence route: f_from * LENGTHKM_from + summed LENGTHKM between + (1 - f_to) * LENGTHKM_to
        side route:       as a divergence route, along the pair's own side route when the TO node is the first
                          node reached through a minor branch (v3_edges.expected_downstream(); CRB decision L1/L3)
      A second reference, ref_input_km, uses DISTTONODE / DISTFROMNODE exactly as given (what a correct toolkit
      computes from these inputs). Status: ok; code_error (outside tolerance of ref_input_km, e.g. the
      cross-confluence over-count); position_error (matches ref_input_km but not ref_len_km: the input positions
      do not add up to LENGTHKM). In the CRB inputs the two references agree (positions add up within 0.08 km).
      Tolerance as in the CRB validation: |diff| <= 0.1 km or <= 1%.
  M4  changes from a baseline run (normally v1): edges kept, dropped, added; lengths fixed or broken;
      node status changes.

Definitions follow the CRB scripts (validation/scripts/v3_edges.py, v3e_adjacency.py): nodes are grouped by
(COMID, DIST_FROMHWKM to 1 mm), a skip edge passes another node group on its route, an isolated-start edge
starts on a flowline with DNHYDROSEQ = 0 and ends on another flowline.

Usage (from anywhere; run with python3 -I):
  python3 -I conus_min_checks.py RG                       # v1 as published on HydroShare
  python3 -I conus_min_checks.py RG --run $RICON_DATA/validation/conus/runs/RG   # a v2 run folder; M4 compares it with v1
Options: --label NAME (output subfolder), --baseline DIR|v1, --nodes CSV.
Outputs: $RICON_DATA/validation/conus/results/<region>/<label>/ (m1_nodes.csv, m23_edges.csv, m4_*.csv, summary.json).
The NHDPlusV2 VAA table is exported once per region from the .RData (export_vaa.R) into $RICON_DATA/validation/conus/work/vaa/.
"""
import argparse, json, os, subprocess, sys
from collections import defaultdict, deque

import numpy as np
import pandas as pd

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__)))), "scripts"))
from common import VAL                       # $RICON_DATA/validation (see validation/README.md)
CONUS = os.path.join(VAL, "conus")          # data: 00_hydroshare/, work/, results/, runs/
BAG = os.path.join(CONUS, "00_hydroshare", "d31bf19dbd5042b5960e374e9c9b2e94", "data", "contents")
NHD = os.path.join(BAG, "processed_NHDPlusv2_data")
WORK = os.path.join(CONUS, "work")
RESULTS = os.path.join(CONUS, "results")

# region folder (under data/contents/Draingage_area_*) -> NHDPlusV2 VPUs (processed_NHDPlusv2_data/NHD_data_<VPU>.RData)
REGIONS = {
    "NE": ["01"], "MA": ["02"], "GL": ["04"], "SR": ["09"], "TX": ["12"], "RG": ["13"], "CO": ["14", "15"],
    "GB": ["16"], "PN": ["17"], "CA": ["18"],
    "MS/VPU_05": ["05"], "MS/VPU_06": ["06"], "MS/VPU_07": ["07"], "MS/VPU_08": ["08"],
    "MS/VPU_10L": ["10L"], "MS/VPU_10U": ["10U"], "MS/VPU_11": ["11"], "MS/full_10": ["10U", "10L"],
    "SA/VPU_03N": ["03N"], "SA/VPU_03S": ["03S"], "SA/VPU_03W": ["03W"], "SA/full": ["03N", "03S", "03W"],
}
TOL_KM, TOL_REL = 0.1, 0.01
STR = {"IDS": str, "FROM_NODE": str, "TO_NODE": str, "NODENAME": str}


# ---------------------------------------------------------------------------------------------- loading
def region_dir(region):
    return os.path.join(BAG, "Draingage_area_" + region)


def rcsv(path, **kw):
    """read a CSV; some v1 region files carry Latin-1 names (e.g. NE), so fall back to latin-1."""
    try:
        return pd.read_csv(path, **kw)
    except UnicodeDecodeError:
        return pd.read_csv(path, encoding="latin-1", **kw)


def load_vaa(region):
    os.makedirs(os.path.join(WORK, "vaa"), exist_ok=True)
    out = os.path.join(WORK, "vaa", region.replace("/", "_") + ".csv")
    if not os.path.exists(out):
        files = [os.path.join(NHD, f"NHD_data_{v}.RData") for v in REGIONS[region]]
        subprocess.run(["Rscript", os.path.join(HERE, "export_vaa.R"), out] + files, check=True)
    return pd.read_csv(out)


def read_ids(path):
    if path is None or not os.path.exists(path):
        return None
    d = rcsv(path, dtype=STR)
    return set(d.IDS) if len(d) else set()


def load_run(region, run):
    """edges, terminal ids, isolated ids (None = no list) for 'v1' or a v2 run folder."""
    if run == "v1":
        rd = region_dir(region)
        return (rcsv(os.path.join(rd, "EdgeList.csv"), dtype=STR),
                read_ids(os.path.join(rd, "terminal_nodes.csv")), None)
    return (rcsv(os.path.join(run, "EdgeList_v2.csv"), dtype=STR),
            read_ids(os.path.join(run, "terminal_nodes_v2.csv")),
            read_ids(os.path.join(run, "isolated_nodes_v2.csv")))


# ---------------------------------------------------------------------------------------------- network model
class Net:
    def __init__(self, vaa, nodes):
        self.vaa = vaa
        hs2c = dict(zip(vaa.HYDROSEQ, vaa.COMID))
        self.DN = {c: hs2c.get(h, 0) for c, h in zip(vaa.COMID, vaa.DNHYDROSEQ)}
        self.DNMIN = {c: hs2c.get(h, 0) for c, h in zip(vaa.COMID, vaa.DNMINORHYD)}
        self.RAW_DNHS = dict(zip(vaa.COMID, vaa.DNHYDROSEQ))
        self.LEN = dict(zip(vaa.COMID, vaa.LENGTHKM))
        self.PL = dict(zip(vaa.COMID, vaa.PATHLENGTH))
        self.LP = dict(zip(vaa.COMID, vaa.LEVELPATHI))
        self.N = nodes.set_index("IDS")
        tot = self.N.DISTFROMNODE + self.N.DISTTONODE
        self.N["f_to"] = (self.N.DISTTONODE / tot.where(tot > 0)).fillna(0.5)   # no position: mid-flowline
        self.N["grp"] = [f"{c}_{round(d, 6)}" for c, d in zip(self.N.COMID, self.N.DIST_FROMHWKM)]
        self.G = self.N.grp.to_dict()
        self.members = {g: list(ix) for g, ix in self.N.groupby("grp").groups.items()}
        self.gpos = self.N.groupby("grp").agg(COMID=("COMID", "first"), D=("DIST_FROMHWKM", "first"))
        self.on_c = defaultdict(list)
        for g, r in self.gpos.sort_values("D", kind="stable").iterrows():
            self.on_c[r.COMID].append(g)

    # ---- expected side-channel targets (same rule as v3_edges.expected_downstream(); first split kept)
    def _nodes_on(self, c):
        if not hasattr(self, "_onc"):
            self._onc = defaultdict(list)
            for i, r in self.N.sort_values("DIST_FROMHWKM", kind="stable").iterrows():
                self._onc[r.COMID].append(i)
        return self._onc.get(c, [])

    def _walk_main(self, c, maxsteps=100000):
        k = 0; c = self.DN.get(c, 0)
        while c and k < maxsteps:
            yield c
            c = self.DN.get(c, 0); k += 1

    def side_routes(self, nid):
        """{target: side route (COMIDs)} for node nid: the first node reached through each minor branch that leaves
        the main path before the main target, when it is not the main target."""
        if not hasattr(self, "_side"):
            self._side = {}
        if nid in self._side:
            return self._side[nid]
        c = int(self.N.at[nid, "COMID"])
        lst = self._nodes_on(c); i = lst.index(nid)
        main, path = None, [c]
        if i + 1 < len(lst):
            main = lst[i + 1]
        else:
            for d in self._walk_main(c):
                path.append(d)
                f = self._nodes_on(d)
                if f:
                    main = f[0]; break
        minors = {}
        for k, pc in enumerate(path[:-1] if main is not None else path):
            m = self.DNMIN.get(pc, 0)
            if not m:
                continue
            side = [m]; f = self._nodes_on(m)
            f = f[0] if f else None
            if f is None:
                for d in self._walk_main(m):
                    side.append(d)
                    g = self._nodes_on(d)
                    if g:
                        f = g[0]; break
            if f is not None and f != main and f not in minors:
                minors[f] = path[:k + 1] + side
        self._side[nid] = minors
        return minors

    def route(self, fc, tc, allow_minor):
        """COMIDs from fc to tc inclusive (BFS over DN, plus DNMINOR if allowed), or None."""
        if fc == tc:
            return [fc]
        prev = {fc: None}; q = deque([fc])
        while q:
            c = q.popleft()
            for d in ((self.DN.get(c, 0), self.DNMIN.get(c, 0)) if allow_minor else (self.DN.get(c, 0),)):
                if d and d not in prev:
                    prev[d] = c
                    if d == tc:
                        out = [d]
                        while prev[out[-1]] is not None:
                            out.append(prev[out[-1]])
                        return out[::-1]
                    q.append(d)
        return None

    def groups_between(self, ga, gb, allow_minor=True):
        """[] if a downstream route reaches gb without passing another node group; else the groups passed on the
        main-first route; None if there is no route. Same logic as v3e_adjacency.groups_between()."""
        ca, cb = self.gpos.at[ga, "COMID"], self.gpos.at[gb, "COMID"]
        da, db = self.gpos.at[ga, "D"], self.gpos.at[gb, "D"]
        on_c, gp = self.on_c, self.gpos
        if ca == cb:
            if db < da:
                return None
            return [g for g in on_c[ca] if da < gp.at[g, "D"] < db]
        if not [g for g in on_c[ca] if gp.at[g, "D"] > da]:
            q = deque([ca]); seen = {ca}
            while q:
                c = q.popleft()
                for d in ((self.DN.get(c, 0), self.DNMIN.get(c, 0)) if allow_minor else (self.DN.get(c, 0),)):
                    if not d or d in seen:
                        continue
                    seen.add(d)
                    if d == cb:
                        if not [g for g in on_c[cb] if gp.at[g, "D"] < db]:
                            return []
                        continue
                    if on_c.get(d):
                        continue
                    q.append(d)
        if not allow_minor:
            return None
        p = self.route(ca, cb, False) or self.route(ca, cb, True)
        if p is None:
            return None
        out = []
        for c in p:
            for g in on_c.get(c, []):
                if g in (ga, gb):
                    continue
                d = gp.at[g, "D"]
                if (c == ca and d <= da) or (c == cb and d >= db):
                    continue
                out.append(g)
        return out


# ---------------------------------------------------------------------------------------------- per-run analysis
def analyse(net, nodes, edges, terminal, isolated):
    N = net.N
    ids = set(nodes.IDS)
    # ---------------- M1
    fr, to = set(edges.FROM_NODE), set(edges.TO_NODE)
    term = terminal or set()
    iso = isolated or set()
    m1 = pd.DataFrame({"IDS": nodes.IDS, "POINTTYPE": nodes.POINTTYPE, "COMID": nodes.COMID})
    m1["has_out"] = m1.IDS.isin(fr)
    m1["has_in"] = m1.IDS.isin(to)
    m1["in_terminal_list"] = m1.IDS.isin(term)
    m1["in_isolated_list"] = m1.IDS.isin(iso)
    m1["status"] = np.select(
        [m1.has_out | m1.has_in, m1.in_terminal_list, m1.in_isolated_list],
        ["on_edge", "terminal_only", "isolated"], "unaccounted")
    m1["end_node_not_listed"] = m1.has_in & ~m1.has_out & ~m1.in_terminal_list
    m1["dnhydroseq_0"] = [net.RAW_DNHS.get(c, np.nan) == 0 for c in m1.COMID]
    s1 = {
        "n_input_nodes": len(nodes), "duplicate_input_ids": int(nodes.IDS.duplicated().sum()),
        "status": m1.status.value_counts().to_dict(),
        "unaccounted": sorted(m1.loc[m1.status == "unaccounted", "IDS"]),
        "edge_endpoints_not_in_inputs": sorted((fr | to) - ids),
        "terminal_list_not_in_inputs": sorted(term - ids),
        "isolated_list_not_in_inputs": sorted(iso - ids),
        "isolated_list_with_edges": sorted(iso & (fr | to)),
        "n_terminal_list": len(term), "n_isolated_list": None if isolated is None else len(iso),
        "end_nodes_not_in_terminal_list": sorted(m1.loc[m1.end_node_not_listed, "IDS"]),
        "terminal_list_with_outgoing_edge": sorted(term & fr),
        "unaccounted_on_dnhydroseq0_flowline": int((m1.status.eq("unaccounted") & m1.dnhydroseq_0).sum()),
    }
    # ---------------- M2 + M3 per edge
    known = edges.FROM_NODE.isin(ids) & edges.TO_NODE.isin(ids)
    E = edges.copy()
    E["EDGE_LENGTHKM"] = pd.to_numeric(E.EDGE_LENGTHKM, errors="coerce")
    E["dup"] = E.duplicated(["FROM_NODE", "TO_NODE"], keep=False)
    E["self_loop"] = E.FROM_NODE == E.TO_NODE
    rows = []
    for e, ok in zip(E.itertuples(index=False), known):
        a, b = e.FROM_NODE, e.TO_NODE
        r = dict(topology_class=None, n_groups_bypassed=np.nan, bypassed_nodes="", route_kind=None,
                 n_flowlines=np.nan, n_levelpaths=np.nan, ref_len_km=np.nan, ref_input_km=np.nan,
                 ref_pathsum_km=np.nan, comid_match=np.nan, pathlength_break=False,
                 ref_pathlength_km=np.nan)
        if not ok:
            r.update(topology_class="endpoint_not_in_inputs", route_kind="none")
            rows.append(r); continue
        fc, tc = int(N.at[a, "COMID"]), int(N.at[b, "COMID"])
        r["comid_match"] = (str(fc) == str(e.FROM_COMID)) and (str(tc) == str(e.TO_COMID))
        if fc not in net.LEN or tc not in net.LEN:
            r.update(topology_class="comid_not_in_vaa", route_kind="none")
            rows.append(r); continue
        dta, dtb = N.at[a, "DISTTONODE"] / 1000, N.at[b, "DISTTONODE"] / 1000
        dfb = N.at[b, "DISTFROMNODE"] / 1000
        fa, fb = N.at[a, "f_to"], N.at[b, "f_to"]
        La, Lb = net.LEN[fc], net.LEN[tc]
        ga, gb = net.G[a], net.G[b]
        # topology (M2)
        if a == b:
            cls = "self_loop"
        elif ga == gb:
            cls = "internal_colocated"
        elif net.RAW_DNHS.get(fc) == 0 and fc != tc:
            cls = "isolated_from"
        else:
            btw = net.groups_between(ga, gb)
            if btw is None:
                cls = "unreachable"
            elif len(btw) == 0:
                bm = net.groups_between(ga, gb, allow_minor=False)
                cls = "adjacent_main" if bm is not None and len(bm) == 0 else "adjacent_divergence"
            else:
                cls = "skip"
                r["n_groups_bypassed"] = len(btw)
                r["bypassed_nodes"] = ";".join(sum((net.members[g] for g in btw), []))
        r["topology_class"] = cls
        # route and reference lengths (M3)
        if fc == tc:
            ref, inp = (fa - fb) * La, dta - dtb
            ok_dir = inp >= -1e-9
            r.update(route_kind="same_flowline" if ok_dir else "reversed_same_flowline", n_flowlines=1,
                     n_levelpaths=1, ref_len_km=ref if ok_dir else np.nan, ref_input_km=inp if ok_dir else np.nan,
                     ref_pathsum_km=ref)
        else:
            # an expected side-channel pair is measured along its own side route (CRB decision L1/L3, Oct 7)
            p = net.side_routes(a).get(b)
            kind = "side_route"
            if p is None:
                p = net.route(fc, tc, False); kind = "main_path"
            if p is None:
                p = net.route(fc, tc, True); kind = "divergence"
            if p is None:
                r["route_kind"] = "reversed" if net.route(tc, fc, True) is not None else "no_route"
            else:
                mid = sum(net.LEN[c] for c in p[1:-1])
                psum = fa * La + mid + (1 - fb) * Lb
                pl = (net.PL[fc] + fa * La) - (net.PL[tc] + fb * Lb)
                brk = kind == "main_path" and abs(pl - psum) > TOL_KM
                r.update(route_kind=kind, n_flowlines=len(p), n_levelpaths=len({net.LP[c] for c in p}),
                         ref_len_km=pl if kind == "main_path" and not brk else psum, ref_pathsum_km=psum,
                         ref_input_km=dta + mid + dfb, pathlength_break=brk,
                         ref_pathlength_km=pl if kind == "main_path" else np.nan)
        rows.append(r)
    E = pd.concat([E.reset_index(drop=True), pd.DataFrame(rows)], axis=1)
    E["diff_km"] = E.EDGE_LENGTHKM - E.ref_len_km
    E["rel_diff"] = E.diff_km / E.ref_len_km.where(E.ref_len_km > 0)
    has = E.ref_len_km.notna() & E.EDGE_LENGTHKM.notna()
    within = lambda d, ref: (d.abs() <= TOL_KM) | ((d / ref.where(ref > 0)).abs() <= TOL_REL)
    E["length_ok"] = np.where(has, within(E.diff_km, E.ref_len_km), np.nan)
    E["diff_input_km"] = E.EDGE_LENGTHKM - E.ref_input_km
    E["code_ok"] = np.where(has, within(E.diff_input_km, E.ref_input_km), np.nan)
    E["cross_confluence"] = E.n_levelpaths > 1
    E["m3_status"] = np.select(
        [E.EDGE_LENGTHKM.isna(), E.ref_len_km.isna(), E.length_ok == 1, E.code_ok == 0],
        ["no_length", "no_reference_route", "ok", "code_error"], "position_error")
    E["m3_direction"] = np.where(E.m3_status.isin(["code_error", "position_error"]),
                                 np.where(E.diff_km > 0, "too_long", "too_short"), "")

    # cycles (Kahn on the edge graph restricted to known nodes)
    adj = defaultdict(list); indeg = {n: 0 for n in ids}
    for a, b in zip(E.FROM_NODE[known], E.TO_NODE[known]):
        adj[a].append(b); indeg[b] += 1
    q = deque([n for n, d in indeg.items() if d == 0]); seen = set()
    while q:
        n = q.popleft(); seen.add(n)
        for m in adj[n]:
            indeg[m] -= 1
            if indeg[m] == 0:
                q.append(m)
    in_cycles = sorted(ids - seen)
    tc_ = E.topology_class.value_counts().to_dict()
    s2 = {
        "n_edges": len(E), "topology_class": tc_,
        "nodes_on_cycles": in_cycles,
        "self_loops": int(E.self_loop.sum()),
        "duplicate_edges": int(E.duplicated(["FROM_NODE", "TO_NODE"]).sum()),
        "skip_edges": int(tc_.get("skip", 0)),
        "isolated_start_edges": int(tc_.get("isolated_from", 0)),
        "unreachable_edges": int(tc_.get("unreachable", 0)),
        "edges_with_endpoint_not_in_inputs": int((~known).sum()),
        "edges_comid_not_in_vaa": int(tc_.get("comid_not_in_vaa", 0)),
        "edge_comids_match_node_comids": bool(E.comid_match.dropna().astype(bool).all()),
    }
    if "EDGE_TYPE" in E:
        s2["edge_type"] = E.EDGE_TYPE.value_counts().to_dict()

    def blk(g):
        rr = g.rel_diff.abs()
        st = g.m3_status
        return {"n": int(len(g)), "n_ok": int((st == "ok").sum()),
                "share_ok": round(float((st == "ok").mean()), 4) if len(g) else None,
                "n_code_error": int((st == "code_error").sum()),
                "n_position_error": int((st == "position_error").sum()),
                "n_too_long": int((g.m3_direction == "too_long").sum()),
                "n_too_short": int((g.m3_direction == "too_short").sum()),
                "median_abs_rel_err": round(float(rr.median()), 4) if rr.notna().any() else None,
                "sum_edge_km": round(float(g.EDGE_LENGTHKM.sum()), 1),
                "sum_ref_km": round(float(g.ref_len_km.sum()), 1)}
    cmp_ = E[E.ref_len_km.notna() & E.EDGE_LENGTHKM.notna()]
    pl_vs_sum = (E.ref_pathsum_km - E.ref_pathlength_km)[E.route_kind == "main_path"]
    s3 = {
        "tolerance": f"|diff| <= {TOL_KM} km or <= {TOL_REL:.0%}",
        "status": E.m3_status.value_counts().to_dict(),
        "route_kind": E.route_kind.value_counts().to_dict(),
        "all": blk(cmp_),
        "one_levelpath": blk(cmp_[~cmp_.cross_confluence]),
        "cross_confluence": blk(cmp_[cmp_.cross_confluence]),
        "by_route_kind": {k: blk(g) for k, g in cmp_.groupby("route_kind")},
        "reference_check_pathsum_minus_pathlength_km_max_abs": round(float(pl_vs_sum.abs().max()), 4)
            if pl_vs_sum.notna().any() else None,
        "n_main_path_pathlength_breaks_(summed_LENGTHKM_used)": int(E.pathlength_break.fillna(False).astype(bool).sum()),
        "n_negative_lengths": int((E.EDGE_LENGTHKM < 0).sum()),
    }
    # input position sanity: DISTFROMNODE + DISTTONODE should equal LENGTHKM of the node's flowline
    pos = (nodes.DISTFROMNODE + nodes.DISTTONODE) / 1000 - nodes.COMID.map(net.LEN)
    cov = ((nodes.DISTFROMNODE + nodes.DISTTONODE) / 1000 / nodes.COMID.map(net.LEN))
    s1["node_position_check"] = {
        "n_comid_in_vaa": int(pos.notna().sum()),
        "n_off_by_more_than_0.1km": int((pos.abs() > 0.1).sum()),
        "max_abs_dfn_plus_dtn_minus_lengthkm": round(float(pos.abs().max()), 4),
        "coverage_(dfn+dtn)/lengthkm_q05_q50_q95": cov.quantile([.05, .5, .95]).round(3).tolist(),
        "n_dfn_plus_dtn_zero": int(((nodes.DISTFROMNODE + nodes.DISTTONODE) <= 0).sum())}
    return m1, E, {"M1": s1, "M2": s2, "M3": s3}


def compare(base_E, base_m1, new_E, new_m1):
    """M4: v2 (new) against baseline (v1)."""
    k = ["FROM_NODE", "TO_NODE"]
    b = base_E.drop_duplicates(k).set_index(k)
    n = new_E.drop_duplicates(k).set_index(k)
    kept = b.index.intersection(n.index)
    dropped = b.index.difference(n.index)
    added = n.index.difference(b.index)
    K = pd.DataFrame({"len_v1": b.loc[kept, "EDGE_LENGTHKM"], "len_v2": n.loc[kept, "EDGE_LENGTHKM"],
                      "ref_len_km": n.loc[kept, "ref_len_km"], "m3_v1": b.loc[kept, "m3_status"],
                      "m3_v2": n.loc[kept, "m3_status"], "topology_v1": b.loc[kept, "topology_class"],
                      "cross_confluence": n.loc[kept, "cross_confluence"]})
    K["changed"] = (K.len_v1 - K.len_v2).abs() > 1e-6
    K["change"] = np.select(
        [~K.changed & K.m3_v1.eq("ok"), ~K.changed,
         K.changed & K.m3_v1.ne("ok") & K.m3_v2.eq("ok"), K.changed & K.m3_v1.eq("ok") & K.m3_v2.eq("ok"),
         K.changed & K.m3_v1.eq("ok") & K.m3_v2.ne("ok")],
        ["unchanged_ok", "unchanged_not_ok", "fixed", "changed_still_ok", "broken"], "changed_still_not_ok")
    D = b.loc[dropped, ["EDGE_LENGTHKM", "topology_class", "bypassed_nodes", "m3_status"]].copy()
    A = n.loc[added, ["EDGE_LENGTHKM", "topology_class", "route_kind", "ref_len_km", "m3_status"]].copy()
    if len(A):
        # an added edge that replaces a dropped skip edge: its FROM had a skip edge in v1
        skip_from = set(D[D.topology_class == "skip"].index.get_level_values(0))
        A["from_had_dropped_skip"] = [a in skip_from for a, _ in A.index]
    NS = base_m1[["IDS", "status"]].merge(new_m1[["IDS", "status"]], on="IDS", how="outer", suffixes=("_v1", "_v2"))
    NS = NS[NS.status_v1 != NS.status_v2]
    s4 = {
        "n_edges_v1": int(len(b)), "n_edges_v2": int(len(n)),
        "kept": int(len(kept)), "dropped": int(len(dropped)), "added": int(len(added)),
        "kept_change": K.change.value_counts().to_dict(),
        "kept_change_cross_confluence": K[K.changed].cross_confluence.value_counts().to_dict(),
        "dropped_by_v1_class": D.topology_class.value_counts().to_dict(),
        "dropped_not_skip_or_isolated_start": int((~D.topology_class.isin(["skip", "isolated_from"])).sum()),
        "added_by_v2_class": A.topology_class.value_counts().to_dict() if len(A) else {},
        "added_replacing_a_dropped_skip": int(A.from_had_dropped_skip.sum()) if len(A) else 0,
        "v1_length_errors_left_in_v2_kept_edges": int((K.m3_v2 != "ok").sum()),
        "node_status_changes": NS.groupby(["status_v1", "status_v2"]).size().rename("n").reset_index()
                                 .astype(str).agg(" -> ".join, axis=1).tolist() if len(NS) else [],
    }
    return K.reset_index(), D.reset_index(), A.reset_index(), NS, s4


# ---------------------------------------------------------------------------------------------- main
def verdicts(S, has_isolated_list):
    m1, m2, m3 = S["M1"], S["M2"], S["M3"]
    v = [
        ("M1 every input node on an edge, terminal or isolated", len(m1["unaccounted"]) == 0,
         f"{len(m1['unaccounted'])} unaccounted" + ("" if has_isolated_list else " (run has no isolated list)")),
        ("M1 no edge endpoints outside the inputs", not m1["edge_endpoints_not_in_inputs"],
         len(m1["edge_endpoints_not_in_inputs"])),
        ("M2 no cycles", not m2["nodes_on_cycles"], f"{len(m2['nodes_on_cycles'])} nodes on cycles"),
        ("M2 no self-loops", m2["self_loops"] == 0, m2["self_loops"]),
        ("M2 no duplicate edges", m2["duplicate_edges"] == 0, m2["duplicate_edges"]),
        ("M2 no skip edges", m2["skip_edges"] == 0, m2["skip_edges"]),
        ("M2 no isolated-start edges", m2["isolated_start_edges"] == 0, m2["isolated_start_edges"]),
        ("M3 every edge length within tolerance of the route length",
         m3["all"]["n"] == m3["all"]["n_ok"] and m3["status"].get("no_reference_route", 0) == 0,
         f"{m3['all']['n'] - m3['all']['n_ok']} of {m3['all']['n']} outside "
         f"({m3['all']['n_code_error']} code errors, {m3['all']['n_position_error']} position errors); "
         f"{m3['status'].get('no_reference_route', 0)} with no route; code errors: cross-confluence "
         f"{m3['cross_confluence']['n_code_error']}/{m3['cross_confluence']['n']}, one levelpath "
         f"{m3['one_levelpath']['n_code_error']}/{m3['one_levelpath']['n']}"),
    ]
    return v


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("region", choices=sorted(REGIONS))
    ap.add_argument("--run", default="v1", help="'v1' (published) or a v2 run folder")
    ap.add_argument("--baseline", default=None, help="baseline for M4: 'v1' or a run folder (default v1 for a v2 run)")
    ap.add_argument("--label", default=None)
    ap.add_argument("--nodes", default=None, help="input node table (default: the region's CombinedPtsInfo.csv)")
    a = ap.parse_args()
    run = a.run if a.run == "v1" else os.path.abspath(a.run)
    label = a.label or ("v1" if run == "v1" else "v2_" + os.path.basename(run.rstrip("/")))
    out = os.path.join(RESULTS, a.region.replace("/", "_"), label)
    os.makedirs(out, exist_ok=True)

    nodes = rcsv(a.nodes or os.path.join(region_dir(a.region), "CombinedPtsInfo.csv"), dtype=STR)
    nodes["COMID"] = pd.to_numeric(nodes.COMID).astype("int64")
    # a combined region can list one point twice (SA/full: 4 Altamaha gauges); keep exact duplicates once
    n_rows = len(nodes)
    nodes = nodes.drop_duplicates().reset_index(drop=True)
    if nodes.IDS.duplicated().any():
        sys.exit(f"{nodes.IDS.duplicated().sum()} node IDs are listed twice with different attributes")
    vaa = load_vaa(a.region)
    net = Net(vaa, nodes)
    edges, term, iso = load_run(a.region, run)
    m1, E, S = analyse(net, nodes, edges, term, iso)
    S["meta"] = {"region": a.region, "vpus": REGIONS[a.region], "run": run, "label": label,
                 "n_vaa_flowlines": int(len(vaa)), "exact_duplicate_node_rows_dropped": n_rows - len(nodes),
                 "node_comids_in_vaa": f"{int(nodes.COMID.isin(vaa.COMID).sum())} of {len(nodes)}"}
    m1.to_csv(os.path.join(out, "m1_nodes.csv"), index=False)
    E.to_csv(os.path.join(out, "m23_edges.csv"), index=False)

    V = verdicts(S, iso is not None)
    baseline = a.baseline or (None if run == "v1" else "v1")
    if baseline:
        bE, bt, bi = load_run(a.region, baseline if baseline == "v1" else os.path.abspath(baseline))
        bm1, bEa, _ = analyse(net, nodes, bE, bt, bi)
        K, D, A, NS, s4 = compare(bEa, bm1, E, m1)
        s4["baseline"] = baseline
        S["M4"] = s4
        K.to_csv(os.path.join(out, "m4_kept_edges.csv"), index=False)
        D.to_csv(os.path.join(out, "m4_dropped_edges.csv"), index=False)
        A.to_csv(os.path.join(out, "m4_added_edges.csv"), index=False)
        NS.to_csv(os.path.join(out, "m4_node_status_changes.csv"), index=False)
        V += [
            ("M4 every dropped edge was a skip or isolated-start edge in the baseline",
             s4["dropped_not_skip_or_isolated_start"] == 0,
             f"{s4['dropped']} dropped: {s4['dropped_by_v1_class']}"),
            ("M4 no kept edge broken (ok in baseline, outside tolerance now)",
             s4["kept_change"].get("broken", 0) == 0, s4["kept_change"]),
            ("M4 every added edge is adjacent (no new skip / isolated-start / unreachable)",
             set(s4["added_by_v2_class"]) <= {"adjacent_main", "adjacent_divergence", "internal_colocated"},
             f"{s4['added']} added: {s4['added_by_v2_class']}"),
        ]
    S["verdicts"] = [{"check": c, "pass": bool(p), "detail": str(d)} for c, p, d in V]
    with open(os.path.join(out, "summary.json"), "w") as f:
        json.dump(S, f, indent=1, default=str)

    print(f"Region {a.region} (VPU {'+'.join(REGIONS[a.region])}), run {label}: "
          f"{len(nodes)} input nodes, {len(E)} edges; node COMIDs in VAA {S['meta']['node_comids_in_vaa']}")
    for c, p, d in V:
        print(f"  [{'ok' if p else 'FAIL'}] {c}: {d}")
    print(f"  info: end nodes not in terminal list: {len(S['M1']['end_nodes_not_in_terminal_list'])}; "
          f"terminal list {S['M1']['n_terminal_list']}; input positions off by > 0.1 km: "
          f"{S['M1']['node_position_check']['n_off_by_more_than_0.1km']} of {len(nodes)} nodes; "
          f"reference pathsum-pathlength max {S['M3']['reference_check_pathsum_minus_pathlength_km_max_abs']} km")
    print(f"  outputs: {out}")
    return 0 if all(p for _, p, _ in V) else 1


if __name__ == "__main__":
    sys.exit(main())
