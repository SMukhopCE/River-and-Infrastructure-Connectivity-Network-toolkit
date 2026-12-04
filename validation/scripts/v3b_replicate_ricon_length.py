"""
Task 3 diagnostic: re-implement RICON's create_edges() length logic (find_distance.R)
in Python, to explain the length disagreements found in v3_edges.py.
If the replica reproduces EDGE_LENGTHKM, the disagreement comes from create_edges()
and not from the recomputation.
"""
from common import *
fl = load_flowlines()
nodes = load_nodes().set_index("IDS")
R = pd.read_csv(os.path.join(RES, "v3_edges.csv"))
F = fl.set_index("COMID")
byhs = fl.set_index("HYDROSEQ")

def ricon_len(a, b):
    A, B = nodes.loc[a], nodes.loc[b]
    fa, fb = F.loc[A.COMID], F.loc[B.COMID]
    if A.COMID == B.COMID:
        return B.DIST_FROMHWKM - A.DIST_FROMHWKM, "same_comid", []
    if fa.LEVELPATHI == fb.LEVELPATHI:
        btw = fl[(fl.LEVELPATHI == fa.LEVELPATHI) & (fl.HYDROSEQ < fa.HYDROSEQ) & (fl.HYDROSEQ > fb.HYDROSEQ)]
        return 0.001 * (B.DISTFROMNODE + 1000 * btw.LENGTHKM.sum() + A.DISTTONODE), "same_levelpath", list(btw.COMID)
    lps = {fa.LEVELPATHI, fa.UPLEVELPAT, fb.LEVELPATHI, fb.DNLEVELPAT}
    from_l = fl[fl.LEVELPATHI.isin(lps) & (fl.HYDROSEQ <= fa.HYDROSEQ) & (fl.HYDROSEQ >= fb.HYDROSEQ)].sort_values("HYDROSEQ", ascending=False)
    btw = fl[fl.HYDROSEQ.isin([fb.HYDROSEQ, fa.HYDROSEQ])]
    tmp = (from_l.UPHYDROSEQ == fa.HYDROSEQ).sum()
    if tmp <= 1:
        t1 = from_l[from_l.HYDROSEQ == fa.DNHYDROSEQ]
        if len(t1) > 0:
            to_l = from_l[from_l.HYDROSEQ <= t1.HYDROSEQ.iloc[0]]
            if len(to_l) > 1 and (to_l.COMID == B.COMID).any():
                btw = pd.concat([btw, to_l]).drop_duplicates("COMID")
    btw = btw[~btw.COMID.isin([A.COMID, B.COMID])]
    return 0.001 * (B.DISTFROMNODE + 1000 * btw.LENGTHKM.sum() + A.DISTTONODE), "diff_levelpath", list(btw.COMID)

if __name__ == "__main__":
  out = []
  for r in R.itertuples():
      L, br, btw = ricon_len(r.FROM_NODE, r.TO_NODE)
      out.append((L, br, len(btw)))
  R["ricon_replica_km"] = [o[0] for o in out]
  R["ricon_branch"] = [o[1] for o in out]
  R["replica_minus_ricon_km"] = R.ricon_replica_km - R.EDGE_LENGTHKM
  R["replica_matches"] = R.replica_minus_ricon_km.abs() <= 0.01
  R.to_csv(os.path.join(RES, "v3_edges_with_replica.csv"), index=False)
  s = R.groupby("ricon_branch").agg(n=("replica_matches", "size"), replica_matches=("replica_matches", "mean"),
                                    recompute_ok=("length_ok", "mean")).round(4)
  print(s)
  print("overall replica match:", R.replica_matches.mean().round(4))
  print(R[~R.replica_matches][["FROM_NODE","TO_NODE","ricon_branch","EDGE_LENGTHKM","ricon_replica_km","best_recomputed_km"]].head(15))
