"""
compare_vs_final_1c.py -- 1C re-run with the 2 side-channel pairs approved in the 1C review (Shana, Nov 28) vs final_1c.
Expected: the 2 new divergence edges and nothing else changed (edges, lengths, types, terminal and isolated nodes);
both new edges within tolerance of the Python side-route length (results_trial_final_1c_v2/v3_edges_final.csv).
Run from the final_1c_v2 run folder ($RICON_DATA/validation/trial/final_1c_v2/) after a8_check.py _final_1c_v2.
"""
import os, sys
import pandas as pd

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "scripts"))
from common import VAL                            # $RICON_DATA/validation
HERE = os.getcwd(); OLD = os.path.join(VAL, "trial", "final_1c")
NEW_PAIRS = {("Point.09399000", "Point.09400350"), ("Point.253", "Point.739")}
T = pd.read_csv(os.path.join(HERE, "EdgeList_v2_trial_final_1c_v2.csv"))
P = pd.read_csv(os.path.join(OLD, "EdgeList_v2_trial_final_1c.csv"))
key = lambda df: set(zip(df.FROM_NODE, df.TO_NODE))
gained, lost = key(T) - key(P), key(P) - key(T)
print(f"edges: final_1c {len(P)}, final_1c_v2 {len(T)}; EDGE_TYPE {T.EDGE_TYPE.value_counts().to_dict()}")
print("gained:", sorted(gained), "| lost:", sorted(lost))
print("gained == the 2 approved pairs:", gained == NEW_PAIRS)
m = P.merge(T, on=["FROM_NODE", "TO_NODE"], suffixes=("_old", "_new"))
other = [c for c in P.columns if c not in ("FROM_NODE", "TO_NODE")]
changed = m[[not all((pd.isna(a) and pd.isna(b)) or a == b for a, b in ((r[c + "_old"], r[c + "_new"]) for c in other))
             for _, r in m.iterrows()]]
print(f"shared edges: {len(m)}; with any attribute changed: {len(changed)}")
for f in ["terminal_nodes", "isolated_nodes"]:
    a = pd.read_csv(os.path.join(HERE, f"{f}_v2_trial_final_1c_v2.csv")); b = pd.read_csv(os.path.join(OLD, f"{f}_v2_trial_final_1c.csv"))
    print(f"{f}: {len(a)} (final_1c {len(b)}); identical: {a.equals(b)}")
F = pd.read_csv(os.path.join(HERE, "results_trial_final_1c_v2", "v3_edges_final.csv"))
F = F[[p in NEW_PAIRS for p in zip(F.FROM_NODE, F.TO_NODE)]]
cols = [c for c in ["FROM_NODE", "TO_NODE", "EDGE_TYPE", "EDGE_LENGTHKM", "ref_len_km", "diff_km", "length_ok", "topology_class"] if c in F.columns]
print(F[cols].to_string(index=False))
N = T[[p in NEW_PAIRS for p in zip(T.FROM_NODE, T.TO_NODE)]]
print(N[["FROM_NODE", "TO_NODE", "EDGE_LENGTHKM", "EDGE_TYPE", "FROM_NODE_NAME", "TO_NODE_NAME"]].to_string(index=False))
