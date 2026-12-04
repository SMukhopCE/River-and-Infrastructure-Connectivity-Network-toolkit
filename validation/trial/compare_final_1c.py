"""
compare_final_1c.py -- 1C final run vs trial_network_final (B4 inputs, same code and approved list).

The only input difference is the B6 dam edits (and the Point.1209 re-snap). Every edge difference must sit at one of
those nodes: an edge that touches a changed node ("direct"), or an edge between two nodes that were neighbours of a
changed node in either run ("bridge": e.g. A -> B replaced by A -> X -> B when X moves in between).
Run from the final_1c run folder ($RICON_DATA/validation/trial/final_1c/). Writes edge_diff_vs_network_final.csv.
"""
import os, sys
import pandas as pd

sys.path.insert(0, os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "scripts"))
from common import VAL                            # $RICON_DATA/validation
HERE = os.getcwd(); TR = os.path.join(VAL, "trial")
T = pd.read_csv(os.path.join(HERE, "EdgeList_v2_trial_final_1c.csv"))
P = pd.read_csv(os.path.join(TR, "trial_network_final", "EdgeList_v2_trial_network_final.csv"))

# nodes whose input row differs between the B4 build (used by trial_network_final) and v2_inputs
cols = ["COMID", "NEAREST_LINE_ID", "DISTFROMNODE", "DISTTONODE", "DIST_FROMHWKM", "LONGITUDE", "LATITUDE"]
def inputs(d):
    return pd.concat([pd.read_csv(os.path.join(d, f), dtype={"IDS": str}) for f in ["nid_df_v2.csv", "sites_df_v2.csv"]]).set_index("IDS")
old, new = inputs(os.path.join(TR, "archive", "trial_b4", "b4_build")), inputs(os.path.join(VAL, "v2_inputs"))
dropped = sorted(set(old.index) - set(new.index)); added = sorted(set(new.index) - set(old.index))
both = old.index.intersection(new.index)
moved = sorted(i for i in both if not all(
    (pd.isna(old.at[i, c]) and pd.isna(new.at[i, c])) or old.at[i, c] == new.at[i, c] for c in cols))
changed = set(dropped) | set(moved) | set(added)
print(f"input nodes: B4 build {len(old)}, v2_inputs {len(new)}; dropped {len(dropped)} {dropped}; added {len(added)}; "
      f"moved {len(moved)}")
print("  moved:", moved)

def nbrs(df):
    n = set()
    for a, b in zip(df.FROM_NODE, df.TO_NODE):
        if a in changed: n.add(b)
        if b in changed: n.add(a)
    return n
near = nbrs(T) | nbrs(P)

k = ["FROM_NODE", "TO_NODE"]
m = P.merge(T, on=k, how="outer", suffixes=("_old", "_new"), indicator=True)
m["diff"] = m["_merge"].astype(str).map({"left_only": "lost", "right_only": "gained", "both": ""})
same = m["_merge"] == "both"
m.loc[same & ((m.EDGE_LENGTHKM_old - m.EDGE_LENGTHKM_new).abs() > 1e-9), "diff"] = "length changed"
m.loc[same & (m.EDGE_TYPE_old != m.EDGE_TYPE_new), "diff"] += " type changed"
m["diff"] = m["diff"].str.strip(); d = m[m["diff"] != ""].copy()
d["at"] = ["direct" if (a in changed or b in changed) else "bridge" if (a in near and b in near) else "ELSEWHERE"
           for a, b in zip(d.FROM_NODE, d.TO_NODE)]
d = d[k + ["diff", "at", "EDGE_LENGTHKM_old", "EDGE_LENGTHKM_new", "EDGE_TYPE_old", "EDGE_TYPE_new",
           "FROM_NODE_NAME_old", "FROM_NODE_NAME_new", "TO_NODE_NAME_old", "TO_NODE_NAME_new"]]
d.to_csv(os.path.join(HERE, "edge_diff_vs_network_final.csv"), index=False)

print(f"\nedges: trial_network_final {len(P)}, final_1c {len(T)}; EDGE_TYPE final_1c {T.EDGE_TYPE.value_counts().to_dict()}")
print("differences:", d.groupby(["diff", "at"]).size().to_dict())
print(f"edges not at a changed node: {(d['at'] == 'ELSEWHERE').sum()}")
pd.set_option("display.width", 250); pd.set_option("display.max_colwidth", 34)
print(d[k + ["diff", "at", "EDGE_LENGTHKM_old", "EDGE_LENGTHKM_new"]].sort_values(["at", "FROM_NODE"]).to_string(index=False))
for e in [("Point.828", "Point.09020000")] + [e for e in zip(P.FROM_NODE, P.TO_NODE) if {"Point.1245", "Point.1287"} & set(e)]:
    print("expected loss", e, "lost" if e not in set(zip(T.FROM_NODE, T.TO_NODE)) else "STILL PRESENT")
# changed nodes with no edge in final_1c
inT = set(T.FROM_NODE) | set(T.TO_NODE)
print("moved nodes with no edge in final_1c:", [i for i in moved if i not in inT])
