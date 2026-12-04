"""
a8_check.py -- step A8: re-run the Phase A checks on the A7 trial edge list and compare with expected values.

1. Writes the v2 node table (CombinedPtsInfo without West Park, Point.1036) to trial/nodes_v2.csv; or, if a second
   argument names an inputs folder (nid_df_v2.csv, sites_df_v2.csv from v2_build_inputs.py), the nodes from those
   inputs to trial/nodes_v2<suffix>.csv, so the reference places re-snapped nodes where the run did.
2. Runs v3_edges, v3b, v3c, v3e, v3f with RICON_EDGES_CSV / RICON_NODES_CSV / RICON_TERM_CSV / RICON_RES
   pointing at the trial files, so the outputs go to results_trial<suffix>/ in the run folder and results/ is untouched.
3. Checks (expected values from the steps doc and the Oct 3 dry run):
   - edges = 3,061 + N (N = A4 "add" answers), and the edge set = dry-run set + the N approved pairs;
   - acyclic, no self-loops, no duplicates, every endpoint is a node;
   - all approved side-channel edges present, EDGE_TYPE "divergence" for them;
   - main-channel recall (group level) at least v1's 99.76% (the "99.8%" in the steps doc);
   - no skip edges and no isolated-start edges;
   - 100% of lengths within tolerance (<= 0.1 km or <= 1% of the route length);
   - key distances unchanged; edges shared with the dry run have identical lengths.
Run from the run folder (the folder holding EdgeList_v2_trial<suffix>.csv, terminal_nodes_..., isolated_nodes_...,
e.g. $RICON_DATA/validation/trial/final_1c_v2/). The dry run is read from $RICON_DATA/validation/trial/.
Optional argument: an output suffix (e.g. _final_1c_v2) to check that variant of the trial; its Phase A outputs
then go to results_trial<suffix>/ in the run folder.
"""
import json, os, subprocess, sys
import pandas as pd
import numpy as np

SCRIPTS = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(__file__))), "scripts")
sys.path.insert(0, SCRIPTS)
from common import ROOT, VAL                     # $RICON_DATA and $RICON_DATA/validation
HERE = os.getcwd()                               # the run folder
SFX = sys.argv[1] if len(sys.argv) > 1 else ""
OUT = os.path.join(HERE, "results_trial" + SFX)
TRIAL = os.path.join(HERE, f"EdgeList_v2_trial{SFX}.csv")
DRY = os.path.join(VAL, "trial", "EdgeList_v2_dryrun.csv")

nodes = pd.read_csv(os.path.join(ROOT, "Draingage_area_CO", "CombinedPtsInfo.csv"))
INPUTS = sys.argv[2] if len(sys.argv) > 2 else None
if INPUTS:
    nodes_file = os.path.join(HERE, f"nodes_v2{SFX}.csv")
    pd.concat([pd.read_csv(os.path.join(INPUTS, "nid_df_v2.csv"), dtype={"IDS": str}),
               pd.read_csv(os.path.join(INPUTS, "sites_df_v2.csv"), dtype={"IDS": str})]).to_csv(nodes_file, index=False)
    print("nodes from", INPUTS)
else:
    nodes_file = os.path.join(HERE, "nodes_v2.csv")
    nodes[nodes.IDS != "Point.1036"].to_csv(nodes_file, index=False)
env = dict(os.environ, RICON_EDGES_CSV=TRIAL, RICON_NODES_CSV=nodes_file,
           RICON_TERM_CSV=os.path.join(HERE, f"terminal_nodes_v2_trial{SFX}.csv"), RICON_RES=OUT)
for s in ["v3_edges.py", "v3b_replicate_ricon_length.py", "v3c_length_mechanism.py", "v3e_adjacency.py", "v3f_finalize.py"]:
    r = subprocess.run([sys.executable, s], cwd=SCRIPTS, env=env, capture_output=True, text=True)
    if r.returncode:
        sys.exit(f"{s} failed:\n{r.stderr[-3000:]}")
    print(f"ran {s}")

T = pd.read_csv(TRIAL); D = pd.read_csv(DRY)
F = pd.read_csv(os.path.join(OUT, "v3_edges_final.csv"))
S = json.load(open(os.path.join(OUT, "v3_summary.json")))
TOP = json.load(open(os.path.join(OUT, "v3_topology_summary.json")))
FIN = json.load(open(os.path.join(OUT, "v3_final_summary.json")))
A = pd.read_csv(os.path.join(VAL, "divergence_review", "divergence_review.csv"), dtype=str).fillna("")
A = A[A.decision_add_skip_resnap_unsure.str.strip() == "add"]
iso = pd.read_csv(os.path.join(HERE, f"isolated_nodes_v2_trial{SFX}.csv"))

key = lambda df: set(zip(df.FROM_NODE, df.TO_NODE))
appr, got, dry = key(A), key(T), key(D)
N = len(appr)
checks = []
def check(name, ok, detail=""):
    checks.append(bool(ok))
    print(f"  [{'ok' if ok else 'FAIL'}] {name}" + (f": {detail}" if detail != "" else ""))

I, E, TC = S["integrity"], S["expected_edges"], TOP["topology_class_counts"]
print(f"\nA8 checks on {os.path.basename(TRIAL)} (N = {N} approved side-channel edges)")
check(f"edge count = 3,061 + {N} = {3061 + N}", len(T) == 3061 + N, len(T))
check("edge set = dry run + approved pairs", got == dry | appr, f"{len(got - (dry | appr))} extra, {len((dry | appr) - got)} missing")
check("acyclic", I["is_acyclic"])
check("no self-loops, duplicates or unknown endpoints",
      I["self_loops"] == 0 and I["duplicate_edges"] == 0 and I["edge_endpoints_missing_from_nodes"] == 0,
      f'{I["self_loops"]} / {I["duplicate_edges"]} / {I["edge_endpoints_missing_from_nodes"]}')
check("all approved side-channel edges present", appr <= got, f"{len(appr & got)} of {N}")
et = dict(zip(zip(T.FROM_NODE, T.TO_NODE), T.EDGE_TYPE))
check("approved edges have EDGE_TYPE = divergence", all(et.get(p) == "divergence" for p in appr & got))
check("main-channel recall (group level) >= v1 99.76%", TOP["recall_main_group_level"] >= 0.99757,
      f'{TOP["recall_main_group_level"] * 100:.2f}% ({TOP["missing_group_edges"]} missing group edges)')
check("no skip edges", TC.get("skip", 0) == 0, TC.get("skip", 0))
check("no isolated-start edges", TC.get("isolated_from", 0) == 0, TC.get("isolated_from", 0))
ok = F[F.ref_len_km.notna()]
check("100% of lengths within tolerance", ok.length_ok.all(),
      f"{int(ok.length_ok.sum())} of {len(ok)}; max |diff| {ok.diff_km.abs().max():.4f} km; {int(F.ref_len_km.isna().sum())} with no route")
L = dict(zip(zip(T.FROM_NODE, T.TO_NODE), T.EDGE_LENGTHKM)); LD = dict(zip(zip(D.FROM_NODE, D.TO_NODE), D.EDGE_LENGTHKM))
main_shared = [k for k in got & dry if et.get(k) == "main"]
diff = max(abs(L[k] - LD[k]) for k in main_shared)
check("main edges shared with the dry run have identical lengths", diff < 1e-9, f"{len(main_shared)} edges, max |diff| {diff:.1e} km")
# side-channel edges carry the length of their own side route (plan L1); the Python reference measures that route
dvF = F[F.FROM_NODE.isin(T.FROM_NODE) & F.expected_class.eq("expected_divergence")]
dvF = dvF[[et.get(k) == "divergence" for k in zip(dvF.FROM_NODE, dvF.TO_NODE)]]
sd = (dvF.EDGE_LENGTHKM - dvF.len_pathsum_km).abs()
check("divergence edges = length of their side route (Python reference)", len(dvF) == (T.EDGE_TYPE == "divergence").sum()
      and sd.max() < 0.001, f"{len(dvF)} of {(T.EDGE_TYPE == 'divergence').sum()} compared, max |diff| {sd.max():.1e} km")
gh = FIN.get("glen_canyon_to_hoover", {})
check("Glen Canyon -> Hoover = 592.939 km over 10 edges (summary rounds to 0.01 km)",
      gh.get("reached") and gh.get("n_edges") == 10 and abs(gh.get("ricon_km", np.nan) - 592.939) < 0.01
      and abs(gh.get("reference_km", np.nan) - 592.939) < 0.01, gh)
check("Point.1 -> Point.5 = 2.109 km", round(L.get(("Point.1", "Point.5"), np.nan), 3) == 2.109, round(L.get(("Point.1", "Point.5"), np.nan), 3))
check("San Juan R nr Bluff -> Glen Canyon = 255.29 km", round(L.get(("Point.09379500", "Point.820"), np.nan), 2) == 255.29,
      round(L.get(("Point.09379500", "Point.820"), np.nan), 3))
check("7 isolated nodes", len(iso) == 7, sorted(iso.IDS) if "IDS" in iso else len(iso))

print("\nFor the report:")
print("  EDGE_TYPE:", T.EDGE_TYPE.value_counts().to_dict())
print("  recall (edge level): main %.4f, divergence %.4f (%d of %d expected pairs)" % (
      E["recall_main"], E["recall_divergence"], round(E["recall_divergence"] * E["n_expected_divergence"]), E["n_expected_divergence"]))
print("  topology classes:", TC)
print("  reachability:", S["reachability"])
print(f"\n{sum(checks)} of {len(checks)} checks passed")
