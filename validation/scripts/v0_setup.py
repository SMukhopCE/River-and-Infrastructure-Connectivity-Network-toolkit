"""Step 0: build the flowline attribute cache and run unit/definition checks."""
import time
from common import *

t = time.time()
df, n = read_dbf_columns(FL_DBF, set(FIELD_MAP))
df = df.rename(columns=FIELD_MAP)
print(f"read {len(df)} of {n} DBF records in {time.time()-t:.0f}s")

report = {"dbf_records": int(n)}
# linked DBF was joined with points -> a COMID can repeat
report["rows"] = len(df)
report["unique_comids"] = int(df.COMID.nunique())
# duplicated length columns agree?
for c in ["LENGTHKM_X", "LENGTHKM_Y"]:
    d = (df["LENGTHKM"] - df[c]).abs()
    report[f"LENGTHKM_vs_{c}_max_absdiff"] = float(d.max(skipna=True))
attr_cols = [c for c in df.columns if c != "PT_IDS"]
fl = df[attr_cols].drop_duplicates()
dupc = fl.COMID.duplicated(keep=False)
report["comids_with_conflicting_attrs"] = int(fl[dupc].COMID.nunique())
fl = fl.drop_duplicates("COMID")
fl = fl.drop(columns=["LENGTHKM_X", "LENGTHKM_Y"])
fl.to_csv(CACHE, index=False)
report["cache_rows"] = len(fl)
report["n_terminal_paths"] = int(fl.TERMINALPA.nunique())
report["divergence_counts"] = fl.DIVERGENCE.value_counts(dropna=False).to_dict()

# ---- unit / definition check on nodes ----
nodes = load_nodes().merge(fl[["COMID", "LENGTHKM"]], on="COMID", how="left")
report["nodes_missing_comid_in_cache"] = int(nodes.LENGTHKM.isna().sum())
s = nodes.DISTFROMNODE + nodes.DISTTONODE
diff = s - nodes.LENGTHKM * 1000
report["dist_sum_minus_length_m"] = diff.describe().round(3).to_dict()
report["nodes_dist_sum_off_by_gt_1m"] = int((diff.abs() > 1).sum())
report["nodes_dist_sum_off_by_gt_1pct"] = int((diff.abs() > 0.01 * nodes.LENGTHKM * 1000).sum())
nodes.assign(dist_sum_minus_len_m=diff)[diff.abs() > 1][
    ["IDS", "NAME", "POINTTYPE", "COMID", "DISTFROMNODE", "DISTTONODE", "LENGTHKM", "dist_sum_minus_len_m"]
].to_csv(os.path.join(RES, "v0_unit_check_flags.csv"), index=False)
report["snap_dist_m"] = {t_: nodes[nodes.POINTTYPE == t_].SNAP_DIST.describe().round(2).to_dict() for t_ in ["dam", "gage"]}
dump_json(report, "v0_setup_summary.json")
print(json.dumps(report, indent=1, default=str))
