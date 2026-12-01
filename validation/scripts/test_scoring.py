"""
test_scoring.py -- tests for the B7 scoring scripts on made-up answers (P1 in the action plan).

v2_dams_score.py and v1c_gage_review_summary.py are run on synthetic answer sheets written to a temporary folder.
Shana's real sheets (dam_audit/dam_audit_sheet.csv, gage_review/gage_review.csv) are only read; the test checks
at the end that they, and results/, are unchanged.
Run from validation/scripts/:  python3 test_scoring.py
"""
import hashlib, io, contextlib, tempfile, shutil
from common import *
import v2_dams_score as D
import v1c_gage_review_summary as G

DAM_SHEET = os.path.join(VAL, "dam_audit", "dam_audit_sheet.csv")
GAGE_SHEET = os.path.join(VAL, "gage_review", "gage_review.csv")
LOC, SNAP = D.COLS["location"], D.COLS["snap"]
md5 = lambda p: hashlib.md5(open(p, "rb").read()).hexdigest()
watch = [DAM_SHEET, GAGE_SHEET] + [os.path.join(RES, f) for f in sorted(os.listdir(RES)) if os.path.isfile(os.path.join(RES, f))]
before = {p: md5(p) for p in watch}

results = []
def check(name, ok, detail=""):
    results.append(bool(ok))
    print(f"  [{'ok' if ok else 'FAIL'}] {name}" + (f": {detail}" if detail != "" else ""))

tmp = tempfile.mkdtemp(prefix="ricon_scoring_test_")
quiet = lambda f, *a: (lambda buf: (contextlib.redirect_stdout(buf).__enter__(), f(*a), buf)[1:])(io.StringIO())
def run_quiet(f, argv):
    buf = io.StringIO()
    with contextlib.redirect_stdout(buf):
        r = f(argv)
    return r, buf.getvalue()

# ============================================================== dam audit scoring
print("Dam audit scoring (v2_dams_score.py)")
real = pd.read_csv(DAM_SHEET, dtype={"IDS": str})
pop = pd.read_csv(os.path.join(RES, "v2_dams.csv"), dtype={"IDS": str})

def sheet_with(loc, snap, name):
    s = real.copy(); s[LOC] = loc; s[SNAP] = snap
    p = os.path.join(tmp, name); s.to_csv(p, index=False); return p

# 1. unanswered sheet: refuses, writes nothing. The real sheet is answered since B6 (Nov 2026), so this uses a copy
#    with the answers blanked; the real sheet itself must score.
blank = real.copy(); blank[LOC] = ""; blank[SNAP] = ""
p_dblank = os.path.join(tmp, "d_blank.csv"); blank.to_csv(p_dblank, index=False)
out1 = os.path.join(tmp, "out_blank")
r, txt = run_quiet(D.main, ["--sheet", p_dblank, "--out", out1])
check("unanswered sheet: refuses to score and writes nothing", r is None and not os.path.exists(out1) and "not answered yet" in txt)
out1b = os.path.join(tmp, "out_real")
r, txt = run_quiet(D.main, ["--out", out1b])
check("real (answered) sheet: scores and writes to the given folder only", r is not None and os.path.isdir(out1b)
      and len(os.listdir(out1b)) > 0, f"{len(os.listdir(out1b)) if os.path.isdir(out1b) else 0} files")

# 2. all Y / all N
r, _ = run_quiet(D.main, ["--sheet", sheet_with("Y", "Y", "allY.csv"), "--out", os.path.join(tmp, "o2")])
e = r["location"]["unsure_excluded"]
check("all Y: 100% by count and by storage", abs(e["share_by_count"] - 1) < 1e-12 and abs(e["share_by_storage"] - 1) < 1e-12,
      f"CI by count {e['ci95_by_count'][0]:.3f} to {e['ci95_by_count'][1]:.3f}")
check("all Y: interval upper bound 1, lower bound below 1 (sampling still counts)",
      e["ci95_by_count"][1] == 1.0 and e["ci95_by_count"][0] < 1.0)
r, _ = run_quiet(D.main, ["--sheet", sheet_with("N", "N", "allN.csv"), "--out", os.path.join(tmp, "o3")])
e = r["snap"]["unsure_excluded"]
check("all N: 0% by count and by storage", e["share_by_count"] == 0 and e["share_by_storage"] == 0)

# 3. designed answers, checked against a hand calculation
s = real.copy()
s[LOC] = "Y"; s[SNAP] = "Y"
first = s.groupby("stratum").head(1).index                           # first dam of every stratum ...
s.loc[first, LOC] = "N"                                              # ... answers N on location
s.loc[s.stratum == "certainty_top20", SNAP] = np.where(np.arange(20) < 3, "N", "Y")   # 3 of the 20 largest: wrong channel
p3 = os.path.join(tmp, "designed.csv"); s.to_csv(p3, index=False)
r, _ = run_quiet(D.main, ["--sheet", p3, "--out", os.path.join(tmp, "o4")])
Nh = pop.groupby("stratum").size(); nh = s.groupby("stratum").size(); N = Nh.sum()
hand_loc = sum(Nh[h] / N * (nh[h] - 1) / nh[h] for h in Nh.index)
check("designed answers, location by count = hand calculation", abs(r["location"]["unsure_excluded"]["share_by_count"] - hand_loc) < 1e-12,
      f"{r['location']['unsure_excluded']['share_by_count']:.6f} vs {hand_loc:.6f}")
# storage by hand: each stratum's Y-share of sampled storage, weighted by the stratum's known total storage
st = s.merge(pop[["IDS", "storage_weight_af"]], on="IDS")
Sh = pop.groupby("stratum").storage_weight_af.sum(); S_all = Sh.sum()
hand_snap_st = 0.0
for h in Sh.index:
    d = st[st.stratum == h]
    if Sh[h] > 0:
        hand_snap_st += Sh[h] / S_all * (d.storage_weight_af * (d[SNAP] == "Y")).sum() / d.storage_weight_af.sum()
check("designed answers, snap by storage = hand calculation", abs(r["snap"]["unsure_excluded"]["share_by_storage"] - hand_snap_st) < 1e-12,
      f"{r['snap']['unsure_excluded']['share_by_storage']:.6f} vs {hand_snap_st:.6f}")
top3 = st[(st.stratum == "certainty_top20")].head(3).storage_weight_af.sum()
check("3 wrong among the 20 largest lower storage-weighted snap accuracy by exactly their share of all storage",
      abs((1 - r["snap"]["unsure_excluded"]["share_by_storage"]) - top3 / S_all) < 1e-12, f"{1 - hand_snap_st:.3%}")
flags = pd.read_csv(os.path.join(tmp, "o4", "v2_dam_audit_flags.csv"))
check("flag list = dams with an N on either question", len(flags) == len(set(first) | set(s.index[s[SNAP] == "N"])), len(flags))

# 4. unsure answers
s4 = s.copy(); s4.loc[s4.index[30:35], LOC] = "unsure"
p4 = os.path.join(tmp, "unsure.csv"); s4.to_csv(p4, index=False)
r, _ = run_quiet(D.main, ["--sheet", p4, "--out", os.path.join(tmp, "o5")])
ex, asn = r["location"]["unsure_excluded"], r["location"]["unsure_as_N"]
check("unsure: left out of the estimate (115 answered), and counted as N in the conservative one",
      ex["n_answered"] == 115 and asn["n_answered"] == 120 and asn["share_by_count"] < ex["share_by_count"],
      f"{ex['share_by_count']:.3%} vs {asn['share_by_count']:.3%}")

# 5. bad values are caught
s5 = s.copy(); s5.loc[s5.index[7], LOC] = "maybe"
p5 = os.path.join(tmp, "bad.csv"); s5.to_csv(p5, index=False)
r, txt = run_quiet(D.main, ["--sheet", p5, "--out", os.path.join(tmp, "o6")])
check("unexpected answer value is reported and scoring stops", r is None and "MAYBE" in txt and s5.audit_id.iloc[7] in txt)

# 6. simulation: random 'true' answers for all 1,343 dams, the fixed sample of 120 answers from that truth.
#    Four accuracy levels (top 20 / snap <= 500 m / snap > 500 m), 1,000 populations each.
P = pop[["IDS", "stratum", "storage_weight_af"]].copy()
samp = s[["IDS", "stratum"]].merge(P[["IDS", "storage_weight_af"]], on="IDS")
idx = P.reset_index().set_index("IDS").loc[samp.IDS, "index"].values
SCEN = {"very good 99/97/92%": (0.99, 0.97, 0.92), "assumed 95/85/65%": (0.95, 0.85, 0.65),
        "poor 85/70/50%": (0.85, 0.70, 0.50), "uniform 90%": (0.90, 0.90, 0.90)}
REPS = 1000
rng = np.random.default_rng(20261009)
for name, (a1, a2, a3) in SCEN.items():
    rate = P.stratum.map(lambda h: a1 if h == "certainty_top20" else a2 if h.endswith("<=500") else a3).values
    cov_c = cov_s = 0; err_c, err_s = [], []
    for k in range(REPS):
        y = rng.random(len(P)) < rate
        true_c = y.mean(); true_s = (P.storage_weight_af.values * y).sum() / P.storage_weight_af.sum()
        a = samp.copy(); a[LOC] = np.where(y[idx], "Y", "N")
        e = D.estimate(a, P, LOC)
        err_c.append(e["share_by_count"] - true_c); err_s.append(e["share_by_storage"] - true_s)
        cov_c += e["ci95_by_count"][0] <= true_c <= e["ci95_by_count"][1]
        cov_s += e["ci95_by_storage"][0] <= true_s <= e["ci95_by_storage"][1]
    check(f"simulation, {name}: unbiased (|mean error| < 0.5 pt) by count and by storage",
          abs(np.mean(err_c)) < 0.005 and abs(np.mean(err_s)) < 0.005, f"{np.mean(err_c):+.4f} / {np.mean(err_s):+.4f}")
    check(f"simulation, {name}: 95% interval covers the truth 92-98% by count, >= 90% by storage",
          0.92 <= cov_c / REPS <= 0.98 and cov_s / REPS >= 0.90, f"{cov_c / REPS:.1%} / {cov_s / REPS:.1%}")

# ============================================================== gauge review summary
print("\nGauge review summary (v1c_gage_review_summary.py)")
g_real = pd.read_csv(GAGE_SHEET, dtype={"IDS": str})
# the real sheet is answered since Oct 20, so the "unanswered" case uses a copy with the answers blanked
g_blank = g_real.copy(); g_blank[G.DEC] = ""; g_blank["resnap_to"] = ""; g_blank["note"] = ""
p_blank = os.path.join(tmp, "g_blank.csv"); g_blank.to_csv(p_blank, index=False)
r, txt = run_quiet(G.main, ["--sheet", p_blank, "--out", os.path.join(tmp, "g_real")])
check("unanswered sheet: reports 111 not answered and writes nothing",
      "111 of 111 gauges not answered" in txt and not os.path.exists(os.path.join(tmp, "g_real")))

g = g_real.copy(); g[G.DEC] = "keep"; g["resnap_to"] = ""; g["note"] = ""
has_best = g.best_comid.notna(); has_swim = g.swim_comid.notna() & (pd.to_numeric(g.swim_comid, errors="coerce") > 0)
i_best = g.index[has_best][:5]; i_swim = g.index[has_swim & ~has_best][:2] if (has_swim & ~has_best).any() else g.index[has_swim][:2]
i_num = g.index[~g.index.isin(i_best) & ~g.index.isin(i_swim)][:1]
i_drop = g.index[~g.index.isin(i_best.union(i_swim).union(i_num))][:3]
g.loc[i_best, G.DEC] = "re-snap"; g.loc[i_best, "resnap_to"] = "green"
g.loc[i_swim, G.DEC] = "re-snap"; g.loc[i_swim, "resnap_to"] = "SWIM"
g.loc[i_num, G.DEC] = "Re-snap"; g.loc[i_num, "resnap_to"] = str(int(g.loc[i_num[0], "ricon_comid"]))   # a real COMID
g.loc[i_drop, G.DEC] = "drop"; g.loc[i_drop, "note"] = "test: not a stream gauge"
g.loc[g.index[-1], G.DEC] = "unsure"
pg = os.path.join(tmp, "gage_ok.csv"); g.to_csv(pg, index=False)
summ, txt = run_quiet(G.main, ["--sheet", pg, "--out", os.path.join(tmp, "g_ok")])
ed = pd.read_csv(os.path.join(tmp, "g_ok", "v1_gage_review_edits.csv"))
n_rs = len(i_best) + len(i_swim) + len(i_num)
check("complete answers: no problems, one edit per re-snap and per drop", not summ["problems"] and
      (ed.action == "resnap_node").sum() == n_rs and (ed.action == "drop_node").sum() == len(i_drop),
      f"{ed.action.value_counts().to_dict()}")
check("re-snap targets resolved: green -> best match, SWIM -> SWIM COMID, number -> that COMID",
      summ["resnap_targets"].get("best match", 0) >= len(i_best) and summ["resnap_targets"].get("SWIM", 0) + summ["resnap_targets"].get("best match", 0) >= len(i_best) + len(i_swim),
      summ["resnap_targets"])
check("decision spellings normalised ('Re-snap' -> 're-snap'); unsure is counted, not edited",
      summ["decisions"].get("unsure") == 1 and "Re-snap" not in summ["decisions"])
row = ed[ed.FROM_NODE == g.loc[i_best[0], "IDS"]].iloc[0]
check("edit row names the old and new COMID", str(int(g.loc[i_best[0], "ricon_comid"])) in row.reason and
      str(int(g.loc[i_best[0], "best_comid"])) in row.reason, row.reason[:90])
check("edits use the pending_edits.csv columns", list(ed.columns) == list(pd.read_csv(os.path.join(VAL, "pending_edits.csv"), nrows=0).columns))

gb = g.copy()
gb.loc[i_best[0], "resnap_to"] = ""                       # re-snap without a target
gb.loc[i_best[1], "resnap_to"] = "Gunnison River"          # river name
gb.loc[i_best[2], "resnap_to"] = "99999999"                # not a basin flowline
gb.loc[i_drop[0], "note"] = ""                             # drop without a note
i_keep = g.index[g[G.DEC] == "keep"][0]
gb.loc[i_keep, G.DEC] = "maybe"                            # unknown decision (on a row with no other problem)
pb = os.path.join(tmp, "gage_bad.csv"); gb.to_csv(pb, index=False)
summ, txt = run_quiet(G.main, ["--sheet", pb, "--out", os.path.join(tmp, "g_bad")])
pr = " | ".join(summ["problems"])
check("problems caught: missing target, river name, unknown COMID, drop without note, unknown decision",
      all(x in pr for x in ["missing", "needs a COMID", "not a basin flowline", "drop without a note", "maybe"])
      and not os.path.exists(os.path.join(tmp, "g_bad")), f"{len(summ['problems'])} problems")

# ============================================================== nothing real was touched
after = {p: md5(p) for p in watch}
check("real review sheets and results/ unchanged", before == after, f"{len(watch)} files compared")
shutil.rmtree(tmp)
print(f"\n{sum(results)} of {len(results)} checks passed")
