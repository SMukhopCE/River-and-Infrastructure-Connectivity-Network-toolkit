"""
Step B7 (v2 plan), Task 2: score the 120-dam imagery audit (B6).

Two measures, each answered Y / N / unsure per sampled dam:
  location accuracy = share of dams visible at RICON's dam point     (dam_visible_Y_N_unsure)
  snap accuracy     = share of dams snapped to the correct channel   (correct_channel_Y_N_unsure)
Each is reported for all 1,343 v2 dams in two ways:
  by count   : stratified estimate  p = sum_h (N_h / N) * p_h, p_h = share of Y among the answered dams of stratum h
  by storage : separate ratio estimator with the known storage of each stratum (from NID):
               R = sum_h (S_h / S) R_h,  R_h = sum_i s_i y_i / sum_i s_i over the answered dams of stratum h,
               S_h = storage of all dams in stratum h, s_i = storage counted once per NID ID (storage_weight_af).
               Weighting each stratum by its known storage (not by the sample's weighted-up storage) matters because
               the sample's dams can be smaller or larger than their stratum's average. Dams with no NID record have
               no storage, so they count by number only.
"unsure" answers are left out of the estimate (n_h = answered Y or N), and reported. A second, conservative
estimate counts every "unsure" as N.

95% confidence intervals: Wilson score interval around p with the Kish effective sample size
n_eff = qbar (1 - qbar) / Var(p), qbar = the same weighted average of the shrunk shares q_h (so n_eff stays finite and
positive when every answer agrees).
Var by count:   sum_h (N_h/N)^2 (1 - n_h/N_h) q_h (1 - q_h) / n_h, with the shrunk share q_h = (Y_h + 1) / (n_h + 2)
                (0 for the certainty stratum). The shrinkage is for the variance only; the estimate uses p_h. Without
                it, strata where every answer is Y report no uncertainty and the interval is too narrow when accuracy
                is high (coverage 79% in the simulation at 99/97/92% accuracy).
Var by storage: sum_h (S_h/S)^2 (1 - n_h/N_h) q_h (1 - q_h) sum_i s_i^2 / (sum_i s_i)^2, with the shrunk share
                q_h = (sum_i s_i y_i + 2 mean_h(s)) / (sum_i s_i + 4 mean_h(s)) (two average dams added each way, SHRINK_DAMS). Storage is
                concentrated in a few dams per stratum, so the plain residual variance often comes out near 0 when they
                all agree; the shrunk share keeps such strata from claiming certainty. Tested by simulation in
                test_scoring.py (coverage of the 95% interval).
When the variance is 0 because every answer agrees (p = 0 or 1), n_eff = the number of answered dams that were
sampled (not taken with certainty), so the interval still reflects sampling. If every answered dam is in the
certainty stratum, the estimate is exact and the interval collapses to the point.

Inputs : dam_audit/dam_audit_sheet.csv (answers), results/v2_dams.csv (population, strata, storage)
Outputs: results/v2_audit_results.csv (one row per sampled dam with its answers),
         results/v2_dams_score.json, results/v2_dams_score_by_stratum.csv,
         results/v2_dam_audit_flags.csv (dams answered N on either question: candidates for B7 fixes)
Options: --sheet PATH (answers from another file, e.g. a test sheet), --out DIR (write outputs elsewhere)
"""
import argparse
import math
from common import *

COLS = {"location": "dam_visible_Y_N_unsure", "snap": "correct_channel_Y_N_unsure"}
VALID = {"Y", "N", "UNSURE"}
Z = 1.959963984540054
SHRINK_DAMS = 2          # average dams added each way in the shrunk storage share q_h (variance only); 2 keeps the
                         # 95% interval's coverage >= 90% at every accuracy level simulated (test_scoring.py)


def normalise(v):
    v = "" if pd.isna(v) else str(v).strip().upper()
    return {"YES": "Y", "NO": "N", "U": "UNSURE"}.get(v, v)


def wilson(p, n, z=Z):
    if n is None or n <= 0 or not np.isfinite(n):
        return (p, p)
    d = 1 + z * z / n
    c = (p + z * z / (2 * n)) / d
    h = z * math.sqrt(max(p * (1 - p) / n + z * z / (4 * n * n), 0.0)) / d
    return (max(0.0, c - h), min(1.0, c + h))


def interval(p, var, qbar):
    """Wilson interval around p; qbar is the weighted shrunk share used for the effective sample size."""
    if var > 0 and 0 < qbar < 1:
        return wilson(p, qbar * (1 - qbar) / var)
    return (p, p)                      # only the certainty stratum answered: the estimate is exact


def estimate(sample, pop, col, unsure_as_no=False):
    """sample: one row per sampled dam with stratum, storage_weight_af and the answer column (normalised).
    pop: population table with stratum. Returns dict with count and storage estimates and CIs."""
    a = sample.copy()
    if unsure_as_no:
        a.loc[a[col] == "UNSURE", col] = "N"
    a = a[a[col].isin(["Y", "N"])]
    a["y"] = (a[col] == "Y").astype(float)
    Nh = pop.groupby("stratum").size()
    N = Nh.sum()
    g = a.groupby("stratum")
    nh, ph = g.size(), g.y.mean()
    missing = [h for h in Nh.index if h not in nh.index]
    if missing:
        raise ValueError(f"no answered dams in stratum {missing}: the stratum can't be weighted")
    # by count
    W = Nh / N
    p = float((W * ph).sum())
    var_terms, qbar_terms = [], []
    for h in Nh.index:
        n_, N_ = nh[h], Nh[h]
        fpc = 1 - n_ / N_
        q = (ph[h] * n_ + 1) / (n_ + 2)
        var_terms.append(0.0 if fpc <= 0 else W[h] ** 2 * fpc * q * (1 - q) / n_)
        qbar_terms.append(W[h] * (q if fpc > 0 else ph[h]))
    var = float(sum(var_terms))
    ci = interval(p, var, float(sum(qbar_terms)))
    # by storage: separate ratio estimator with the known storage S_h of each stratum
    Sh = pop.groupby("stratum").storage_weight_af.sum()
    S = float(Sh.sum())
    if S > 0:
        R, var_s, qbar_s = 0.0, 0.0, 0.0
        for h, d in a.groupby("stratum"):
            if Sh[h] <= 0:
                continue
            sd = d.storage_weight_af.sum()
            if sd <= 0:
                raise ValueError(f"stratum {h} holds storage but none of its answered dams does")
            Rh = (d.storage_weight_af * d.y).sum() / sd
            R += Sh[h] / S * Rh
            n_, N_ = len(d), Nh[h]
            fpc = 1 - n_ / N_
            if fpc > 0:
                sbar = d.storage_weight_af.mean()
                q = ((d.storage_weight_af * d.y).sum() + SHRINK_DAMS * sbar) / (sd + 2 * SHRINK_DAMS * sbar)
                var_s += (Sh[h] / S) ** 2 * fpc * q * (1 - q) * (d.storage_weight_af ** 2).sum() / sd ** 2
            else:
                q = Rh
            qbar_s += Sh[h] / S * q
        R = float(R)
        ci_s = interval(R, var_s, qbar_s)
    else:
        R, var_s, ci_s = float("nan"), float("nan"), (float("nan"), float("nan"))
    return {"n_answered": int(len(a)), "share_by_count": p, "ci95_by_count": list(ci), "se_by_count": math.sqrt(var),
            "share_by_storage": R, "ci95_by_storage": list(ci_s),
            "se_by_storage": math.sqrt(var_s) if np.isfinite(var_s) else float("nan"),
            "by_stratum": {h: {"N": int(Nh[h]), "n_answered": int(nh[h]), "share_Y": float(ph[h])} for h in Nh.index}}


def load(sheet_path):
    sheet = pd.read_csv(sheet_path, dtype={"IDS": str})
    pop = pd.read_csv(os.path.join(RES, "v2_dams.csv"), dtype={"IDS": str})
    s = sheet.merge(pop[["IDS", "storage_weight_af", "storage_af", "snap_class", "storage_class"]], on="IDS", how="left",
                    suffixes=("_sheet", ""))
    for m, c in COLS.items():
        s[c] = s[c].map(normalise)
    return s, pop


def check(s):
    """Problems that block scoring (returned as a list of strings)."""
    out = []
    for m, c in COLS.items():
        bad = s[~s[c].isin(VALID | {""})]
        if len(bad):
            out.append(f"{c}: unexpected values {sorted(bad[c].unique())} in {', '.join(bad.audit_id)}")
        blank = s[s[c] == ""]
        if len(blank):
            out.append(f"{c}: {len(blank)} of {len(s)} dams not answered yet ({', '.join(blank.audit_id.head(8))}"
                       + (", ..." if len(blank) > 8 else "") + ")")
    if s.storage_weight_af.isna().any():
        out.append("some sampled dams are missing from results/v2_dams.csv")
    return out


def score(s, pop):
    res = {"n_sampled": int(len(s)), "n_population": int(len(pop)),
           "storage_population_af": float(pop.storage_weight_af.sum())}
    for m, c in COLS.items():
        res[m] = {"answers": s[c].value_counts().to_dict(),
                  "unsure_excluded": estimate(s, pop, c),
                  "unsure_as_N": estimate(s, pop, c, unsure_as_no=True)}
    return res


def main(argv=None):
    ap = argparse.ArgumentParser()
    ap.add_argument("--sheet", default=os.path.join(VAL, "dam_audit", "dam_audit_sheet.csv"))
    ap.add_argument("--out", default=RES)
    args = ap.parse_args(argv)
    s, pop = load(args.sheet)
    problems = check(s)
    if problems:
        print("Can't score yet:\n  " + "\n  ".join(problems))
        return None
    res = score(s, pop)
    os.makedirs(args.out, exist_ok=True)
    keep = ["audit_id", "IDS", "dam_name", "stratum", "weight", "storage_af", "storage_weight_af", "snap_class",
            "storage_class", "snap_dist_m", COLS["location"], COLS["snap"], "note"]
    s[keep].to_csv(os.path.join(args.out, "v2_audit_results.csv"), index=False)
    flags = s[(s[COLS["location"]] == "N") | (s[COLS["snap"]] == "N")]
    flags[keep].to_csv(os.path.join(args.out, "v2_dam_audit_flags.csv"), index=False)
    rows = []
    for m in COLS:
        for h, d in res[m]["unsure_excluded"]["by_stratum"].items():
            rows.append(dict(measure=m, stratum=h, **d))
    pd.DataFrame(rows).to_csv(os.path.join(args.out, "v2_dams_score_by_stratum.csv"), index=False)
    with open(os.path.join(args.out, "v2_dams_score.json"), "w") as f:
        json.dump(res, f, indent=2)
    for m in COLS:
        e, c = res[m]["unsure_excluded"], res[m]["unsure_as_N"]
        print(f"{m:9s} by count   {e['share_by_count']:.1%} (95% CI {e['ci95_by_count'][0]:.1%} to {e['ci95_by_count'][1]:.1%})"
              f"   [unsure as N: {c['share_by_count']:.1%}]")
        print(f"{'':9s} by storage {e['share_by_storage']:.1%} (95% CI {e['ci95_by_storage'][0]:.1%} to {e['ci95_by_storage'][1]:.1%})"
              f"   [unsure as N: {c['share_by_storage']:.1%}]   answers {res[m]['answers']}")
    print(f"{len(flags)} dams answered N on at least one question -> {os.path.join(args.out, 'v2_dam_audit_flags.csv')}")
    return res


if __name__ == "__main__":
    main()
