"""
Step B7 (v2 plan), Task 1: summarise Shana's gauge review (B4) and prepare the edits it implies.

Reads gage_review/gage_review.csv (decision_keep_resnap_drop = keep / re-snap / drop / unsure, resnap_to, note)
and results/v1_gages.csv, and reports:
  - decisions overall, by flag group (DA caution, side channel / SWIM branch, better reach), by DA class, and for
    the gauges whose USGS location moved more than 500 m;
  - how re-snap targets relate to the suggestions: the best-match reach ("green"), the SWIM reach, or another reach;
  - problems that block B7: missing or unknown decisions, a re-snap without a target, a target that isn't a
    flowline in the basin, a drop without a note.
Writes (only if there are no blocking problems):
  results/v1_gage_review_summary.json
  results/v1_gage_review_edits.csv : one row per re-snap or drop in the pending_edits.csv format
                                     (action resnap_node with NEW_COMID and the USGS coordinates in NEW_LONGITUDE /
                                     NEW_LATITUDE, Shana's rule of Oct 9; drop_node), status "proposed (B7)", for
                                     Shana to check before they are copied into validation/pending_edits.csv, where
                                     v2_build_inputs.py applies them.
Re-snap targets: a COMID, "green" or "best" (= best_comid), "SWIM" (= swim_comid), or a river name; a river name
can't be applied automatically and is listed as needing a COMID.
Options: --sheet PATH (another answers file, e.g. a test sheet), --out DIR.
"""
import argparse
import re
from common import *

DEC = "decision_keep_resnap_drop"
VALID = {"keep", "re-snap", "drop", "unsure"}


def normalise(v):
    v = "" if pd.isna(v) else str(v).strip().lower()
    return {"resnap": "re-snap", "re snap": "re-snap", "k": "keep", "d": "drop", "u": "unsure"}.get(v, v)


def resolve_target(r, comids):
    """(COMID or None, how) for a re-snap row."""
    t = "" if pd.isna(r.resnap_to) else str(r.resnap_to).strip()
    if not t:
        return None, "missing"
    tl = t.lower()
    if tl in ("green", "best", "best match", "best_comid"):
        return (int(r.best_comid), "best match") if pd.notna(r.best_comid) else (None, "no best match for this gauge")
    if tl == "swim":
        return (int(r.swim_comid), "SWIM") if pd.notna(r.swim_comid) and r.swim_comid > 0 else (None, "no SWIM COMID for this gauge")
    m = re.fullmatch(r"(?:comid\s*[=:]?\s*)?(\d{4,})", tl)
    if m:
        c = int(m.group(1))
        if c not in comids:
            return None, f"COMID {c} is not a basin flowline"
        how = "best match" if pd.notna(r.best_comid) and c == int(r.best_comid) else \
              "SWIM" if pd.notna(r.swim_comid) and c == int(r.swim_comid) else "other COMID"
        return c, how
    return None, f"river name '{t}': needs a COMID"


def summarise(sheet, gages, comids):
    s = sheet.copy()
    s[DEC] = s[DEC].map(normalise)
    extra = [c for c in ["da_class", "usgs_shift_m", "on_side_channel", "better_reach_found", "canal_or_ditch",
                         "usgs_lon", "usgs_lat"]
             if c not in s.columns]                       # the sheet already carries some of these
    s = s.merge(gages[["IDS"] + extra], on="IDS", how="left")
    s["group"] = np.select([s.flag_reasons.str.contains("DA caution", na=False),
                            s.flag_reasons.str.contains("side channel|SWIM on different branch|A4 re-snap", na=False),
                            s.flag_reasons.str.contains("better reach", na=False)],
                           ["DA caution", "side channel / SWIM branch", "better reach"], "other")
    problems = []
    unknown = s[~s[DEC].isin(VALID | {""})]
    if len(unknown):
        problems.append(f"unknown decisions {sorted(unknown[DEC].unique())} in {', '.join(unknown.review_id)}")
    blank = s[s[DEC] == ""]
    if len(blank):
        problems.append(f"{len(blank)} of {len(s)} gauges not answered yet")
    targets = []
    for r in s.itertuples():
        if r.decision_keep_resnap_drop == "re-snap":
            c, how = resolve_target(r, comids)
            targets.append((r.review_id, c, how))
            if c is None:
                problems.append(f"{r.review_id} ({r.IDS}) re-snap: {how}")
    drops = s[(s[DEC] == "drop") & (s.note.fillna("").str.strip() == "")]
    if len(drops):
        problems.append(f"drop without a note (say why): {', '.join(drops.review_id)}")
    t = pd.DataFrame(targets, columns=["review_id", "target_comid", "target_how"])
    s = s.merge(t, on="review_id", how="left")
    summ = {
        "n": int(len(s)),
        "decisions": s[DEC].replace("", "(blank)").value_counts().to_dict(),
        "by_group": pd.crosstab(s.group, s[DEC].replace("", "(blank)")).to_dict(orient="index"),
        "by_da_class": pd.crosstab(s.da_class, s[DEC].replace("", "(blank)")).to_dict(orient="index"),
        "usgs_moved_over_500m": s[s.usgs_shift_m > 500][DEC].replace("", "(blank)").value_counts().to_dict(),
        "resnap_targets": t.target_how.value_counts().to_dict() if len(t) else {},
        "problems": problems,
    }
    return s, summ


def edits(s):
    rows = []
    for r in s.itertuples():
        d = r.decision_keep_resnap_drop
        note = "" if pd.isna(r.note) else str(r.note).strip()
        if d == "re-snap" and pd.notna(r.target_comid):
            rows.append(dict(action="resnap_node", FROM_NODE=r.IDS, TO_NODE="", EDGE_LENGTHKM="",
                             reason=f"gauge review {r.review_id}: move from COMID {int(r.ricon_comid)} to COMID "
                                    f"{int(r.target_comid)} ({r.target_how})" + (f"; {note}" if note else ""),
                             decided="", status="proposed (B7)", NEW_COMID=int(r.target_comid),
                             NEW_LONGITUDE=r.usgs_lon if pd.notna(r.usgs_lon) else "",      # Shana, Oct 9: re-snapped
                             NEW_LATITUDE=r.usgs_lat if pd.notna(r.usgs_lat) else ""))     # gauges take USGS coords
        elif d == "drop":
            rows.append(dict(action="drop_node", FROM_NODE=r.IDS, TO_NODE="", EDGE_LENGTHKM="",
                             reason=f"gauge review {r.review_id}: {note}", decided="", status="proposed (B7)"))
    return pd.DataFrame(rows, columns=["action", "FROM_NODE", "TO_NODE", "EDGE_LENGTHKM", "reason", "decided", "status",
                                       "NEW_COMID", "NEW_LONGITUDE", "NEW_LATITUDE"])


def main(argv=None):
    ap = argparse.ArgumentParser()
    ap.add_argument("--sheet", default=os.path.join(VAL, "gage_review", "gage_review.csv"))
    ap.add_argument("--out", default=RES)
    args = ap.parse_args(argv)
    sheet = pd.read_csv(args.sheet, dtype={"IDS": str})
    gages = pd.read_csv(os.path.join(RES, "v1_gages.csv"), dtype={"IDS": str})
    comids = set(load_flowlines().COMID)
    s, summ = summarise(sheet, gages, comids)
    print(f"{summ['n']} gauges; decisions {summ['decisions']}")
    print("by flag group:", summ["by_group"])
    print("re-snap targets:", summ["resnap_targets"])
    if summ["problems"]:
        print("Can't finish yet:\n  " + "\n  ".join(summ["problems"]))
        return summ
    os.makedirs(args.out, exist_ok=True)
    e = edits(s)
    e.to_csv(os.path.join(args.out, "v1_gage_review_edits.csv"), index=False)
    with open(os.path.join(args.out, "v1_gage_review_summary.json"), "w") as f:
        json.dump(summ, f, indent=2, default=str)
    print(f"{len(e)} proposed edits ({e.action.value_counts().to_dict()}) -> {os.path.join(args.out, 'v1_gage_review_edits.csv')}")
    return summ


if __name__ == "__main__":
    main()
