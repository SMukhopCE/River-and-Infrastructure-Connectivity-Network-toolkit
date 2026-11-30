"""
v1f_gage_review_add_areas.py -- B3b step 5: add the drainage-area recheck to the B4 review sheet without touching answers.

Adds (or refreshes) these columns in gage_review/gage_review.csv, matched on IDS, placed before the decision columns:
  usgs_total_km2, usgs_contrib_km2                USGS (NWIS) total and contributing drainage area
  ricon_err_total, ricon_class_total, ricon_err_contrib   NHDPlusV2 area at RICON's position vs each (interpolated, as in B3)
  best_err_total                                  the green (best nearby) reach vs the USGS total area
  nldi_ricon_km2, nldi_ricon_err_total            NLDI point delineation at RICON's snapped point
  nldi_ricon_comid                                the flowline NLDI reaches from RICON's point (blank if RICON's own)
  nldi_usgs_km2, nldi_usgs_err_total              NLDI point delineation at the USGS location
  nldi_usgs_comid, nldi_usgs_reach_name           the flowline NLDI reaches from the USGS location
  nldi_usgs_matches                               total / contributing only / neither (within 10%)
  ss_km2, ss_err_total, ss_note                   StreamStats at the USGS location (13 gauges sent; note if not usable)
Source: results/v1_gages_recheck.csv (v1d_gage_area_recheck.py). The sheet is read and written as text with the csv
module, so every existing cell keeps its exact characters; the script checks this against a backup given as argument 1
(it stops without writing if any existing cell would change) and refuses if the flagged set has changed.
The existing usgs_area_km2 / usgs_area_used / ricon_err / da_class columns are left as they are (Oct 3, "whichever
area matches better"); the walkthrough dialog shows the new columns instead.
"""
import csv
import sys
from common import *

SHEET = os.path.join(VAL, "gage_review", "gage_review.csv")
BACKUP = sys.argv[1] if len(sys.argv) > 1 else None
pct = lambda x: "" if pd.isna(x) else f"{x * 100:+.1f}%"
num = lambda x, d=1: "" if pd.isna(x) else f"{x:.{d}f}"
ID = lambda x: "" if pd.isna(x) else str(int(x))

r = pd.read_csv(os.path.join(RES, "v1_gages_recheck.csv"), dtype={"IDS": str}).set_index("IDS")
new = {}
for ids, x in r.iterrows():
    other = lambda c: "" if x.nldi_ricon_on_ricon_flowline else ID(c)
    ss_note = "" if pd.isna(x.ss_status) or x.ss_status == "ok" else x.ss_status
    if isinstance(x.ss_role, str) and x.ss_role.startswith("substitute"):
        ss_note = (ss_note + "; " if ss_note else "") + x.ss_role
    new[ids] = {
        "usgs_total_km2": num(x.drainage_area_km2), "usgs_contrib_km2": num(x.contributing_drainage_area_km2),
        "ricon_err_total": pct(x.interp_err_total), "ricon_class_total": x.interp_class_total if isinstance(x.interp_class_total, str) else "",
        "ricon_err_contrib": pct(x.interp_err_contrib), "best_err_total": pct(x.best_err_total),
        "nldi_ricon_km2": num(x.nldi_ricon_area_km2), "nldi_ricon_err_total": pct(x.nldi_ricon_err_total),
        "nldi_ricon_comid": other(x.nldi_ricon_comid),
        "nldi_usgs_km2": num(x.nldi_usgs_area_km2), "nldi_usgs_err_total": pct(x.nldi_usgs_err_total),
        "nldi_usgs_comid": ID(x.nldi_usgs_comid),
        "nldi_usgs_reach_name": "" if pd.isna(x.nldi_usgs_gnis) or x.nldi_usgs_gnis == "none" else x.nldi_usgs_gnis,
        "nldi_usgs_matches": x.nldi_usgs_matches,
        "ss_km2": num(x.ss_drnarea_km2), "ss_err_total": pct(x.ss_err_total), "ss_note": ss_note,
    }
NEW = list(next(iter(new.values())).keys())

with open(SHEET, newline="", encoding="utf-8") as f:
    rd = csv.DictReader(f)
    fields, rows = rd.fieldnames, list(rd)
old_fields = [c for c in fields if c not in NEW]
if {x["IDS"] for x in rows} != set(new):
    sys.exit("The flagged set differs from the sheet; newly flagged / no-longer-flagged rows need handling first.")
at = old_fields.index("decision_keep_resnap_drop")
out_fields = old_fields[:at] + NEW + old_fields[at:]
out = [{**{c: x[c] for c in old_fields}, **new[x["IDS"]]} for x in rows]

if BACKUP:
    with open(BACKUP, newline="", encoding="utf-8") as f:
        b = list(csv.DictReader(f))
    bad = [(i, c) for i, (x, y) in enumerate(zip(out, b)) for c in y if x.get(c) != y[c]]
    if len(b) != len(out) or bad:
        sys.exit(f"Existing cells would change: {bad[:10]} (rows {len(out)} vs {len(b)}); nothing written.")
with open(SHEET, "w", newline="", encoding="utf-8") as f:
    w = csv.DictWriter(f, fieldnames=out_fields)
    w.writeheader()
    w.writerows(out)
answered = sum(1 for x in out if x["decision_keep_resnap_drop"].strip())
print(f"{len(out)} rows, {len(NEW)} columns added before the decision columns; {answered} answered rows kept as they were")
