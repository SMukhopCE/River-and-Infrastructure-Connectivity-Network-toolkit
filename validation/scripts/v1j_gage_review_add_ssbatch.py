"""
v1j_gage_review_add_ssbatch.py -- add the StreamStats Batch Processor results to the B4 review sheet without touching answers.

Shana's choice (Oct 19, option 1): add the batch areas now, labelled with what each basin is good for, and refresh them
when corrected points come back. Adds (or refreshes) these columns in gage_review/gage_review.csv, matched on review_id,
placed before the decision columns:
  ssb_km2        StreamStats Batch Processor drainage area at the submitted point (DRNAREA, else the polygon area)
  ssb_err_total  its error against the USGS total area
  ssb_screen     what the batch basin can be used for (read this before the area):
                   matches USGS (within 10% of total or contributing)
                   batch snap error: point on a gully or side channel, don't use the area
                   different stream from NLDI at the USGS point: look at the map
                   same basin as NLDI at the USGS point, but not USGS
                   partial overlap with NLDI at the USGS point: look at the map
                   exclusion zone: StreamStats says delineation not allowed, don't use the area
                   canal or ditch: area not meaningful
                   not submitted (no StreamStats stream cell within 120 m)
                 plus a note where a corrected point exists or the USGS location looks off
  ssb_map        the check map that shows this gauge (streamstats_batch/<ST>_results_check.png), blank if none
Sources: results/v1_gages_ssbatch.csv (v1g), results/v1_gages_ssbatch_screen.csv (v1i). The sheet is read and written as
text with the csv module; the script compares every existing cell outside the four ssb_* columns (which it refreshes)
with a backup given as argument 1 and stops without writing if any would change.
"""
import csv
import sys
from common import *

SHEET = os.path.join(VAL, "gage_review", "gage_review.csv")
BACKUP = sys.argv[1] if len(sys.argv) > 1 else None
pct = lambda x: "" if pd.isna(x) else f"{x * 100:+.1f}%"
num = lambda x, d=1: "" if pd.isna(x) else f"{x:.{d}f}"

s = pd.read_csv(os.path.join(RES, "v1_gages_ssbatch.csv"))
sc = pd.read_csv(os.path.join(RES, "v1_gages_ssbatch_screen.csv"))[["review_id", "snap_screen"]]
s = s.merge(sc, on="review_id", how="left").set_index("review_id")
NOTES = {  # Oct 17 CO corrections (v1h); when the correction result is in v1g's table, the note says so instead
    "GR005": "corrected point built (CO corrections zip), not yet run",
    "GR024": "corrected point built (CO corrections zip), not yet run",
    "GR088": "corrected point built (CO corrections zip), not yet run",
    "GR015": "no stream within about 440 m drains more than 2.7 km2: USGS location probably off",
}

with open(SHEET, newline="", encoding="utf-8") as f:
    rd = csv.DictReader(f)
    fields, rows = rd.fieldnames, list(rd)
site_type = {x["review_id"]: x["site_type"] for x in rows}

new = {}
for rid, x in s.iterrows():
    submitted = not str(x.status).startswith("not submitted")
    if not submitted:
        lab = "not submitted (no StreamStats stream cell within 120 m)"
    elif "not allowed" in str(x.WarningMsg):
        lab = "exclusion zone: StreamStats says delineation not allowed, don't use the area"
    elif site_type.get(rid) in ("ST-CA", "ST-DCH"):
        lab = "canal or ditch: area not meaningful"
    elif x.snap_screen == "matches USGS":
        lab = "matches USGS"
    elif x.snap_screen == "same basin as NLDI at USGS":
        lab = "same basin as NLDI at the USGS point, but not USGS"
    elif x.snap_screen == "check map":
        lab = "partial overlap with NLDI at the USGS point: look at the map"
    elif x.snap_screen == "check map: likely other stream":
        tiny = (x.bp_area_km2 < 0.1 * x.drainage_area_km2) and (x.bp_area_km2 < 0.1 * x.nldi_usgs_area_km2)
        lab = ("batch snap error: point on a gully or side channel, don't use the area" if tiny else
               "different stream from NLDI at the USGS point: look at the map")
    else:
        lab = str(x.snap_screen)
    if "corrected" in x and str(x.corrected) == "True":
        lab += (f"; corrected point ({x.result_file}); first batch point gave {num(x.first_bp_area_km2)} km2")
    elif rid in NOTES:
        lab += "; " + NOTES[rid]
    on_map = submitted and lab.split(";")[0] != "matches USGS" and x.state != "CA"
    new[rid] = {"ssb_km2": num(x.bp_area_km2) if submitted else "", "ssb_err_total": pct(x.bp_err_usgs_total),
                "ssb_screen": lab, "ssb_map": f"streamstats_batch/{x.state}_results_check.png" if on_map else ""}
NEW = ["ssb_km2", "ssb_err_total", "ssb_screen", "ssb_map"]

old_fields = [c for c in fields if c not in NEW]
if {x["review_id"] for x in rows} != set(new):
    sys.exit("The batch results and the sheet cover different gauges; nothing written.")
at = old_fields.index("decision_keep_resnap_drop")
out_fields = old_fields[:at] + NEW + old_fields[at:]
out = [{**{c: x[c] for c in old_fields}, **new[x["review_id"]]} for x in rows]

if BACKUP:
    with open(BACKUP, newline="", encoding="utf-8") as f:
        b = list(csv.DictReader(f))
    bad = [(i, c) for i, (x, y) in enumerate(zip(out, b)) for c in y if c not in NEW and x.get(c) != y[c]]
    if len(b) != len(out) or bad:
        sys.exit(f"Existing cells would change: {bad[:10]} (rows {len(out)} vs {len(b)}); nothing written.")
else:
    sys.exit("Give the backup of gage_review.csv as argument 1.")
with open(SHEET, "w", newline="", encoding="utf-8") as f:
    w = csv.DictWriter(f, fieldnames=out_fields)
    w.writeheader()
    w.writerows(out)
answered = sum(1 for x in out if x["decision_keep_resnap_drop"].strip())
print(f"{len(out)} rows, {len(NEW)} columns added before the decision columns; {answered} answered rows kept as they were")
print(pd.Series([v["ssb_screen"].split(";")[0] for v in new.values()]).value_counts().to_string())
