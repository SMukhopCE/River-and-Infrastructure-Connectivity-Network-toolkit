"""Task 5.3: export small sub-basins (segment graph + Python DCI) for the riverconn cross-check."""
import io, contextlib
with contextlib.redirect_stdout(io.StringIO()):
    import v5_dci as v
from common import *
OUT = os.path.join(VAL, "riverconn_check")
seg_len, seg_tp, barriers, outlet = v.build_segments(v.DAMS_ALL)
by = {}
for s, t in seg_tp.items(): by.setdefault(t, []).append(s)
cands = []
for t, segs in by.items():
    S = set(segs)
    b = [(u, d, i) for u, d, i in barriers if u in S and d in S and u != d]
    if 3 <= len(b) <= 12 and len(b) == len(segs) - 1 and len({(u, d) for u, d, _ in b}) == len(b):
        cands.append((t, len(b), len(segs)))
cands = sorted(cands, key=lambda x: -x[1])[:3]
rows = []
for t, nb, ns in cands:
    segs = by[t]; S = set(segs)
    name = {s: f"S{i+1}" for i, s in enumerate(segs)}
    pd.DataFrame({"seg_id": [name[s] for s in segs], "length_km": [seg_len[s] for s in segs],
                  "is_outlet": [s == outlet[t] for s in segs]}).to_csv(os.path.join(OUT, f"segments_{t}.csv"), index=False)
    pd.DataFrame([{"up_seg": name[u], "down_seg": name[d], "dam_id": i} for u, d, i in barriers if u in S and d in S and u != d]
                 ).to_csv(os.path.join(OUT, f"barriers_{t}.csv"), index=False)
    for p in (0.0, 0.5):
        a, b, L = v.dci(seg_len, segs, barriers, outlet[t], p)
        rows.append(dict(basin=t, n_segments=ns, n_dams=nb, passability=p, python_DCI_p=round(a, 8), python_DCI_d=round(b, 8)))
pd.DataFrame(rows).to_csv(os.path.join(OUT, "python_dci_values.csv"), index=False)
print(pd.DataFrame(rows).to_string())
