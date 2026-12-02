"""
common.py -- shared paths and loaders for the RICON validation scripts.

Pure Python + pandas/numpy. Reads the RICON CRB data; never modifies the published files.

Where the data lives: one setting, the environment variable RICON_DATA (see validation/README.md).
It names the CRB data folder, laid out as published on Figshare:
    $RICON_DATA/EdgeList.csv
    $RICON_DATA/Draingage_area_CO/CombinedPtsInfo.csv, terminal_nodes.csv
    $RICON_DATA/shapefiles_ricon_crb/linked_nhdflowlines.shp (.dbf, .shx, .prj)
plus a working folder $RICON_DATA/validation/ for everything the validation reads or writes besides those:
reference subsets (00_reference/, from fetch/), review sheets, pending_edits.csv, the 2020 point inputs (v1_inputs/),
v2_inputs/, trial runs and results/. Default: validation/data/ inside the toolkit repository (git-ignored).
"""
import os, struct, json
import pandas as pd
import numpy as np

HERE = os.path.dirname(os.path.abspath(__file__))     # validation/scripts (code)
CODE = os.path.dirname(HERE)                          # validation/ in the toolkit repository (code)
TOOLKIT = os.path.dirname(CODE)                       # the toolkit repository (Scripts/, vignettes/)
ROOT = os.path.abspath(os.environ.get("RICON_DATA", os.path.join(CODE, "data")))   # CRB data folder
VAL = os.path.join(ROOT, "validation")                # working folder (data, review sheets, results)
RES = os.path.join(VAL, "results")
V1_IN = os.path.join(VAL, "v1_inputs")                # the 2020 point inputs nid_df.csv, sites_df.csv (README.md)

EDGES_CSV = os.path.join(ROOT, "EdgeList.csv")
NODES_CSV = os.path.join(ROOT, "Draingage_area_CO", "CombinedPtsInfo.csv")
TERM_CSV = os.path.join(ROOT, "Draingage_area_CO", "terminal_nodes.csv")

# Optional overrides, used to re-run the Phase A checks on a new edge list (step A8) without touching
# $RICON_DATA/validation/results/: RICON_EDGES_CSV, RICON_NODES_CSV, RICON_TERM_CSV, RICON_RES.
# Defaults are the published v1 files.
EDGES_CSV = os.environ.get("RICON_EDGES_CSV", EDGES_CSV)
NODES_CSV = os.environ.get("RICON_NODES_CSV", NODES_CSV)
TERM_CSV = os.environ.get("RICON_TERM_CSV", TERM_CSV)
RES = os.environ.get("RICON_RES", RES)
if not os.path.isfile(os.path.join(ROOT, "EdgeList.csv")):
    import sys
    print(f"common.py: no EdgeList.csv in {ROOT}; set RICON_DATA to the CRB data folder (validation/README.md)",
          file=sys.stderr)
os.makedirs(RES, exist_ok=True)
FL_DBF = os.path.join(ROOT, "shapefiles_ricon_crb", "linked_nhdflowlines.dbf")
FL_SHP = os.path.join(ROOT, "shapefiles_ricon_crb", "linked_nhdflowlines.shp")
CACHE = os.path.join(VAL, "results", "flowline_attrs.csv")   # always from results/, also under RICON_RES

# Truncated DBF name -> NHDPlusV2 attribute name
FIELD_MAP = {
    "ComID": "COMID", "Hydrs": "HYDROSEQ", "DnHyd": "DNHYDROSEQ",
    "DnMnH": "DNMINORHYD", "UpHyd": "UPHYDROSEQ", "Dvrgn": "DIVERGENCE",
    "Pthln": "PATHLENGTH", "LngKM": "LENGTHKM", "LngthKM_x": "LENGTHKM_X",
    "LngthKM_y": "LENGTHKM_Y", "TDASK": "TOTDASQKM", "ArSKM": "AREASQKM",
    "TrmnP": "TERMINALPA", "TrmnF": "TERMINALFL", "StrtF": "STARTFLAG",
    "LvlPI": "LEVELPATHI", "UpLvP": "UPLEVELPAT", "DnLvP": "DNLEVELPAT",
    "DnLvl": "DNLEVEL", "DnDrC": "DNDRAINCOU", "FrmNd": "FROMNODE",
    "ToNod": "TONODE", "StrmO": "STREAMORDE", "ArblS": "ARBOLATESU",
    "GNIS_Nm_x": "GNIS_NAME", "FTYPE_x": "FTYPE", "FLOWDIR_x": "FLOWDIR",
    "IDS": "PT_IDS",
}


def read_dbf_columns(path, wanted):
    """Fast streaming read of selected DBF columns (by byte offset)."""
    with open(path, "rb") as f:
        hdr = f.read(32)
        n = struct.unpack("<I", hdr[4:8])[0]
        hsize = struct.unpack("<H", hdr[8:10])[0]
        rsize = struct.unpack("<H", hdr[10:12])[0]
        fields, off = [], 1
        for _ in range((hsize - 33) // 32):
            fd = f.read(32)
            name = fd[:11].split(b"\0")[0].decode()
            ftype, ln, dec = chr(fd[11]), fd[16], fd[17]
            fields.append((name, ftype, ln, dec, off)); off += ln
        sel = [fd for fd in fields if fd[0] in wanted]
        cols = {fd[0]: [] for fd in sel}
        f.seek(hsize)
        for _ in range(n):
            raw = f.read(rsize)
            if len(raw) < rsize:
                break
            if raw[:1] == b"*":
                continue
            for name, ftype, ln, dec, o in sel:
                cols[name].append(raw[o:o + ln].decode("utf-8", "replace").strip())
    df = pd.DataFrame(cols)
    for name, ftype, ln, dec, o in sel:
        if ftype in "NF":
            df[name] = pd.to_numeric(df[name].replace("", np.nan), errors="coerce")
    return df, n


def load_flowlines():
    return pd.read_csv(CACHE)


def load_nodes():
    n = pd.read_csv(NODES_CSV)
    return n


def load_edges():
    return pd.read_csv(EDGES_CSV)


def dump_json(obj, name):
    with open(os.path.join(RES, name), "w") as f:
        json.dump(obj, f, indent=2, default=lambda o: o.item() if hasattr(o, "item") else str(o))
