# RICON v2 validation code (Colorado River Basin)

The scripts used to validate the CRB RICON network (Mukhopadhyay et al. 2020, *Scientific Data* 7:319) and to build
and check the v2 network. Only code and two small reference tables are here; the data stays outside the repository.

## Folders

| Folder | What it holds |
|---|---|
| `scripts/` | Python checks. `common.py` has the paths and loaders. Phase A (edges, lengths, topology, DCI): `v0_setup.py`, `v3*.py`, `v5*.py`. Gauge checks: `v1*.py`. Dam checks: `v2_dams*.py`. Building the v2 inputs: `snap_points.py`, `v2_build_inputs.py`. Tests: `test_build_inputs.py`, `test_scoring.py`, `v5_test_dci.py`. Helpers: `shp_reader.py`, `gpkg_writer.py`. |
| `fetch/` | Download the reference data (NID, USGS sites, SWIM, GDAT, GDW, NLDI and StreamStats basins) and keep only the CRB subsets, in `$RICON_DATA/validation/00_reference/`. |
| `trial/` | Network runs with `create_network()` and their checks: `run_dryrun.R` + `check_dryrun.py`, `run_trial.R`, `run_final_1c_v2.R` (the final CRB v2 network), `a8_check.py` (re-runs the Phase A checks on a run), `compare_*.py`, `side_length_compare.py`. |
| `conus/scripts/` | CONUS pilot runs and checks (HydroShare RICON CONUS data). |
| `divergence_review/expected_divergence_pairs.csv`, `trial/side_length_compare.csv` | Reference tables read by `tests/test_divergence_edges.R`. |

## Where the data goes: `RICON_DATA`

All scripts find the data through one environment variable, `RICON_DATA`: the CRB data folder, laid out as below.
The validation checks the network published as Figshare version 6 (https://doi.org/10.6084/m9.figshare.11849157.v6),
so its files come from that version, not from version 7:

```
$RICON_DATA/
  EdgeList.csv
  Draingage_area_CO/CombinedPtsInfo.csv, terminal_nodes.csv
  shapefiles_ricon_crb/linked_nhdflowlines.shp (.shx, .dbf, .prj)
  validation/            working folder, created by the scripts
    00_reference/        CRB subsets of the reference data (fetch/), with manifest.csv
    results/             Phase A and gauge/dam check outputs
    trial/               network runs (one folder per run)
    v1_inputs/           nid_df.csv, sites_df.csv: the 2020 point inputs (see below; you add these)
    v2_inputs/           nid_df_v2.csv, sites_df_v2.csv (scripts/v2_build_inputs.py)
    pending_edits.csv, review sheets (divergence_review/, gage_review/, dam_audit/, ...)
```

Default: `validation/data/` in this repository (git-ignored). To use the Figshare files:

1. Download the files of Figshare **version 6** (link above; version 7 no longer has `EdgeList.csv`,
   `CombinedPtsInfo.csv` or `shapefiles_ricon_crb.7z`) into a folder, e.g. `~/ricon_crb/`, unzip
   `shapefiles_ricon_crb.7z` there and move `CombinedPtsInfo.csv` and `terminal_nodes.csv` into
   `Draingage_area_CO/`, so that the layout matches the tree above (or use `validation/data/`).
2. Point the scripts at it: `export RICON_DATA=~/ricon_crb` (R scripts read the same variable).
3. Put the 2020 point inputs in `$RICON_DATA/validation/v1_inputs/` (next section).
4. `NHD_data.RData` is read from `vignettes/11849157/` of this repository. It is git-ignored (218 MB): download it
   from Figshare into that folder. The `nid_df.csv` and `sites_df.csv` in `vignettes/11849157/` are the v2 points
   (version 7); the validation scripts don't use them.

### The 2020 point inputs: `v1_inputs/`

`scripts/v2_build_inputs.py` builds the v2 inputs by applying the approved edits (`pending_edits.csv`) to the 2020
`nid_df.csv` (1,344 dams) and `sites_df.csv` (1,656 gauges). `scripts/snap_points.py` checks its snap against the
same files, and `trial/run_trial.R` and `trial/run_dryrun.R` read them unless given an inputs folder. They are read
from `$RICON_DATA/validation/v1_inputs/`.

Source: Figshare item 11849157, version 6 (https://doi.org/10.6084/m9.figshare.11849157.v6, January 24, 2022).
Download `nid_df.csv` and `sites_df.csv` from that version, not from the latest one: version 7 has files with the
same names that hold the v2 points. Version 5 has the same two files, as does this repository at commit c6563b1
(`git show c6563b1:vignettes/11849157/nid_df.csv`). Check them before running:

| File | Bytes | MD5 |
|---|---:|---|
| `nid_df.csv` | 257,213 | `c7cc53fd274c68c1d0e014602593b2a9` |
| `sites_df.csv` | 404,050 | `7d9266fe840cd89f567f8281723be3af` |

These are the `computed_md5` values Figshare lists for both files in versions 5 and 6
(https://api.figshare.com/v2/articles/11849157/versions/6). `md5sum nid_df.csv sites_df.csv` on Linux,
`md5 nid_df.csv sites_df.csv` on macOS.

Optional overrides for re-running Phase A on another edge list without touching `results/`:
`RICON_EDGES_CSV`, `RICON_NODES_CSV`, `RICON_TERM_CSV`, `RICON_RES` (see `scripts/common.py`).
Paths in docstrings such as `validation/results/` mean `$RICON_DATA/validation/results/`.

Python 3 with pandas and numpy (plus shapely, pyproj, matplotlib, geopandas, rasterio for some scripts);
R with dplyr, stringr, reshape2, sf.

## Commands

```bash
export RICON_DATA=~/ricon_crb

# Phase A checks on the published v1 edge list (under a minute); outputs in $RICON_DATA/validation/results/
cd validation/scripts
python3 v0_setup.py && python3 v3_edges.py && python3 v3b_replicate_ricon_length.py && python3 v3c_length_mechanism.py \
  && python3 v3e_adjacency.py && python3 v3f_finalize.py && python3 v5_dci.py && python3 v5_test_dci.py

# Side-channel test (from vignettes/)
cd vignettes && Rscript -e 'source("../tests/test_divergence_edges.R")'

# Final CRB v2 network (about 25 min); needs $RICON_DATA/validation/v2_inputs/ and vignettes/11849157/NHD_data.RData
mkdir -p $RICON_DATA/validation/trial/final_1c_v2 && cd $RICON_DATA/validation/trial/final_1c_v2
Rscript <repo>/validation/trial/run_final_1c_v2.R
python3 <repo>/validation/trial/a8_check.py _final_1c_v2 $RICON_DATA/validation/v2_inputs
```

Expected for the final network: 3,155 edges (2,941 main + 214 divergence), 62 terminal nodes, 7 isolated nodes;
Glen Canyon (Point.820) to Hoover (Point.339) 592.939 km over 10 edges; Point.1 to Point.5 2.109 km.
`a8_check.py` compares against the October 2026 dry run and the 94 pairs of the first side-channel review, so 6 of
its 16 checks fail by design on the final network (10 of 16 pass).

Scripts that rebuild a review package (`v3g_spotcheck.py`, `v3h_divergence_review.py`, `v3i_*`, `v3j_*`,
`v1b_gage_review.py`, `v2_dams_sample.py`) overwrite the review sheet in the data folder; don't run them on a
sheet that has answers.
