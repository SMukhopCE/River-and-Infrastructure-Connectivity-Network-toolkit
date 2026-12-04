# Changelog

## [2.0.0] - 2026-12-04

Built and checked on the Colorado River Basin (CRB). The CRB data built with this version is Figshare version 7 (https://doi.org/10.6084/m9.figshare.11849157.v7).

### Fixed
- Edge length for edges between different levelpaths (across a confluence). `create_edges()` now sums the flowlines along the downstream route. Before, it summed flowlines by Hydroseq range on up to four levelpaths, which added flowlines upstream of the confluence on the receiving river and left out flowlines on intermediate rivers. In the CRB, 1,303 of 1,699 such edges change. Edges on one reach or one levelpath are unchanged.
- Main-stem chaining on levelpaths with no headwater flowline (`create_network()` step 5). Nodes in the middle of such a levelpath were skipped and could end up with no downstream edge, and the re-check of nodes with no outgoing edge never ran because it compared node names with matrix indices. 3 edges added in the CRB.
- Skip edges: a node no longer links past the next node downstream to a node further down (16 edges in the CRB).
- `driver_join_trib.R`, minor pass: COMIDs are compared as a set instead of element by element, which removes an R recycling warning. The CRB output is unchanged.
- `create_network()` no longer drops every terminal node when none needs removing.

### Added
- `find_divergence_edges()`: finds connections reachable only through a side channel (divergence), with the flowline where the side channel leaves.
- `create_network(approved_divergence = )`: adds the listed side-channel connections. `NULL` (default) adds none.
- `side_channel_route()`: approved pairs that need several side channels in a row are typed `divergence` and measured along that route.
- `main_path_next()`: adds the main-channel edge from the last node on a levelpath with no headwater, where the node was linked only through a side channel (4 edges in the CRB).
- `EDGE_TYPE` column in the edge list: `main` or `divergence`.
- `isolated_nodes` in the output of `create_network()`: nodes left with no edge. Nodes that lost their only downstream edge are added to `terminal_nodes`.
- `divergence_route()` and `create_edges(path = )`: side-channel edges are measured along the side channel.
- `tests/test_divergence_edges.R`.
- `vignettes/11849157/approved_divergence.csv`: the 100 side-channel pairs used for the CRB.
- Python scripts to export RICON to a GeoPackage or shapefiles (`Scripts/ricon_to_geopackage.py`, `Scripts/ricon_to_geospatial.py`).
- `validation/`: the scripts used to validate the CRB network (topology, edge length, side channels, gauge and dam placement, connectivity index), with a README. Point `RICON_DATA` at the CRB data to run them.

### Removed
- Edges that start on an NHD flowline with no downstream connection (14 in the CRB). Their FROM nodes are kept; nodes left without any edge are returned as `isolated_nodes`.

### Data (CRB, Figshare version 7)
- 3,155 edges (2,941 `main`, 214 `divergence`), 2,996 nodes (1,340 dams, 1,656 gauges), 62 terminal and 7 isolated nodes.
- Side-channel connections added after visual review (100 pairs in `approved_divergence.csv`).
- 39 gauges re-snapped to another NHDPlusV2 flowline, at their current USGS coordinates.
- 14 dams re-snapped, at their current NID coordinates; 4 dams removed: AZ00111 West Park (not visible on imagery), CO01265 Poso (the NID record is now outside the basin), CO02774 and CO02845 Shavano Valley #1 and #2 (no NHD flowline at the dams).
- `nid_df.csv` and `sites_df.csv` keep their names and hold the version 2 points; `node_changes.csv` lists every moved or removed node.
- New `QA_FLAG` column in `nid_df.csv` for 11 dams: `NO_NHD_FLOWLINE_AT_DAM`, `NO_NID_NO_GDAT`, `CHANNEL_UNSURE` or `RESNAPPED_WITH_DA062`.
- The edge list keeps the published (version 6) lengths in `EDGE_LENGTHKM_2020`.

## 2020 release (untagged)

Code that produced the RICON data published with Mukhopadhyay et al. (2020), *Scientific Data* 7:319 (Figshare versions 1 to 6).
