# Overview

Contains vignettes and functions for creating River and Infrastructure Connectivity Network (RICON) data base.  To access the latest version of the dataset for the Colorado River Basin, please visit 
https://figshare.com/articles/River_and_Infrastructure_Connectivity_Network_RICON_/11849157  

River and Infrastructure Connectivity Network (RICON) – shows the dependency between streamgages and reservoirs as a concise edge list for the Colorado River Basin (CRB). The RICON dataset provides (1) a complete list of edges for the unidirectional network connecting streamgages, reservoirs and NHDPlusflowline features for CRB and (2) attributes of all nodes (reservoirs and streamgages) including their geospatial locations, unique identifiers, immediate upstream and downstream nodes, etc. The RICON data archive available at figshare contains the dataset tables in comma-separated values (CSV) format. Input files are 'sites_df.csv', 'nid_df.csv' and 'NHD_data.RData'. Output file is 'Edge_List.csv' 

## What's new in v2.0.0

Version 2.0.0 fixes the length of edges that cross a confluence, adds side-channel connections, removes a few spurious edges, and fixes the main-stem chaining on rivers that start at a split. The changes come from a validation of the Colorado River Basin (CRB) network against NHDPlusV2, USGS gauge records, the National Inventory of Dams, two global dam datasets ([Global Dam Watch v1.0](https://doi.org/10.1038/s41597-024-03752-9), Lehner et al., 2024; [Global Dam Tracker v1](https://doi.org/10.1038/s41597-023-02008-2), Zhang & Gu, 2023) and satellite imagery. If you used `EDGE_LENGTHKM` from an earlier version, please read the [release notes](https://github.com/SMukhopCE/River-and-Infrastructure-Connectivity-Network-toolkit/releases/tag/v2.0.0).

- **Edge lengths** are now measured along the downstream route. Before, edges between a tributary and a mainstem could include flowlines upstream of the confluence or leave out flowlines on a third river. Edges that stay on one river are unchanged.
- **Side-channel connections.** Where a river splits, a dam or gauge can be reachable only through the side channel. `create_network()` takes these connections through the new `approved_divergence` argument, and each edge has an `EDGE_TYPE` (`main` or `divergence`). Side-channel edges are measured along the side channel, including routes that need several side channels in a row.
- **Main-stem chaining.** On rivers whose top reach starts at a split (no headwater), nodes in the middle could lose their downstream edge or be skipped. They are now linked to the next node along the main channel.
- **Removed:** edges that skip over an intermediate node, and edges that start on an NHD flowline with no downstream connection. Nodes left without any edge are returned as `isolated_nodes`; nodes that lost their only downstream edge are listed in `terminal_nodes`.
- **Data:** the CRB data on Figshare (version 7) is built with this version. It also corrects the placement of 39 gauges and 14 dams and removes 4 dams, after a review against USGS and NID records and satellite imagery. The CONUS data on HydroShare was built with the 2020 code; it is being re-run with v2.0.0 and will be published as a new version.
- **Published lengths kept:** the version 7 edge list has the 2020 values in `EDGE_LENGTHKM_2020`, next to the corrected `EDGE_LENGTHKM`, so earlier results can be compared.
- **Validation:** the scripts are in [`validation/`](validation/), with how to re-run them; the checks and their results are summarised in the [release notes](https://github.com/SMukhopCE/River-and-Infrastructure-Connectivity-Network-toolkit/releases/tag/v2.0.0).

Code changes and validation scripts in v2.0.0 were drafted with Claude (Anthropic) and reviewed by the author.

Please see "vignettes/dataprep_CRB.Rmd" for input data preparation. The input data already is available as a part of RICON dataset for Colorado River Basin. 

Using the following steps one can reproduce the River and Infrastructure Connectivity Network (RICON) dataset for the Colorado River Basin :  


## Download RICON data : 
Once you have downloaded the  [RICON](https://figshare.com/articles/dataset/River_and_Infrastructure_Connectivity_Network_RICON_/11849157) data in your local directory, you have the following files :  
1. nid_df.csv (new column in v2: `QA_FLAG`), 2. sites_df.csv, 3. NHD_data.RData, 4. approved_divergence.csv (new in v2: the side-channel connections approved after visual review), 5. Edge_List.csv (new columns in v2: `EDGE_TYPE`, `EDGE_LENGTHKM_2020`) and 6. node_changes.csv (new in v2: every dam and gauge moved or removed since version 6, with the old and new flowline) 

The input data set already contains all the information necessary to create the edge list of dams and streamgages for Colorado River Basin. Please update "ricon_data_path" argument before running each code chunk in the demo file. Data files must be downloaded from figshare and saved in a local directory. 

```{r load ricon data, echo=TRUE, eval=TRUE}
nid_df <- read.csv(paste0(ricon_data_path,"nid_df.csv"),stringsAsFactors = F)
sites_df <- read.csv(paste0(ricon_data_path,"sites_df.csv"),stringsAsFactors = F)
approved <- read.csv(paste0(ricon_data_path, "approved_divergence.csv"), stringsAsFactors = F)

load(paste0(ricon_data_path,"NHD_data.RData"))

# For comparison 
edge_list_ricon <- read.csv(paste0(ricon_data_path,"Edge_List.csv"),stringsAsFactors = F)

```

`approved_divergence.csv` is also in the repository, in `vignettes/11849157/`. In version 7, `nid_df.csv` and `sites_df.csv` keep their names and hold the version 2 points.

##  Check input data sets : 
The point data must have these attributes : (i) "IDS", (ii) "NAME", (iii) "LONGITUDE", (iv) "LATITUDE", (v)"NEAREST_LINE_ID", (vi) "COMID", (vii) "ARBOLATESU", (viii)      "SNAP_DIST", (ix) "DISTFROMNODE", (x) "DISTTONODE", (xi) "DIST_FROMHWKM", (xii)  "GEOMETRY", (xiii) "POINTTYPE". "IDS" are the unique identifier for each point and  should be of character class. "NAME" is the "STATION_NAME" and "DAM NAME" of respective selected points, though this can be updated by users to any character. "DISTFROMNODE" and "DISTTONODE"  are distances, in meters, from starting nodes and terminal nodes of each NHDFlowline onto which a point is snapped. "NEAREST_LINE_ID" is the "COMID" of the nearest NHDFlowline (same as "COMID"), *__always measured along the flowline__*. "SNAP_DIST" is the distance in meter, by which true location of the points needed to be adjusted to make them perfectly intersect the nearest nhdflowline. "ARBOLATESU" is another [NHDPlusV2](https://www.epa.gov/waterdata/get-nhdplus-national-hydrography-dataset-plus-data#v2datamap) attribute that is defined, for each NHDFlowline as the summation of its own length and lengths of every upstream features. "DIST_FROMHWKM" is ARBOLATESU minus DISTTONODE (converted to km). ArbolateSum is the total length of all flowlines upstream of a reach, including every tributary, so DIST_FROMHWKM orders points along one river and gives correct differences within a reach. It is not the distance from a headwater along a single path. Geographical locations of each point is stored as LONGITUDE and LATITUDE (in degrees). The "GEOMETRY" column contains the planar coordinates (saved as characters) of each point that is used to for all distance calculations discussed before. For Colorado River Basin, UTM zone 12 is used when projecting the points to planar coordinates. 

NHD_data.RData contains NHDPlusV2 data used in the analysis, combined for water resources regions 14 and 15. 
Before proceeding with network creation, let’s look at the data.
```{r}
head(nid_df) 
#>       IDS                     NAME LONGITUDE LATITUDE NEAREST_LINE_ID   COMID
#> 1 Point.1           CO00361 BARREN -107.9522  39.0399         3230589 3230589
#> 2 Point.2 CO00641 UPPER HOTEL LAKE -107.9588  39.0499         3230397 3230397
#> 3 Point.3     CO00634 TWIN LAKE #1 -107.8422  39.0649         3230613 3230613
#> 4 Point.4      CO00334 ARCH SLOUGH -107.9755  39.0449         3230597 3230597
#> 5 Point.5   CO00331 ALEXANDER LAKE -107.9755  39.0383         3230577 3230577
#> 6 Point.6          CO00665 SAWMILL -106.0588  39.4733         1314643 1314643
#>   ARBOLATESU SNAP_DIST DISTFROMNODE DISTTONODE DIST_FROMHWKM
#> 1      0.744 133.81255     186.6774   562.9378     0.1810622
#> 2      3.209 131.67295     103.1490   451.1597     2.7578403
#> 3      0.939  52.88639     197.5622   128.1986     0.8108014
#> 4      0.603 138.94570     480.1914   129.1254     0.4738746
#> 5      8.743  83.45528      45.3045   948.7204     7.7942796
#> 6      5.476  95.59380    3971.3790  1534.9318     3.9410682
#>                                GEOMETRY POINTTYPE
#> 1 c(763751.486600966, 4325498.30305245)       dam
#> 2 c(763299.763531855, 4326654.90331456)       dam
#> 3 c(773230.747418582, 4328777.51969633)       dam
#> 4   c(761786.0943976, 4325977.70804057)       dam
#> 5 c(761795.097034096, 4325298.60253278)       dam
#> 6 c(925010.291645439, 4380990.26819213)       dam

head(sites_df)  
#>              IDS                                                        NAME
#> 1 Point.09010500 09010500 COLORADO RIVER BELOW BAKER GULCH NR GRAND LAKE, CO
#> 2 Point.09010501            09010501 COLO R BL BAKER GUL PLUS GRAND R D COLO
#> 3 Point.09010600                    09010600 ONAHU CREEK NEAR GRAND LAKE, CO
#> 4 Point.09011000                09011000 COLORADO RIVER NEAR GRAND LAKE, CO.
#> 5 Point.09011500   09011500 L COLUMBINE C AB SHADOW MTN LK, AT GRAND LK, CO.
#> 6 Point.09012400              09012400 TONAHUTU CREEK NEAR GRAND LAKE, COLO.
#>   LONGITUDE LATITUDE NEAREST_LINE_ID   COMID ARBOLATESU    SNAP_DIST
#> 1 -105.8570 40.32567         1234461 1234461     96.025 2.957439e-05
#> 2 -105.8570 40.32567         1234461 1234461     96.025 2.937379e-05
#> 3 -105.8448 40.32145         1234011 1234011     11.814 3.352742e-04
#> 4 -105.8576 40.21880         1234087 1234087    148.407 3.588026e-06
#> 5 -105.8339 40.25208         1234483 1234483      2.538 1.871722e-05
#> 6 -105.8195 40.26866         1234039 1234039     17.734 2.707803e-06
#>   DISTFROMNODE DISTTONODE DIST_FROMHWKM                              GEOMETRY
#> 1     110.6035 4734.02955     91.290970 c(937009.076588949, 4476615.67601351)
#> 2     110.7828 4733.85028     91.291150 c(937009.101223712, 4476615.49843755)
#> 3    7874.3745 3735.17458      8.078825 c(938076.500295248, 4476207.98145532)
#> 4    1305.9727  101.67942    148.305321 c(937644.012012138, 4464742.30066102)
#> 5    1604.7658  326.59674      2.211403 c(939446.566163658, 4468556.41768432)
#> 6    9260.2575   56.06928     17.677931  c(940570.18881963, 4470470.12967801)
#>   POINTTYPE
#> 1      gage
#> 2      gage
#> 3      gage
#> 4      gage
#> 5      gage
#> 6      gage
```
## Create network for Colorado River Basin 

Because of the recursive nature of network traversal,  it may take a long time to run this part, depending on the size of input data. 

```{r create network, echo=TRUE, eval=FALSE, include=TRUE}
# about 20 to 30 min, depending on the machine
tic()
result <- create_network(points = list(dams = nid_df, sites = sites_df),
                         nodes = NULL,
                         NHDdata = list(flowlines = PlusFlowlineVAA,
                                        flownodes = PlusFlow),
                         Flowline.df = NULL,
                         approved_divergence = approved)
toc()
```

`approved_divergence` is a data frame with `FROM_NODE` and `TO_NODE`. `create_network()` finds every side-channel connection with `find_divergence_edges()` and adds the ones listed there; an approved pair that needs several side channels in a row is measured along that route. With `approved_divergence = NULL` (the default) no side-channel connections are added; the other v2 fixes still apply. With the version 7 inputs and `approved_divergence.csv`, the result is the version 7 edge list (3,155 edges). 

The "result_network" is a list containing the following elements:  

1. `edge_list`: one row per edge, with `FROM_NODE`, `TO_NODE`, `EDGE_LENGTHKM`, `EDGE_TYPE` (`main` or `divergence`), `FROM_NODETYPE`, `TO_NODETYPE`, `FROM_COMID`, `TO_COMID`, `FROM_LEVELPATHI`, `TO_LEVELPATHI`, `FROM_NODE_NAME`, `TO_NODE_NAME`
2. `connectivity`: the sparse connectivity matrix the edge list is built from
3. `combined_Points`: all point data
4. `joined_flowline`
5. `terminal_nodes`: nodes at the downstream end of a network
6. `isolated_nodes` (new): nodes with no edge, because their flowline has no downstream route on NHDPlusV2
7. `status`: `TRUE` when every node is accounted for, otherwise "Check logfile"
8. `visited_flowline`: for each edge, the flowlines between its two nodes (can be large)
9. `visited_index.list`, `visited.nodes`, `missed.nodes`, `check_edge`, `logfile`: checks

The first item is a list of edges in the river network for the Colorado River Basin, with dams and gages represented as *node*s of the network. The column names are self explanatory. Second item "connectivity" is a sparse connectivity matrix of the network - from which edge list is constructed. Combined points is a dataframe containing all point data. "joined_flowline" is a large list which is generated while calculating length of edges for the raw edge list. Each element of the list "joined_flowline" contains a dataframe of the flowlines (from PlusflowlineVAA) that are traversed to reach "TO_NODE" from "FROM_NODE" of each each. Item 9 of the output holds checks for missed points etc.

## Network structure

RICON is a directed acyclic graph, not a tree: where a river splits, a node can have more than one downstream edge (one along the main channel, one through the side channel). Every edge connects a node to the next node downstream on that path. `EDGE_LENGTHKM` is the river distance along the edge's own route, in km: along the main channel for `main` edges, along the side channel for `divergence` edges. When you sum lengths along a path, follow one route; summing over both the main-channel chain and a parallel side-channel edge counts the same stretch twice.

## Usage of Edge List 
### Find distance between any two points in the river network 

This is not the geographic distance between points, rather the river kilometers between the selected points. Using the edge list, one can easily calculate this distance using the starting node and target node information provided by users. As an example, distance calculation between Glen Canyon (*NID ID AZ10307*) and Hoover (*NID ID NV10122*) dams is shown here. The output is a list of edges traversed to reach Hoover from Glen Canyon. Distance between these two nodes are simply the summation of the vector elements of the output. 

```{r usage 1 find distance, echo=TRUE, eval=TRUE, include=TRUE}

hoover <- nid_df %>% filter(NAME %in% "NV10122 HOOVER") %>% select(IDS)
glencanyon <- nid_df %>% filter(NAME %in% "AZ10307 GLEN CANYON") %>% select(IDS)

dist_hoover_glencanyon <- find_distance(edges = edge_list_ricon, 
                                        point1 = as.character(hoover), # TO_NODE
                                        point2 = as.character(glencanyon), # FROM_NODE
                                        direction = "downstream") 

#> [1] "Starting from Point.820"
#> [1] "reached Point.339"


# Distance between points (Kilometers): 
sum(unlist(dist_hoover_glencanyon)) 
#> [1] 592.9389
```

## Export RICON to GIS formats (Python)

Two Python scripts in `Scripts/` turn the RICON CSVs into layers that QGIS, ArcGIS or any GIS tool can open.

**1. One GeoPackage with nodes, edges and NHD flowlines (pure Python).** `ricon_to_geopackage.py` uses `gpkg_writer.py` and `shp_reader.py` from the same folder. 

```bash
pip install pandas
cd Scripts
python ricon_to_geopackage.py \
    --nid nid_df.csv --sites sites_df.csv --edges Edge_List.csv \
    --flowlines linked_nhdflowlines.shp \
    --out ricon_crb.gpkg
```

The output has three layers: `ricon_nodes` (dams and gauges), `ricon_edges` (straight lines between connected nodes) and `nhd_flowlines` (the NHDPlusV2 channels, from the shapefile passed to `--flowlines`). GeoPackage keeps full attribute names, unlike shapefiles, which cut them to 10 characters.

**2. Shapefiles or GeoPackage for nodes and edges only (geopandas).** `ricon_to_geospatial.py` writes `ricon_nodes` and `ricon_edges`, and can check a path length against the 2020 paper (e.g., Glen Canyon to Hoover, 592.9 km):

```bash
pip install geopandas shapely pandas
python ricon_to_geospatial.py \
    --nid nid_df.csv --sites sites_df.csv --edges Edge_List.csv \
    --outdir ./ricon_gis
```

In both outputs, edges are drawn as straight lines between the two nodes; edge lengths are the river distances from `Edge_List.csv`.

## Known limitations

- RICON uses NHDPlusV2 (1:100,000). Small channels that aren't in NHDPlusV2 aren't represented, and gauges on them are snapped to the nearest mapped flowline.
- 10 edges in the CRB reach their TO node only through several side channels in a row but are typed `main` after review, and keep the main-path length rule.
- Dam placement was checked on a sample of 120 dams, and the dams found wrong were corrected. By the sample estimate, about 11% of the other dams (7% by storage) are snapped to the wrong channel. 10 reviewed dams are kept with a flag in the `QA_FLAG` column of `nid_df.csv`; 5 of them aren't on any NHDPlusV2 flowline.
- Edges are drawn as straight lines in the GIS exports; the traced channel geometry isn't part of this release.

## How to cite

- Toolkit: Mukhopadhyay, S. (2026). River and Infrastructure Connectivity Network (RICON) toolkit, v2.0.0 [software]. https://github.com/SMukhopCE/River-and-Infrastructure-Connectivity-Network-toolkit/releases/tag/v2.0.0
- CRB data: Mukhopadhyay, S., & Sankarasubramanian, A. (2026). River and Infrastructure Connectivity Network (RICON), version 7. figshare. Dataset. https://doi.org/10.6084/m9.figshare.11849157.v7
- Method: Mukhopadhyay, S., Sankarasubramanian, A., & Awasthi, C. (2020). Developing the hydrological dependency structure between streamgage and reservoir networks. *Scientific Data*, 7, 319. https://doi.org/10.1038/s41597-020-00660-6

For any question, readers are encouraged to contact [Sudarshana Mukhopadhyay](https://sudarshanamukhopadhyay.com/). 
