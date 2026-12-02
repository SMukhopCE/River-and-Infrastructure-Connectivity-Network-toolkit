# run_dryrun.R  --  A7 dry run: create_network() with the A1 + A6 fixes and no side-channel edges
#
# Same inputs as the A7 trial (West Park, Point.1036, removed) but approved_divergence = NULL.
# Expected: 3,092 - 3 (West Park) + 2 (rewired) - 14 (isolated starts) - 14 (skip edges) = 3,063 edges.
# Run from $RICON_DATA/validation/trial/ (create_network() writes logfile.txt to the working directory):
# Rscript <path>/run_dryrun.R. About 20 min.

suppressPackageStartupMessages({ library(dplyr); library(stringr); library(reshape2); library(sf) })
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
tk   <- normalizePath(file.path(here, "..", ".."))                       # the toolkit repository
val  <- file.path(Sys.getenv("RICON_DATA", file.path(tk, "validation", "data")), "validation")   # see validation/README.md
for (f in list.files(file.path(tk, "Scripts"), pattern = "\\.R$", full.names = TRUE)) try(source(f))
load(file.path(tk, "vignettes/11849157/NHD_data.RData"))

nid_df   <- read.csv(file.path(val, "v1_inputs", "nid_df.csv"),   stringsAsFactors = FALSE)
sites_df <- read.csv(file.path(val, "v1_inputs", "sites_df.csv"), stringsAsFactors = FALSE)
nid_v2   <- subset(nid_df, IDS != "Point.1036")                 # West Park (AZ00111) removed

t0  <- Sys.time()
res <- create_network(points = list(dams = nid_v2, sites = sites_df), nodes = NULL,
                      NHDdata = list(flowlines = PlusFlowlineVAA, flownodes = PlusFlow),
                      Flowline.df = NULL, approved_divergence = NULL)
cat(sprintf("create_network() finished in %.1f min; status: %s\n",
            as.numeric(difftime(Sys.time(), t0, units = "mins")), res$status))

write.csv(res$edge_list, "EdgeList_v2_dryrun.csv", row.names = FALSE)
write.csv(res$terminal_nodes, "terminal_nodes_v2_dryrun.csv", row.names = FALSE)
saveRDS(res$connectivity, "connectivity_v2_dryrun.rds")
cat("Edges:", nrow(res$edge_list), "\n")
