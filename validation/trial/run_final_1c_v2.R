# run_final_1c_v2.R  --  the final CRB v2 network (1C re-run, Nov 28, 2026): create_network() from the committed Scripts,
# with the v2 inputs and the 100 approved side-channel pairs in vignettes/11849157/approved_divergence.csv
# (91 A4 adds, 7 L5 multi-step side routes, 2 that appeared after the dam re-snaps). Expected: 3,155 edges
# (2,941 main + 214 divergence), 62 terminal nodes, 7 isolated nodes. About 20 to 30 min.
#
# Usage: Rscript <path>/run_final_1c_v2.R [suffix] [scripts_dir] [inputs_dir]
#   run from the folder that should get the outputs (e.g. $RICON_DATA/validation/trial/final_1c_v2/;
#   create_network() writes logfile.txt there). Defaults: suffix "_final_1c_v2", the toolkit's Scripts/, and
#   $RICON_DATA/validation/v2_inputs/ (nid_df_v2.csv, sites_df_v2.csv from scripts/v2_build_inputs.py).
#   Pass "" to keep a default.
# Checks afterwards (same folder): python3 <path>/a8_check.py _final_1c_v2 $RICON_DATA/validation/v2_inputs

arg <- function(i, default) { a <- commandArgs(TRUE); if (length(a) >= i && nzchar(a[i])) a[i] else default }
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
tk   <- normalizePath(file.path(here, "..", ".."))                       # the toolkit repository
val  <- file.path(Sys.getenv("RICON_DATA", file.path(tk, "validation", "data")), "validation")   # see validation/README.md
sfx <- arg(1, "_final_1c_v2")
scripts_dir <- arg(2, file.path(tk, "Scripts"))
inputs_dir  <- arg(3, file.path(val, "v2_inputs"))

suppressPackageStartupMessages({ library(dplyr); library(stringr); library(reshape2); library(sf) })
cat("Sourcing", scripts_dir, "\n")
for (f in list.files(scripts_dir, pattern = "\\.R$", full.names = TRUE)) try(source(f))
load(file.path(tk, "vignettes/11849157/NHD_data.RData"))

cat("Inputs from", inputs_dir, "\n")
nid_v2   <- read.csv(file.path(inputs_dir, "nid_df_v2.csv"),   stringsAsFactors = FALSE)
sites_df <- read.csv(file.path(inputs_dir, "sites_df_v2.csv"), stringsAsFactors = FALSE)
approved <- read.csv(file.path(tk, "vignettes/11849157/approved_divergence.csv"), stringsAsFactors = FALSE)
approved <- approved[, c("FROM_NODE", "TO_NODE")]
stopifnot(nrow(approved) == 100, !anyDuplicated(approved))
cat("Approved side-channel edges (N):", nrow(approved), "\n")

t0  <- Sys.time()
res <- create_network(points = list(dams = nid_v2, sites = sites_df), nodes = NULL,
                      NHDdata = list(flowlines = PlusFlowlineVAA, flownodes = PlusFlow),
                      Flowline.df = NULL, approved_divergence = approved)
cat(sprintf("create_network() finished in %.1f min; status: %s\n",
            as.numeric(difftime(Sys.time(), t0, units = "mins")), res$status))

write.csv(res$edge_list, paste0("EdgeList_v2_trial", sfx, ".csv"), row.names = FALSE)
write.csv(res$terminal_nodes, paste0("terminal_nodes_v2_trial", sfx, ".csv"), row.names = FALSE)
write.csv(res$isolated_nodes, paste0("isolated_nodes_v2_trial", sfx, ".csv"), row.names = FALSE)
saveRDS(res$connectivity, paste0("connectivity_v2_trial", sfx, ".rds"))
cat("Edges:", nrow(res$edge_list), "| terminal nodes:", nrow(res$terminal_nodes),
    "| isolated nodes:", nrow(res$isolated_nodes), "\n")
w <- warnings(); if (length(w)) { cat("\nDistinct warnings:\n"); print(unique(names(w))) }
