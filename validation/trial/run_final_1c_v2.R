# 1C re-run (CRB, v2): copy of ../final_1c/run_final_1c.R plus the 2 side-channel pairs approved in the 1C review
# (Shana, Nov 28). Committed Scripts at 50e95e4, inputs validation/v2_inputs/; approved list = 98 + 2 = 100.
# Run from validation/trial/final_1c_v2/:  Rscript run_final_1c_v2.R _final_1c_v2 "" ../../v2_inputs
# run_trial.R  --  A7 trial: create_network() with the A1 + A6 fixes and the side-channel edges approved in A4
#
# Same inputs as the dry run (West Park, Point.1036, removed), plus approved_divergence = the A4 "add" pairs.
# Expected: 3,061 + N edges, N = number of "add" answers in divergence_review.csv.
# Run from validation/trial/ (create_network() writes logfile.txt to the working directory). About 25 min.
# Optional argument: an output suffix, e.g. `Rscript run_trial.R _fix153` writes EdgeList_v2_trial_fix153.csv etc.

sfx <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else ""
# Optional second argument: a folder of Scripts to source instead of the toolkit's (e.g. a patched copy under test)
scripts_dir <- if (length(commandArgs(TRUE)) > 1 && nzchar(commandArgs(TRUE)[2])) commandArgs(TRUE)[2] else NULL
# Optional third argument: a folder with nid_df_v2.csv and sites_df_v2.csv (from v2_build_inputs.py) to use instead of
# the v1 inputs minus West Park. Pass "" as the second argument to keep the toolkit's Scripts.
inputs_dir <- if (length(commandArgs(TRUE)) > 2) commandArgs(TRUE)[3] else NULL

suppressPackageStartupMessages({ library(dplyr); library(stringr); library(reshape2); library(sf) })
tk <- normalizePath("../../../RICON-toolkit")
if (is.null(scripts_dir)) scripts_dir <- file.path(tk, "Scripts")
cat("Sourcing", scripts_dir, "\n")
for (f in list.files(scripts_dir, pattern = "\\.R$", full.names = TRUE)) try(source(f))
load(file.path(tk, "vignettes/11849157/NHD_data.RData"))

nid_df   <- read.csv(file.path(tk, "vignettes/11849157/nid_df.csv"),   stringsAsFactors = FALSE)
sites_df <- read.csv(file.path(tk, "vignettes/11849157/sites_df.csv"), stringsAsFactors = FALSE)
nid_v2   <- subset(nid_df, IDS != "Point.1036")                 # West Park (AZ00111) removed
if (!is.null(inputs_dir)) {
  cat("Inputs from", inputs_dir, "\n")
  nid_v2   <- read.csv(file.path(inputs_dir, "nid_df_v2.csv"),   stringsAsFactors = FALSE)
  sites_df <- read.csv(file.path(inputs_dir, "sites_df_v2.csv"), stringsAsFactors = FALSE)
}
approved <- read.csv("../../divergence_review/divergence_review.csv", stringsAsFactors = FALSE)
approved <- subset(approved, !candidate_id %in% c("DV091", "DV106", "DV099"))   # DV091, DV106 replaced by B4 gauge review (Shana, Oct 31); DV099 by B6 dam review (Shana, Nov 28)
approved <- subset(approved, decision_add_skip_resnap_unsure == "add")[, c("FROM_NODE", "TO_NODE")]
l5 <- read.csv("../../l5_endnode_review/l5_endnode_review.csv", stringsAsFactors = FALSE)
l5 <- subset(l5, decision == "make divergence")[, c("FROM_NODE", "TO_NODE")]
stopifnot(nrow(l5) == 7); approved <- rbind(approved, l5); stopifnot(nrow(approved) == 98)   # L5 retypes (Shana, Nov 24)
c1 <- data.frame(FROM_NODE = c("Point.09399000", "Point.253"), TO_NODE = c("Point.09400350", "Point.739"))
approved <- rbind(approved, c1); stopifnot(nrow(approved) == 100, !anyDuplicated(approved))   # 1C review (Shana, Nov 28)
cat("Approved side-channel edges (N):", nrow(approved), "; (94 - DV091 - DV106 - DV099 + 7 L5 + 2 1C)", "\n")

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
