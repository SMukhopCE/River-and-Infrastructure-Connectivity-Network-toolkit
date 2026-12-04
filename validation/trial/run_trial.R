# run_trial.R  --  A7 trial: create_network() with the A1 + A6 fixes and the side-channel edges approved in A4
#
# Same inputs as the dry run (West Park, Point.1036, removed), plus approved_divergence = the A4 "add" pairs.
# Expected: 3,061 + N edges, N = number of "add" answers in divergence_review.csv.
# Run from the folder that should get the outputs, e.g. $RICON_DATA/validation/trial/ (create_network() writes
# logfile.txt to the working directory): Rscript <path>/run_trial.R [suffix] [scripts_dir] [inputs_dir]. About 25 min.
# Optional argument: an output suffix, e.g. `Rscript run_trial.R _fix153` writes EdgeList_v2_trial_fix153.csv etc.

sfx <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else ""
# Optional second argument: a folder of Scripts to source instead of the toolkit's (e.g. a patched copy under test)
scripts_dir <- if (length(commandArgs(TRUE)) > 1 && nzchar(commandArgs(TRUE)[2])) commandArgs(TRUE)[2] else NULL
# Optional third argument: a folder with nid_df_v2.csv and sites_df_v2.csv (from v2_build_inputs.py) to use instead of
# the v1 inputs ($RICON_DATA/validation/v1_inputs/, the 2020 nid_df.csv and sites_df.csv) minus West Park. Pass "" as the second argument to keep the toolkit's Scripts.
inputs_dir <- if (length(commandArgs(TRUE)) > 2) commandArgs(TRUE)[3] else NULL

suppressPackageStartupMessages({ library(dplyr); library(stringr); library(reshape2); library(sf) })
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
tk   <- normalizePath(file.path(here, "..", ".."))                       # the toolkit repository
val  <- file.path(Sys.getenv("RICON_DATA", file.path(tk, "validation", "data")), "validation")   # see validation/README.md
if (is.null(scripts_dir)) scripts_dir <- file.path(tk, "Scripts")
cat("Sourcing", scripts_dir, "\n")
for (f in list.files(scripts_dir, pattern = "\\.R$", full.names = TRUE)) try(source(f))
load(file.path(tk, "vignettes/11849157/NHD_data.RData"))

nid_df   <- read.csv(file.path(val, "v1_inputs", "nid_df.csv"),   stringsAsFactors = FALSE)
sites_df <- read.csv(file.path(val, "v1_inputs", "sites_df.csv"), stringsAsFactors = FALSE)
nid_v2   <- subset(nid_df, IDS != "Point.1036")                 # West Park (AZ00111) removed
if (!is.null(inputs_dir)) {
  cat("Inputs from", inputs_dir, "\n")
  nid_v2   <- read.csv(file.path(inputs_dir, "nid_df_v2.csv"),   stringsAsFactors = FALSE)
  sites_df <- read.csv(file.path(inputs_dir, "sites_df_v2.csv"), stringsAsFactors = FALSE)
}
approved <- read.csv(file.path(val, "divergence_review", "divergence_review.csv"), stringsAsFactors = FALSE)
approved <- subset(approved, decision_add_skip_resnap_unsure == "add")[, c("FROM_NODE", "TO_NODE")]
cat("Approved side-channel edges (N):", nrow(approved), "; expected edges:", 3061 + nrow(approved), "\n")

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
