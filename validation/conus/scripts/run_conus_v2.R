# run_conus_v2.R -- pilot the v2 toolkit (branch v2-validation-fixes) on one CONUS region.
#
# Usage (from anywhere): Rscript run_conus_v2.R <REGION> [--drop-outside] <NHD_data_XX.RData> [<NHD_data_YY.RData> ...]
#   e.g. Rscript run_conus_v2.R RG .../processed_NHDPlusv2_data/NHD_data_13.RData
# --drop-outside: leave out points whose COMID is not in the region's flowline table (the v2
#   find_divergence_edges() stops on them); they are listed in inputs/dropped_not_in_vaa.csv.
# --inputs=<dir>: use <dir>/dams_v2.csv and sites_v2.csv (from conus_positions.py) instead of rebuilding from
#   CombinedPtsInfo.csv; --out=<name>: write to runs/<name>/ instead of runs/<REGION>/.
# Inputs are rebuilt from the region's v1 CombinedPtsInfo.csv with no changes to the points:
#   dams = POINTTYPE "dam", sites = POINTTYPE "gage" (row order kept), NODENAME and LEVELPATHI dropped
#   (create_network() adds them back), GEOMETRY added as an empty column (create_network() drops it).
#   IDS are read as character so USGS gauge numbers keep their leading zeros.
# No side-channel edges (approved_divergence = NULL), as in the CRB dry run.
# Writes to $RICON_DATA/validation/conus/runs/<REGION>/ (create_network() also writes logfile.txt there):
#   inputs/dams_v2.csv, inputs/sites_v2.csv, EdgeList_v2.csv, terminal_nodes_v2.csv, isolated_nodes_v2.csv,
#   connectivity_v2.rds, run_info.txt

args <- commandArgs(TRUE)
region <- args[1]; rdata <- args[-1]
drop_outside <- "--drop-outside" %in% rdata; rdata <- setdiff(rdata, "--drop-outside")
opt <- function(k) { x <- grep(paste0("^--", k, "="), rdata, value = TRUE); if (length(x)) sub("^[^=]*=", "", x[1]) else NULL }
inputs_dir <- opt("inputs"); if (!is.null(inputs_dir)) inputs_dir <- normalizePath(inputs_dir, mustWork = TRUE)
out_name <- if (is.null(opt("out"))) region else opt("out")
rdata <- normalizePath(rdata[!grepl("^--", rdata)])
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
tk <- normalizePath(file.path(here, "..", "..", ".."))                   # the toolkit repository
conus <- file.path(Sys.getenv("RICON_DATA", file.path(tk, "validation", "data")), "validation", "conus")   # data
bag <- file.path(conus, "00_hydroshare", "d31bf19dbd5042b5960e374e9c9b2e94", "data", "contents")
out <- file.path(conus, "runs", out_name)
dir.create(file.path(out, "inputs"), recursive = TRUE, showWarnings = FALSE)

suppressPackageStartupMessages({ library(dplyr); library(stringr); library(reshape2); library(sf) })
for (f in list.files(file.path(tk, "Scripts"), pattern = "\\.R$", full.names = TRUE)) try(source(f), silent = TRUE)

# NHDPlusV2 tables (several VPUs are stacked)
vaa <- NULL; pf <- NULL
for (f in rdata) {
  e <- new.env(); load(f, envir = e)
  vaa <- rbind(vaa, get("PlusFlowlineVAA", e)); pf <- rbind(pf, get("PlusFlow", e))
}
vaa <- vaa[!duplicated(vaa$COMID), ]

# inputs from v1 CombinedPtsInfo.csv
if (is.null(inputs_dir)) {
  cp <- read.csv(file.path(bag, paste0("Draingage_area_", region), "CombinedPtsInfo.csv"),
                 colClasses = c(IDS = "character", NODENAME = "character"), stringsAsFactors = FALSE)
} else {
  cp <- do.call(rbind, lapply(file.path(inputs_dir, c("dams_v2.csv", "sites_v2.csv")), read.csv,
                              colClasses = c(IDS = "character"), stringsAsFactors = FALSE))
}
cp <- cp[, setdiff(names(cp), c("NODENAME", "LEVELPATHI"))]
cp$GEOMETRY <- NA_character_
if (drop_outside) {
  out_vpu <- !cp$COMID %in% vaa$COMID
  write.csv(cp[out_vpu, ], file.path(out, "inputs", "dropped_not_in_vaa.csv"), row.names = FALSE)
  cat("Dropped", sum(out_vpu), "points whose COMID is not in the flowline table\n")
  cp <- cp[!out_vpu, ]
}
dams  <- cp[cp$POINTTYPE == "dam", ]
sites <- cp[cp$POINTTYPE == "gage", ]
stopifnot(nrow(dams) + nrow(sites) == nrow(cp), !anyDuplicated(cp$IDS))
write.csv(dams,  file.path(out, "inputs", "dams_v2.csv"),  row.names = FALSE)
write.csv(sites, file.path(out, "inputs", "sites_v2.csv"), row.names = FALSE)
cat(region, ":", nrow(dams), "dams,", nrow(sites), "sites;", nrow(vaa), "flowlines from", length(rdata), "file(s)\n")

setwd(out)
t0 <- Sys.time()
res <- create_network(points = list(dams = dams, sites = sites), nodes = NULL,
                      NHDdata = list(flowlines = vaa, flownodes = pf),
                      Flowline.df = NULL, approved_divergence = NULL)
mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
cat(sprintf("create_network() finished in %.1f min; status: %s\n", mins, res$status))

write.csv(res$edge_list, "EdgeList_v2.csv", row.names = FALSE)
write.csv(res$terminal_nodes, "terminal_nodes_v2.csv", row.names = FALSE)
write.csv(res$isolated_nodes, "isolated_nodes_v2.csv", row.names = FALSE)
saveRDS(res$connectivity, "connectivity_v2.rds")
cat("Edges:", nrow(res$edge_list), "| terminal nodes:", nrow(res$terminal_nodes),
    "| isolated nodes:", nrow(res$isolated_nodes), "| negative-length edges removed:", length(res$check_edge), "\n")
w <- warnings(); if (length(w)) { cat("\nDistinct warnings:\n"); print(unique(names(w))) }

commit <- tryCatch(system2("git", c("-C", tk, "rev-parse", "--short", "HEAD"), stdout = TRUE), error = function(e) NA)
branch <- tryCatch(system2("git", c("-C", tk, "rev-parse", "--abbrev-ref", "HEAD"), stdout = TRUE), error = function(e) NA)
dirty  <- tryCatch(length(system2("git", c("-C", tk, "status", "--porcelain", "Scripts"), stdout = TRUE)) > 0,
                   error = function(e) NA)
writeLines(c(paste("region:", region), paste("rdata:", paste(basename(rdata), collapse = ", ")),
             paste("toolkit:", branch, commit, if (isTRUE(dirty)) "(Scripts modified)" else "(Scripts clean)"),
             paste("approved_divergence: NULL"), paste("inputs:", if (is.null(inputs_dir)) "v1 CombinedPtsInfo.csv" else inputs_dir),
             paste("dropped (COMID not in flowline table):", if (drop_outside) sum(out_vpu) else 0), paste("run date:", format(Sys.time(), "%Y-%m-%d %H:%M")),
             sprintf("minutes: %.1f", mins), paste("status:", res$status),
             paste("edges:", nrow(res$edge_list)), paste("terminal:", nrow(res$terminal_nodes)),
             paste("isolated:", nrow(res$isolated_nodes)), paste("R:", R.version.string)),
           "run_info.txt")
