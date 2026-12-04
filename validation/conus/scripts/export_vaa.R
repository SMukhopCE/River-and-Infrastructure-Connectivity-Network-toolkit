# export_vaa.R -- write the NHDPlusV2 PlusFlowlineVAA columns that conus_min_checks.py needs to a CSV.
#
# Usage: Rscript export_vaa.R <out.csv> <NHD_data_XX.RData> [<NHD_data_YY.RData> ...]
# Several .RData files (a region spanning VPUs, e.g. CO = 14 + 15) are stacked; duplicate COMIDs are kept once.

args <- commandArgs(TRUE)
out <- args[1]
keep <- c("COMID", "HYDROSEQ", "DNHYDROSEQ", "DNMINORHYD", "LEVELPATHI", "PATHLENGTH", "LENGTHKM",
          "STARTFLAG", "DIVERGENCE", "TERMINALFL", "TERMINALPA")
parts <- lapply(args[-1], function(f) {
  e <- new.env(); load(f, envir = e)
  v <- get("PlusFlowlineVAA", e)
  names(v) <- toupper(names(v))
  v <- v[, keep]
  v$VPU_FILE <- basename(f)
  v
})
v <- do.call(rbind, parts)
v <- v[!duplicated(v$COMID), ]
write.csv(v, out, row.names = FALSE)
cat("Wrote", nrow(v), "flowlines from", length(parts), "file(s) to", out, "\n")
