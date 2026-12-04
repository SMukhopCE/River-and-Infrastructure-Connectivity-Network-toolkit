# export_geom.R -- write the flowline geometry and LENGTHKM of the COMIDs used by a region's nodes.
#
# Usage: Rscript export_geom.R <out.csv> <CombinedPtsInfo.csv> <NHD_data_XX.RData> [<NHD_data_YY.RData> ...]
# Only COMIDs in the node table are kept (several .RData files are searched; the first one holding a COMID is used).
# One row per vertex, in the digitised order: COMID, LENGTHKM, ARBOLATESU, FLOWDIR, VPU_FILE, PART, VERTEX, LON, LAT.
# LENGTHKM and ARBOLATESU come from PlusFlowlineVAA. Coordinates are NAD83 longitude / latitude, as in NHDPlusV2.

args <- commandArgs(TRUE)
out <- args[1]
pts <- read.csv(args[2], stringsAsFactors = FALSE, fileEncoding = "latin1")
want <- unique(as.integer(pts$COMID))
suppressPackageStartupMessages(library(sp))
done <- integer(0); parts <- list(); n_novaa <- 0
for (f in args[-(1:2)]) {
  e <- new.env(); load(f, envir = e)
  fl <- get("NHD_", e)$NHDFlowline
  stopifnot(is(fl, "SpatialLinesDataFrame"), grepl("longlat", fl@proj4string@projargs))
  names(fl@data) <- toupper(names(fl@data))
  v <- get("PlusFlowlineVAA", e); names(v) <- toupper(names(v))
  ix <- which(as.integer(as.character(fl$COMID)) %in% setdiff(want, done))
  for (i in ix) {
    com <- as.integer(as.character(fl$COMID[i])); j <- match(com, v$COMID)
    if (is.na(j)) { n_novaa <- n_novaa + 1; next }
    if (com %in% done) stop("COMID ", com, " has more than one geometry in ", f)
    L <- fl@lines[[i]]@Lines
    for (p in seq_along(L)) {
      xy <- L[[p]]@coords
      parts[[length(parts) + 1]] <- data.frame(COMID = com, LENGTHKM = v$LENGTHKM[j], ARBOLATESU = v$ARBOLATESU[j],
        FLOWDIR = as.character(fl$FLOWDIR[i]), VPU_FILE = basename(f), PART = p, VERTEX = seq_len(nrow(xy)),
        LON = xy[, 1], LAT = xy[, 2])
    }
    done <- c(done, com)
  }
}
g <- do.call(rbind, parts)
g$LON <- sprintf("%.10f", g$LON); g$LAT <- sprintf("%.10f", g$LAT)
write.csv(g, out, row.names = FALSE)
miss <- setdiff(want, done)
cat(sprintf("Wrote %d of %d flowlines (%d vertices) to %s; %d multi-part; %d not found%s; %d without a VAA row\n", length(done),
            length(want), nrow(g), out, length(unique(g$COMID[g$PART > 1])), length(miss),
            if (length(miss)) paste0(" (", paste(head(miss, 8), collapse = " "), ")") else "", n_novaa))
