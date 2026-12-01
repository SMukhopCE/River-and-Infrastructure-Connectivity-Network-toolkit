# export_flowline_shp.R -- write one NHDPlusV2 flowline shapefile per VPU from the HydroShare NHD_data_<VPU>.RData.
#
# Usage: Rscript export_flowline_shp.R <VPU> [<VPU> ...]     e.g.  Rscript export_flowline_shp.R 09 13
# Writes $RICON_DATA/validation/conus/results/<region>/NHDFlowline_<VPU>.shp (+ .shx .dbf .prj .cpg), EPSG:4269, UTF-8:
#   every feature of NHDFlowline (get("NHD_", e)$NHDFlowline, SpatialLinesDataFrame, NAD83 longlat) with its own
#   attributes (upper-case names) plus HYDROSEQ, DNHYDROSEQ, DNMINORHYD, LEVELPATHI, TERMINALPA, STREAMORDE, DIVERGENCE,
#   ARBOLATESU, TOTDASQKM, PATHLENGTH from PlusFlowlineVAA, joined by COMID. Flowlines with no VAA row (NHDPlusV2 has
#   VAA for network flowlines only) are kept, with those fields empty.
# Checks per file: features = nrow(NHDFlowline), COMIDs unique, VAA matches, .shp and .dbf under 2 GB, the file reopens
# with the same COMIDs, field names and CRS. One log line per VPU (tab separated) on stdout; details on stderr.

suppressPackageStartupMessages({ library(sf); library(sp) })
args <- commandArgs(TRUE)
here <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
conus <- file.path(Sys.getenv("RICON_DATA", file.path(here, "..", "..", "data")), "validation", "conus")   # data; see validation/README.md
src <- file.path(conus, "00_hydroshare", "d31bf19dbd5042b5960e374e9c9b2e94", "data", "contents", "processed_NHDPlusv2_data")
region <- c("01" = "NE", "02" = "MA", "03N" = "SA_VPU_03N", "03S" = "SA_VPU_03S", "03W" = "SA_VPU_03W", "04" = "GL",
            "05" = "MS_VPU_05", "06" = "MS_VPU_06", "07" = "MS_VPU_07", "08" = "MS_VPU_08", "09" = "SR",
            "10L" = "MS_VPU_10L", "10U" = "MS_VPU_10U", "11" = "MS_VPU_11", "12" = "TX", "13" = "RG", "14" = "CO",
            "15" = "CO", "16" = "GB", "17" = "PN", "18" = "CA")
vaa_fields <- c("HYDROSEQ", "DNHYDROSEQ", "DNMINORHYD", "LEVELPATHI", "TERMINALPA", "STREAMORDE", "DIVERGENCE",
                "ARBOLATESU", "TOTDASQKM", "PATHLENGTH")
utf8 <- function(x) { y <- enc2utf8(as.character(x)); bad <- !is.na(y) & !validUTF8(y)
  y[bad] <- iconv(as.character(x)[bad], "latin1", "UTF-8"); y }
two_gb <- 2 * 1024^3

for (vpu in args) {
  t0 <- Sys.time()
  stopifnot(vpu %in% names(region))
  e <- new.env(); load(file.path(src, paste0("NHD_data_", vpu, ".RData")), envir = e)
  fl <- get("NHD_", e)$NHDFlowline
  stopifnot(is(fl, "SpatialLinesDataFrame"), grepl("^\\+proj=longlat", fl@proj4string@projargs))
  names(fl@data) <- toupper(names(fl@data))
  vaa <- get("PlusFlowlineVAA", e); names(vaa) <- toupper(names(vaa))
  n_in <- nrow(fl@data)

  x <- sf::st_as_sf(fl)
  x <- sf::st_set_crs(x, 4269)                                # NAD83 longlat, as the source says
  for (n in names(x)[sapply(sf::st_drop_geometry(x), function(v) is.factor(v) || is.character(v))]) x[[n]] <- utf8(x[[n]])
  x$COMID <- as.numeric(as.character(x$COMID))
  stopifnot(!anyDuplicated(vaa$COMID), !any(vaa_fields %in% names(x)))
  j <- match(x$COMID, vaa$COMID)
  for (f in vaa_fields) x[[f]] <- vaa[[f]][j]
  x <- x[, c(setdiff(names(x), attr(x, "sf_column")), attr(x, "sf_column"))]
  stopifnot(all(nchar(setdiff(names(x), attr(x, "sf_column"))) <= 10))
  # whole-number fields as integers: a double is written as width 24 with 15 decimals, which can't hold 9 digits
  att <- setdiff(names(x), attr(x, "sf_column"))
  for (f in att) { v <- x[[f]]
    if (is.numeric(v) && all(is.na(v) | v == round(v))) {
      if (all(is.na(v) | abs(v) < 1e9)) x[[f]] <- as.integer(v)                    # GDAL Integer, width 9
      else if (requireNamespace("bit64", quietly = TRUE)) x[[f]] <- bit64::as.integer64(v)   # Integer64
      else stop(f, " has values of 10 or more digits and bit64 is not installed")
    } }

  dir <- file.path(conus, "results", region[[vpu]]); dir.create(dir, showWarnings = FALSE)
  shp <- file.path(dir, paste0("NHDFlowline_", vpu, ".shp"))
  if (file.exists(shp)) sf::st_delete(shp, quiet = TRUE)
  n_warn <- 0
  withCallingHandlers(sf::st_write(x, shp, driver = "ESRI Shapefile", layer_options = "ENCODING=UTF-8", quiet = TRUE),
                      warning = function(w) { n_warn <<- n_warn + 1; invokeRestart("muffleWarning") })

  # checks
  back <- sf::st_read(shp, quiet = TRUE)
  ext <- c("shp", "shx", "dbf", "prj", "cpg"); fs <- setNames(file.size(sub("shp$", "", shp) |> paste0(ext)), ext)
  no_vaa <- is.na(j)
  ok <- c(features = nrow(x) == n_in, comid_unique = !anyDuplicated(x$COMID), all_files = !anyNA(fs),
          under_2gb = all(fs[c("shp", "dbf")] < two_gb), reopen_n = nrow(back) == n_in,
          reopen_comid = identical(as.numeric(back$COMID), as.numeric(x$COMID)),
          reopen_fields = identical(setdiff(names(back), attr(back, "sf_column")), setdiff(names(x), attr(x, "sf_column"))),
          reopen_crs = isTRUE(sf::st_crs(back) == sf::st_crs(4269)), cpg_utf8 = grepl("UTF-8", readLines(sub("shp$", "cpg", shp), warn = FALSE)[1]),
          attributes_same = all(vapply(att, function(f) { a <- x[[f]]; b <- back[[f]]
            if (is.numeric(a) || inherits(a, "integer64")) isTRUE(all.equal(as.numeric(b), as.numeric(a), tolerance = 1e-9))
            else identical(ifelse(is.na(a), "", a), ifelse(is.na(b), "", as.character(b))) }, TRUE)),
          no_write_warnings = n_warn == 0)
  ft <- table(x$FTYPE[no_vaa])
  cat(sprintf("%s\t%s\t%d\t%d\t%d\t%.1f\t%.1f\t%s\t%s\t%.1f\n", vpu, region[[vpu]], n_in, sum(!no_vaa), sum(no_vaa),
              sum(fs) / 1024^2, max(fs[c("shp", "dbf")]) / 1024^2, if (all(ok)) "ok" else paste(names(ok)[!ok], collapse = ","),
              paste(paste0(names(ft), "=", ft), collapse = ";"), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  cat(sprintf("  %s: VAA rows not in NHDFlowline %d\n", vpu, sum(!vaa$COMID %in% x$COMID)), file = stderr())
  rm(e, fl, x, back, vaa); invisible(gc())
}
