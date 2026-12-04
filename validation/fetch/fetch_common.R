# fetch_common.R  --  shared setup for the B2 fetch scripts. Each fetch_<dataset>.R sources this first.
#
# Sets the cache limits from the remote data access plan, defines the CRB filter, and provides:
#   skip_if_done(dataset, out_file)  idempotent re-runs (set ricon_force <- TRUE, or pass --force, to refetch)
#   tmp_path(...)                    temp files under one folder that is deleted when the script ends
#   finish(...)                      writes the manifest row and prints rows, size, time and memory

suppressPackageStartupMessages({ library(sf); library(dplyr) })

Sys.setenv(VSI_CACHE = "FALSE",                    # GDAL: no in-memory block cache across files
           CPL_VSIL_CURL_CACHE_SIZE = "16000000",  # GDAL: cap the HTTP range cache at ~16 MB
           GDAL_HTTP_TIMEOUT = "120")
options(timeout = 600)

# Code: this folder (`here`, set by the calling fetch script). Data: $RICON_DATA/validation/00_reference, where
# RICON_DATA is the CRB data folder (default: validation/data in the toolkit repository; see validation/README.md).
fetch_d <- here
root    <- file.path(Sys.getenv("RICON_DATA", file.path(dirname(fetch_d), "data")), "validation")
ref_d   <- file.path(root, "00_reference"); dir.create(ref_d, recursive = TRUE, showWarnings = FALSE)
man_f   <- file.path(ref_d, "manifest.csv")

if (!exists("ricon_force")) ricon_force <- "--force" %in% commandArgs(trailingOnly = TRUE)

# CRB filter: extent of all RICON nodes plus 0.25 degrees (crb_bbox.csv, WGS 84)
bb      <- read.csv(file.path(fetch_d, "crb_bbox.csv"))
crb_bb  <- st_bbox(c(xmin = bb$xmin, ymin = bb$ymin, xmax = bb$xmax, ymax = bb$ymax), crs = st_crs(4326))
crb_wkt <- st_as_text(st_as_sfc(crb_bb))
crb_filter_txt <- sprintf("bbox %.4f,%.4f,%.4f,%.4f (WGS 84)", bb$xmin, bb$ymin, bb$xmax, bb$ymax)

skip_if_done <- function(dataset, out_file) {
  done <- file.exists(out_file) && file.exists(man_f) && dataset %in% read.csv(man_f)$dataset
  if (done && !ricon_force) {
    cat(dataset, ": already fetched (", basename(out_file), "). Set ricon_force <- TRUE to refetch.\n", sep = "")
    return(TRUE)
  }
  FALSE
}

# One temp folder per run, removed on exit even if the script stops with an error
tmp_root <- tempfile("ricon_fetch_"); dir.create(tmp_root)
reg.finalizer(environment(), function(e) unlink(tmp_root, recursive = TRUE), onexit = TRUE)
tmp_path <- function(...) file.path(tmp_root, ...)

t_start <- Sys.time(); invisible(gc(reset = TRUE))

finish <- function(dataset, out_file, source_url, citation, filter, n_rows, note = "") {
  unlink(tmp_root, recursive = TRUE)
  size_mb <- sum(file.size(out_file)) / 1e6
  row <- data.frame(dataset = dataset, file = basename(out_file), source_url = source_url, citation = citation,
                    access_date = format(Sys.Date()), filter = filter, n_rows = n_rows,
                    size_mb = round(size_mb, 3), md5 = unname(tools::md5sum(out_file)),
                    script = paste0("fetch_", dataset, ".R"), note = note, stringsAsFactors = FALSE)
  man <- if (file.exists(man_f)) read.csv(man_f, colClasses = "character") else NULL
  if (!is.null(man)) man <- man[man$dataset != dataset, , drop = FALSE]
  man <- rbind(man, as.data.frame(lapply(row, as.character)))
  write.csv(man, man_f, row.names = FALSE)

  g   <- gc()
  rss <- suppressWarnings(as.numeric(system(paste("ps -o rss= -p", Sys.getpid()), intern = TRUE)) / 1024)
  cat(sprintf("\n%s: %s rows -> %s (%.2f MB)\n", dataset, format(n_rows, big.mark = ","), basename(out_file), size_mb))
  cat(sprintf("  elapsed %.1f s | R heap peak %.0f MB | process memory now %.0f MB\n",
              as.numeric(difftime(Sys.time(), t_start, units = "secs")), sum(g[, ncol(g)]), rss))
  cat("  temp files left behind:", if (dir.exists(tmp_root)) "YES, check " else "none", "\n")
}
