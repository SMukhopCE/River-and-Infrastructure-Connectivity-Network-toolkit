# fetch_gdw.R  --  step B2: Global Dam Watch v1.0 barriers, CRB subset
#
# Source: figshare article 25988293, GDW_v1_0_gdb.zip (~57 MB). figshare serves it through a signed S3 link that
#         expires in seconds, so a remote /vsicurl/ read is fragile: download to a temp file, subset, delete.
# Filter: CRB bounding box (spatial filter applied by GDAL during the read). Barrier points only.
# Output: 00_reference/gdw_crb.gpkg, layer gdw_barriers.

# Folder of this script (Rscript, or source() / "Source" in RStudio)
here <- local({ f <- sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f)) else dirname(normalizePath(sys.frame(1)$ofile)) })
source(file.path(here, "fetch_common.R"))
dataset  <- "gdw"
out_file <- file.path(ref_d, "gdw_crb.gpkg")
api      <- "https://api.figshare.com/v2/articles/25988293"

if (!skip_if_done(dataset, out_file)) {
  meta <- jsonlite::fromJSON(api)
  f    <- meta$files[meta$files$name == "GDW_v1_0_gdb.zip", ]
  stopifnot(nrow(f) == 1)
  zip  <- tmp_path(f$name)
  download.file(f$download_url, zip, mode = "wb", quiet = TRUE)
  if (unname(tools::md5sum(zip)) != f$computed_md5) stop("checksum mismatch for ", f$name)

  gdb <- paste0("/vsizip/", zip, "/GDW_v1_0.gdb")
  n_all <- st_layers(gdb)$features[st_layers(gdb)$name == "GDW_barriers_v1_0"]
  gdw <- st_read(gdb, layer = "GDW_barriers_v1_0", wkt_filter = crb_wkt, quiet = TRUE)
  gdw <- gdw[st_intersects(gdw, st_as_sfc(crb_bb), sparse = FALSE)[, 1], ]   # exact box, not just index hits
  if (file.exists(out_file)) unlink(out_file)
  st_write(gdw, out_file, layer = "gdw_barriers", quiet = TRUE)

  cat(sprintf("\nGDW barriers: %s worldwide, %d in the CRB box (%d in the US)\n",
              format(n_all, big.mark = ","), nrow(gdw), sum(gdw$COUNTRY == "United States", na.rm = TRUE)))
  finish(dataset, out_file, source_url = paste("https://doi.org/10.6084/m9.figshare.25988293 ;", f$name),
         citation = paste("Global Dam Watch database v1.0 (Lehner et al. 2024), figshare version", meta$version),
         filter = paste(crb_filter_txt, "; layer GDW_barriers_v1_0"), n_rows = nrow(gdw),
         note = paste("source md5", f$computed_md5))
}
