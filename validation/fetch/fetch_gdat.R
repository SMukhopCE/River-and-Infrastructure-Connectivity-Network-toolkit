# fetch_gdat.R  --  step B2: Global Dam Tracker (GDAT v1) dams, CRB subset
#
# Source: Zenodo record 7616852, GDAT_data_v1.zip (~14 MB zipped; the dam table is ~360 MB unzipped).
#         No range reads stated, so download the zip to a temp file and read the dam layer straight out of it
#         (GDAL /vsizip/, never unzipped to disk). The catchment layer is not needed.
# Filter: CRB bounding box (spatial filter applied by GDAL during the read).
# Output: 00_reference/gdat_crb.gpkg, layer gdat_dams.

# Folder of this script (Rscript, or source() / "Source" in RStudio)
here <- local({ f <- sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f)) else dirname(normalizePath(sys.frame(1)$ofile)) })
source(file.path(here, "fetch_common.R"))
dataset  <- "gdat"
out_file <- file.path(ref_d, "gdat_crb.gpkg")
api      <- "https://zenodo.org/api/records/7616852"

if (!skip_if_done(dataset, out_file)) {
  meta <- jsonlite::fromJSON(api)
  f    <- meta$files[meta$files$key == "GDAT_data_v1.zip", ]
  stopifnot(nrow(f) == 1)
  zip  <- tmp_path(f$key)
  download.file(f$links$self, zip, mode = "wb", quiet = TRUE)
  if (paste0("md5:", tools::md5sum(zip)) != f$checksum) stop("checksum mismatch for ", f$key)

  shp <- paste0("/vsizip/", zip, "/GDAT_data_v1/data/GDAT_v1_dams.shp")
  n_all <- st_layers(shp)$features
  gdat <- st_read(shp, wkt_filter = crb_wkt, quiet = TRUE)
  gdat <- gdat[st_intersects(gdat, st_as_sfc(crb_bb), sparse = FALSE)[, 1], ]
  if (file.exists(out_file)) unlink(out_file)
  st_write(gdat, out_file, layer = "gdat_dams", quiet = TRUE)

  cat(sprintf("\nGDAT dams: %s worldwide, %d in the CRB box (%d in the US)\n",
              format(n_all, big.mark = ","), nrow(gdat), sum(gdat$Admin0 == "United States", na.rm = TRUE)))
  finish(dataset, out_file, source_url = paste("https://doi.org/10.5281/zenodo.7616852 ;", f$key),
         citation = paste("Zhang & Gu 2023, Global Dam Tracker (GDAT)", meta$metadata$version),
         filter = paste(crb_filter_txt, "; layer GDAT_v1_dams"), n_rows = nrow(gdat),
         note = paste("source", f$checksum))
}
