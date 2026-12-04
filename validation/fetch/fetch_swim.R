# fetch_swim.R  --  step B2: SWIM streamgage-to-NHDPlus v2.1 index (Hayes et al. 2023)
#
# Source: ScienceBase item 5ebe92af82ce476925e44b8f (doi:10.5066/P9J5CK2Y), shapefile SWIM_gage_loc (~17 MB, 13,248 gauges).
# Access: the server has no range reads for this item, so the shapefile parts go to a temp folder, are subset and deleted.
# Filter: the RICON gauge IDs.
# Output: 00_reference/swim_crb.parquet (all SWIM attributes; lon/lat are the snapped location).

# Folder of this script (Rscript, or source() / "Source" in RStudio)
here <- local({ f <- sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f)) else dirname(normalizePath(sys.frame(1)$ofile)) })
source(file.path(here, "fetch_common.R"))
dataset  <- "swim"
out_file <- file.path(ref_d, "swim_crb.parquet")
item     <- "5ebe92af82ce476925e44b8f"

if (!skip_if_done(dataset, out_file)) {
  ids   <- read.csv(file.path(fetch_d, "ricon_gauge_ids.csv"), colClasses = "character")
  files <- sbtools::item_list_files(item)
  files <- files[grepl("^SWIM_gage_loc\\.(shp|shx|dbf|prj)$", files$fname), ]
  stopifnot(nrow(files) == 4)
  for (i in seq_len(nrow(files))) download.file(files$url[i], tmp_path(files$fname[i]), mode = "wb", quiet = TRUE)

  sw <- st_read(tmp_path("SWIM_gage_loc.shp"), quiet = TRUE)
  n_all <- nrow(sw)
  sw <- sw |> mutate(Gage_no = trimws(Gage_no)) |> filter(Gage_no %in% ids$site_no) |> st_transform(4326)
  xy <- st_coordinates(sw)
  out <- st_drop_geometry(sw) |> mutate(lon = xy[, 1], lat = xy[, 2]) |>
    left_join(ids |> select(IDS, site_no), by = c("Gage_no" = "site_no")) |> relocate(IDS)

  arrow::write_parquet(out, out_file)
  cat(sprintf("\nSWIM has %s gauges; %d of %d RICON gauges are in it (%d rows; %d duplicated gauge numbers)\n",
              format(n_all, big.mark = ","), n_distinct(out$Gage_no), nrow(ids), nrow(out), sum(duplicated(out$Gage_no))))
  finish(dataset, out_file,
         source_url = paste0("https://www.sciencebase.gov/catalog/item/", item),
         citation = "Hayes et al. 2023, SWIM streamgage-to-NHDPlus v2.1 index, doi:10.5066/P9J5CK2Y",
         filter = "RICON gauge IDs (ricon_gauge_ids.csv, 1,656)", n_rows = nrow(out),
         note = sprintf("%d of %d RICON gauges matched", n_distinct(out$Gage_no), nrow(ids)))
}
