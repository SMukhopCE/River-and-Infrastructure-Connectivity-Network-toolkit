# fetch_usgs_sites.R  --  step B2: USGS site metadata for the 1,656 RICON gauges
#
# Source: USGS Water Data OGC API, monitoring-locations collection, via
#         dataRetrieval::read_waterdata_monitoring_location() (replaces the legacy NWIS site service).
# Filter: the RICON gauge IDs, 100 per request. Only the columns needed for B3.
# Output: 00_reference/usgs_sites_crb.parquet, one row per RICON gauge (in_usgs = FALSE if the API has no record).
#         drainage_area is sq mi as published; drainage_area_km2 is converted.

# Folder of this script (Rscript, or source() / "Source" in RStudio)
here <- local({ f <- sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f)) else dirname(normalizePath(sys.frame(1)$ofile)) })
source(file.path(here, "fetch_common.R"))
dataset  <- "usgs_sites"
out_file <- file.path(ref_d, "usgs_sites_crb.parquet")

if (!skip_if_done(dataset, out_file)) {
  ids   <- read.csv(file.path(fetch_d, "ricon_gauge_ids.csv"), colClasses = "character")
  props <- c("monitoring_location_id", "monitoring_location_number", "monitoring_location_name", "state_name",
             "site_type_code", "hydrologic_unit_code", "drainage_area", "contributing_drainage_area", "altitude",
             "original_horizontal_datum", "horizontal_positional_accuracy", "horizontal_position_method_name")

  batches <- split(ids$monitoring_location_id, ceiling(seq_len(nrow(ids)) / 100))
  got <- vector("list", length(batches))
  for (i in seq_along(batches)) {
    x <- dataRetrieval::read_waterdata_monitoring_location(monitoring_location_id = batches[[i]],
                                                           properties = props, attach_request = FALSE)
    xy <- st_coordinates(x)
    got[[i]] <- st_drop_geometry(x) |> mutate(lon = xy[, 1], lat = xy[, 2])
    cat(sprintf("  batch %d/%d: %d of %d found\n", i, length(batches), nrow(x), length(batches[[i]])))
    Sys.sleep(0.5)
  }
  usgs <- bind_rows(got) |> distinct(monitoring_location_id, .keep_all = TRUE)

  out <- ids |>
    select(IDS, site_no, monitoring_location_id) |>
    left_join(usgs |> select(-any_of("monitoring_location_number")), by = "monitoring_location_id") |>
    mutate(in_usgs = monitoring_location_id %in% usgs$monitoring_location_id,
           drainage_area_km2 = drainage_area * 2.589988110336,
           contributing_drainage_area_km2 = contributing_drainage_area * 2.589988110336)

  arrow::write_parquet(out, out_file)
  cat(sprintf("\nCoverage: %d of %d gauges found; %d have a drainage area\n",
              sum(out$in_usgs), nrow(out), sum(!is.na(out$drainage_area))))
  if (any(!out$in_usgs)) cat("Not found:", paste(out$site_no[!out$in_usgs], collapse = ", "), "\n")
  finish(dataset, out_file,
         source_url = "https://api.waterdata.usgs.gov/ogcapi/v1/collections/monitoring-locations",
         citation = paste("U.S. Geological Survey Water Data API; dataRetrieval", packageVersion("dataRetrieval")),
         filter = "RICON gauge IDs (ricon_gauge_ids.csv, 1,656)", n_rows = nrow(out),
         note = sprintf("%d found, %d with drainage area", sum(out$in_usgs), sum(!is.na(out$drainage_area))))
}
