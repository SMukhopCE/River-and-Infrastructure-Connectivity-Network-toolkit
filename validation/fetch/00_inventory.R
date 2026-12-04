# 00_inventory.R  --  step B1 of the v2 plan (run once in RStudio; about 2 to 5 minutes)
#
# Checks, for each Phase B reference dataset, where the data lives, how big it is and whether the
# server allows partial (range) reads. Downloads nothing large: only metadata and 1-record test queries.
# Output: $RICON_DATA/validation/00_reference/source_inventory.csv  (+ nid_featureserver_fields.txt)
#
# HOW TO RUN: open this file in RStudio and click "Source", or Rscript 00_inventory.R. Set RICON_DATA to the CRB data
# folder first (validation/README.md); default validation/data in the toolkit repository.

pkgs <- c("httr2", "jsonlite", "dataRetrieval", "sbtools", "duckdb", "arrow", "DBI", "sf", "dplyr", "readr")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install these first: install.packages(c(\"", paste(missing, collapse = "\", \""), "\"))")
library(httr2); library(jsonlite)

# Folder of this script (Rscript, or source() / "Source" in RStudio)
here <- local({ f <- sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f)) else dirname(normalizePath(sys.frame(1)$ofile)) })
root <- file.path(Sys.getenv("RICON_DATA", file.path(dirname(here), "data")), "validation")
out_dir <- file.path(root, "00_reference"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
options(timeout = 120)

rows <- list()
add <- function(dataset, url, status = NA, size_mb = NA, ranges = NA, note = "") {
  rows[[length(rows) + 1]] <<- data.frame(dataset = dataset, url = url, status = as.character(status),
                                           size_mb = round(as.numeric(size_mb), 2),
                                           accept_ranges = as.character(ranges), note = note, stringsAsFactors = FALSE)
}
head_check <- function(dataset, url, note = "") {
  r <- tryCatch(request(url) |> req_method("HEAD") |> req_error(is_error = function(resp) FALSE) |>
                  req_timeout(60) |> req_perform(), error = function(e) e)
  if (inherits(r, "error")) return(add(dataset, url, "ERROR", NA, NA, conditionMessage(r)))
  len <- resp_header(r, "content-length"); rng <- resp_header(r, "accept-ranges")
  add(dataset, url, resp_status(r), if (is.null(len)) NA else as.numeric(len) / 1e6,
      if (is.null(rng)) "not stated" else rng, note)
}
get_json <- function(url) {
  request(url) |> req_timeout(60) |> req_perform() |> resp_body_string() |> fromJSON(simplifyVector = TRUE)
}
cat("Package versions:\n"); for (p in pkgs) cat(sprintf("  %-14s %s\n", p, as.character(packageVersion(p))))

# 1. USGS monitoring locations (drainage area) -------------------------------------------------
has_new <- exists("read_waterdata_monitoring_location", envir = asNamespace("dataRetrieval"))
u <- "https://api.waterdata.usgs.gov/ogcapi/v1/collections/monitoring-locations/items?f=json&limit=1&id=USGS-09010500"
r <- tryCatch(get_json(u), error = function(e) e)
if (inherits(r, "error")) add("usgs_sites", u, "ERROR", note = conditionMessage(r)) else
  add("usgs_sites", u, 200, note = paste0("test site returned ", length(r$features$id), " record(s); drainage_area = ",
      paste(r$features$properties$drainage_area, collapse = ","),
      "; dataRetrieval::read_waterdata_monitoring_location available: ", has_new))

# 2. SWIM gauge-to-NHDPlus v2.1 index (ScienceBase) --------------------------------------------
u <- "https://www.sciencebase.gov/catalog/item/5ebe92af82ce476925e44b8f?format=json"
r <- tryCatch(get_json(u), error = function(e) e)
if (inherits(r, "error")) add("swim", u, "ERROR", note = conditionMessage(r)) else {
  add("swim", u, 200, note = paste("item:", r$title))
  f <- sbtools::item_list_files("5ebe92af82ce476925e44b8f")   # the files sit under "facets", not "files"
  if (!is.null(f) && NROW(f)) for (i in seq_len(NROW(f)))
    add("swim_file", f$url[i], NA, f$size[i] / 1e6, NA, paste("file:", f$fname[i]))
}

# 3. National Inventory of Dams -----------------------------------------------------------------
head_check("nid_csv", "https://nid.sec.usace.army.mil/api/nation/csv", "national CSV export")
u <- "https://geospatial.sec.usace.army.mil/dls/rest/services/NID/National_Inventory_of_Dams_Public_Service/FeatureServer/0?f=json"
r <- tryCatch(get_json(u), error = function(e) e)
if (inherits(r, "error")) add("nid_featureserver", u, "ERROR", note = conditionMessage(r)) else {
  add("nid_featureserver", u, 200, note = paste0("layer: ", r$name, "; maxRecordCount: ", r$maxRecordCount,
                                                 "; fields: ", NROW(r$fields)))
  writeLines(paste(r$fields$name, r$fields$type, r$fields$alias, sep = "\t"),
             file.path(out_dir, "nid_featureserver_fields.txt"))
}

# 4. Global Dam Watch v1.0 (figshare 25988293) ------------------------------------------------
u <- "https://api.figshare.com/v2/articles/25988293"
r <- tryCatch(get_json(u), error = function(e) e)
if (inherits(r, "error")) add("gdw", u, "ERROR", note = conditionMessage(r)) else {
  add("gdw", u, 200, note = paste("item:", r$title, "| version", r$version))
  # figshare redirects to a signed S3 link that refuses HEAD (403) but serves GET and byte ranges,
  # so take the size from the API instead of a HEAD request.
  for (i in seq_len(NROW(r$files))) add("gdw_file", r$files$download_url[i], 200, r$files$size[i] / 1e6,
                                        "bytes (GET only)", paste("file:", r$files$name[i]))
}

# 5. Global Dam Tracker (Zenodo 7616852) -------------------------------------------------------
u <- "https://zenodo.org/api/records/7616852"
r <- tryCatch(get_json(u), error = function(e) e)
if (inherits(r, "error")) add("gdat", u, "ERROR", note = conditionMessage(r)) else {
  latest <- tryCatch(r$links$latest, error = function(e) NA)
  add("gdat", u, 200, note = paste("record:", r$metadata$title, "| version", r$metadata$version, "| latest:", latest))
  for (i in seq_len(NROW(r$files))) head_check("gdat_file", r$files$links$self[i], paste("file:", r$files$key[i]))
}

inv <- do.call(rbind, rows)
write.csv(inv, file.path(out_dir, "source_inventory.csv"), row.names = FALSE)
print(inv[, c("dataset", "status", "size_mb", "accept_ranges", "note")], right = FALSE)
cat("\nWrote", file.path(out_dir, "source_inventory.csv"), "\nTell Claude it's done.\n")
