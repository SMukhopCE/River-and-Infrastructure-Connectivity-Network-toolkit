# fetch_nid.R  --  step B2: National Inventory of Dams (USACE), CRB subset
#
# Source: NID public FeatureServer (USACE). The server does the filtering; nothing national is downloaded.
# Filter: (1) all NID dams in the CRB bounding box, paged 2,000 at a time;
#         (2) plus any RICON NID ID that falls outside the box (current NID coordinates may have moved), by ID.
# Output: 00_reference/nid_crb.parquet. One row per NID record (multi-structure dams can share an NIDID).
#         Units as published: heights ft, length ft, storage acre-ft, surface area acres, drainage area sq mi.

# Folder of this script (Rscript, or source() / "Source" in RStudio)
here <- local({ f <- sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))
  if (length(f)) dirname(normalizePath(f)) else dirname(normalizePath(sys.frame(1)$ofile)) })
source(file.path(here, "fetch_common.R"))
library(httr2)
dataset  <- "nid"
out_file <- file.path(ref_d, "nid_crb.parquet")
svc      <- "https://geospatial.sec.usace.army.mil/dls/rest/services/NID/National_Inventory_of_Dams_Public_Service/FeatureServer/0/query"

fields <- c("OBJECTID", "NIDID", "OTHER_STRUCTURE_ID", "FEDERAL_ID", "DATA_UPDATED", "NAME", "OTHER_NAMES", "FORMER_NAMES",
            "STATE", "COUNTYSTATE", "RIVER_OR_STREAM", "LATITUDE", "LONGITUDE", "PRIMARY_OWNER_TYPE", "PRIMARY_PURPOSE",
            "PURPOSES", "PRIMARY_DAM_TYPE", "DAM_HEIGHT", "HYDRAULIC_HEIGHT", "STRUCTURAL_HEIGHT", "NID_HEIGHT",
            "DAM_LENGTH", "YEAR_COMPLETED", "YEARS_MODIFIED", "NID_STORAGE", "MAX_STORAGE", "NORMAL_STORAGE",
            "SURFACE_AREA", "DRAINAGE_AREA", "MAX_DISCHARGE", "NUMBER_ASSOCIATED_STRUCTURES", "IS_ASSOCIATED_STRUCTURE",
            "HAZARD_POTENTIAL", "OPERATIONAL_STATUS")

query <- function(...) {
  r <- request(svc) |> req_body_form(..., outFields = paste(fields, collapse = ","), returnGeometry = "false",
                                     orderByFields = "OBJECTID", f = "json") |>
    req_retry(max_tries = 3) |> req_timeout(120) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
  if (!is.null(r$error)) stop("NID server error: ", r$error$message)
  list(rows = as.data.frame(r$features$attributes), more = isTRUE(r$exceededTransferLimit))
}

if (!skip_if_done(dataset, out_file)) {
  # 1. Everything in the CRB box. Offset paging with a spatial filter drops rows on this server
  #    (a 2,000-row page returns ~1,300 and no "more" flag), so list the object IDs, then fetch them by ID.
  oids <- request(svc) |>
    req_body_form(where = "1=1", geometry = paste(bb$xmin, bb$ymin, bb$xmax, bb$ymax, sep = ","),
                  geometryType = "esriGeometryEnvelope", inSR = "4326", spatialRel = "esriSpatialRelIntersects",
                  returnIdsOnly = "true", f = "json") |>
    req_timeout(120) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
  oids <- sort(oids$objectIds)
  pages <- lapply(split(oids, ceiling(seq_along(oids) / 250)), function(b) {
    q <- query(where = "1=1", objectIds = paste(b, collapse = ","))
    if (nrow(q$rows) != length(b)) stop("asked for ", length(b), " object IDs, got ", nrow(q$rows))
    q$rows
  })
  nid <- bind_rows(pages) |> mutate(in_crb_bbox = TRUE)
  cat(sprintf("  bbox: %d object IDs listed, %d records fetched\n", length(oids), nrow(nid)))
  stopifnot(nrow(nid) == length(oids))

  # 2. RICON NID IDs not in the box
  ricon <- read.csv(file.path(fetch_d, "ricon_nid_ids.csv"), colClasses = "character")
  extra_ids <- setdiff(unique(ricon$NIDID), nid$NIDID)
  cat(sprintf("  %d RICON NID IDs are outside the box; querying by ID\n", length(extra_ids)))
  for (b in split(extra_ids, ceiling(seq_along(extra_ids) / 100))) {
    q <- query(where = sprintf("NIDID IN (%s)", paste0("'", b, "'", collapse = ",")))
    nid <- bind_rows(nid, q$rows |> mutate(in_crb_bbox = FALSE))
  }

  nid <- nid |> distinct(OBJECTID, .keep_all = TRUE) |>
    mutate(across(any_of("DATA_UPDATED"), ~ as.POSIXct(.x / 1000, origin = "1970-01-01", tz = "UTC")),
           in_ricon = NIDID %in% ricon$NIDID)
  arrow::write_parquet(nid, out_file)

  found <- intersect(unique(ricon$NIDID), nid$NIDID)
  miss  <- setdiff(unique(ricon$NIDID), nid$NIDID)
  cat(sprintf("\n%d NID records (%d in the box, %d outside it but in RICON)\n",
              nrow(nid), sum(nid$in_crb_bbox), sum(!nid$in_crb_bbox)))
  cat(sprintf("RICON NID IDs found: %d of %d unique IDs; %d NIDIDs have more than one NID record\n",
              length(found), n_distinct(ricon$NIDID), sum(table(nid$NIDID) > 1)))
  if (length(miss)) cat("Not in current NID:", paste(miss, collapse = ", "), "\n")
  finish(dataset, out_file, source_url = svc,
         citation = "U.S. Army Corps of Engineers, National Inventory of Dams (public FeatureServer)",
         filter = paste(crb_filter_txt, "+ RICON NID IDs outside it"), n_rows = nrow(nid),
         note = sprintf("%d of %d unique RICON NID IDs found", length(found), n_distinct(ricon$NIDID)))
}
