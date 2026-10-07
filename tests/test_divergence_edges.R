# test_divergence_edges.R  --  checks find_divergence_edges() against the validation's expected pairs
#
# Run with the working directory at RICON-toolkit/vignettes/:
#   source("../tests/test_divergence_edges.R")
# Pass: every expected pair found, no extra pairs, and SPLIT_COMID / TO_ON_SIDE_CHANNEL agree,
# apart from the one documented exception below; and divergence_route() lengths match the Python side routes.
#
# Documented exception (accepted Oct 3, 2026): gauges 09428510 and 09428511 (Poston Wasteway) sit at the same
# point on flowline 945030390. The side-channel pair to Point.654 belongs to whichever is second on that
# flowline. The reference (v3h_divergence_review.py) broke the tie with an unstable sort and gave it to
# 09428510; find_divergence_edges() keeps row order, as create_network() does (RICON has 09428510 -> 09428511),
# and gives it to 09428511. Expected result: 226 matched + this 1 swap.

source("../Scripts/find_distance.R")
source("../Scripts/divergence_edges.R")
if (!exists("PlusFlowlineVAA")) load("./11849157/NHD_data.RData")

expected_file <- "../../validation/divergence_review/expected_divergence_pairs.csv"

nid_df   <- read.csv("./11849157/nid_df.csv",   stringsAsFactors = FALSE)
sites_df <- read.csv("./11849157/sites_df.csv", stringsAsFactors = FALSE)
pts <- rbind(nid_df[, c("IDS", "COMID", "DIST_FROMHWKM")], sites_df[, c("IDS", "COMID", "DIST_FROMHWKM")])

t0  <- Sys.time()
nav <- make_nav(PlusFlowlineVAA)
got <- find_divergence_edges(pts, nav)
cat(sprintf("find_divergence_edges(): %d pairs from %d nodes in %.1f s\n",
            nrow(got), nrow(pts), as.numeric(difftime(Sys.time(), t0, units = "secs"))))

exp <- read.csv(expected_file, stringsAsFactors = FALSE)
k_got <- paste(got$FROM_NODE, got$TO_NODE)
k_exp <- paste(exp$FROM_NODE, exp$TO_NODE)
matched <- intersect(k_got, k_exp)
extra   <- got[!k_got %in% k_exp, ]
missing <- exp[!k_exp %in% k_got, ]

m <- merge(got, exp, by = c("FROM_NODE", "TO_NODE"), suffixes = c("", ".exp"))
bad_split <- m[m$SPLIT_COMID != m$SPLIT_COMID.exp, ]
bad_side  <- m[m$TO_ON_SIDE_CHANNEL != m$TO_ON_SIDE_CHANNEL.exp, ]

cat(sprintf("%d expected pairs: %d matched, %d extra, %d missing\n",
            nrow(exp), length(matched), nrow(extra), nrow(missing)))
cat(sprintf("matched pairs with a different SPLIT_COMID: %d; different TO_ON_SIDE_CHANNEL: %d\n",
            nrow(bad_split), nrow(bad_side)))
if (nrow(extra))   { cat("\nExtra:\n");   print(extra) }
if (nrow(missing)) { cat("\nMissing:\n"); print(missing[, c("FROM_NODE", "TO_NODE", "SPLIT_COMID", "TO_ON_SIDE_CHANNEL")]) }

known_extra   <- "Point.09428511 Point.654"
known_missing <- "Point.09428510 Point.654"
only_known <- identical(paste(extra$FROM_NODE, extra$TO_NODE), known_extra) &&
  identical(paste(missing$FROM_NODE, missing$TO_NODE), known_missing)
if (only_known) cat("\nThe extra/missing pair is the documented Poston Wasteway tie (see top of file).\n")

test_pairs_ok <- nrow(got) == nrow(exp) && length(matched) == nrow(exp) - 1 && only_known &&
  nrow(bad_split) == 0 && nrow(bad_side) == 0

# ---- side-route lengths (side-channel length fix, Oct 2026) ---------------------------------------------------
# divergence_route() rebuilds each pair's route from SPLIT_COMID. Its length (DISTTONODE of FROM + flowlines in
# between + DISTFROMNODE of TO) must match the independent Python side routes for the 209 side-channel edges of
# the A7 trial (validation/trial/side_length_compare.csv, column side_km) to within 0.001 km.
side_file <- "../../validation/trial/side_length_compare.csv"
nodes_all <- rbind(nid_df[, c("IDS", "COMID", "DISTTONODE", "DISTFROMNODE")],
                   sites_df[, c("IDS", "COMID", "DISTTONODE", "DISTFROMNODE")])
comid <- setNames(nodes_all$COMID, nodes_all$IDS)
d_to  <- setNames(nodes_all$DISTTONODE, nodes_all$IDS); d_from <- setNames(nodes_all$DISTFROMNODE, nodes_all$IDS)
py <- read.csv(side_file, stringsAsFactors = FALSE)
k  <- match(paste(py$FROM_NODE, py$TO_NODE), k_got)
r_km <- sapply(seq_len(nrow(py)), function(i) {
  if (is.na(k[i])) return(NA_real_)
  g <- got[k[i], ]
  p <- divergence_route(comid[[g$FROM_NODE]], g$SPLIT_COMID, comid[[g$TO_NODE]], nav)
  if (is.null(p)) return(NA_real_)
  mid <- p[-c(1, length(p))]
  (d_to[[g$FROM_NODE]] + 1000 * sum(nav$len[mid]) + d_from[[g$TO_NODE]]) / 1000
})
len_diff <- abs(r_km - py$side_km)
cat(sprintf("\nside-route lengths: %d of %d rebuilt; max |diff| from the Python side routes %.1e km\n",
            sum(!is.na(r_km)), nrow(py), max(len_diff, na.rm = TRUE)))
test_lengths_ok <- !anyNA(r_km) && max(len_diff) < 0.001

test_divergence_ok <- test_pairs_ok && test_lengths_ok
cat(if (test_divergence_ok) "\nPASS\n" else "\nFAIL\n")
