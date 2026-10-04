# test_divergence_edges.R  --  checks find_divergence_edges() against the validation's expected pairs
#
# Run with the working directory at RICON-toolkit/vignettes/:
#   source("../tests/test_divergence_edges.R")
# Pass: every expected pair found, no extra pairs, and SPLIT_COMID / TO_ON_SIDE_CHANNEL agree,
# apart from the one documented exception below.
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

test_divergence_ok <- nrow(got) == nrow(exp) && length(matched) == nrow(exp) - 1 && only_known &&
  nrow(bad_split) == 0 && nrow(bad_side) == 0
cat(if (test_divergence_ok) "\nPASS\n" else "\nFAIL\n")
