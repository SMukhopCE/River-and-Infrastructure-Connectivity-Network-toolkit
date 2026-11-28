#' divergence_route: COMIDs of the side-channel route from from_comid to to_comid: the main path down to
#' split_comid, onto the side channel (DnMinorHyd of the split), then that channel's main path to to_comid.
#' This is the route find_divergence_edges() follows, so SPLIT_COMID from its output rebuilds it.
#' Returns NULL with a warning if to_comid isn't reached.
#'
#' @param from_comid,split_comid,to_comid flowline COMIDs
#' @param nav output of make_nav(PlusFlowlineVAA)
#' @param max_steps cap on flowlines walked, as a guard against loops
#'
#' @export
divergence_route <- function(from_comid, split_comid, to_comid, nav, max_steps = 1e5) {
  from <- as.character(from_comid); split <- as.character(split_comid); to <- as.character(to_comid)
  path <- from; cur <- from; k <- 0
  while (cur != split) {                                   # main path down to the split flowline
    cur <- as.character(nav$dn[cur]); k <- k + 1
    if (is.na(cur) || k > max_steps) { warning("split ", split, " not on the main path below ", from); return(NULL) }
    path <- c(path, cur)
  }
  cur <- as.character(nav$dnm[cur])                        # onto the side channel
  if (is.na(cur)) { warning("no side channel at ", split); return(NULL) }
  path <- c(path, cur); k <- 0
  while (cur != to) {                                      # down the side channel's main path
    cur <- as.character(nav$dn[cur]); k <- k + 1
    if (is.na(cur) || k > max_steps) { warning(to, " not reached from side channel at ", split); return(NULL) }
    path <- c(path, cur)
  }
  path
}

#' find_divergence_edges: side-channel (divergence) connections between RICON nodes
#'
#' For each node X, walk the main path (DnHydroseq) to X's main-path neighbour: the next node down X's own
#' flowline, or else the most upstream node on the first downstream flowline that carries a node.
#' On every flowline passed before reaching the neighbour's flowline (the whole path if X has no neighbour),
#' follow the side channel (DnMinorHyd != 0) and then its main path to the first flowline carrying a node.
#' That flowline's most upstream node f is a candidate if f differs from the neighbour. Only the first
#' split leading to each f is kept.
#'
#' @param points.df RICON points with NODENAME (or IDS), COMID and DIST_FROMHWKM. Nodes on one flowline are
#'   ordered by DIST_FROMHWKM; exact ties keep their row order, as dplyr::arrange() does in create_network().
#' @param nav output of make_nav(PlusFlowlineVAA)
#' @param max_steps cap on flowlines walked from one start, as a guard against loops
#'
#' @return data.frame with FROM_NODE, TO_NODE, SPLIT_COMID (flowline where the side channel leaves) and
#'   TO_ON_SIDE_CHANNEL (1 if TO's flowline has DIVERGENCE = 2; NA if nav has no DIVERGENCE)
#'
#' @export
find_divergence_edges <- function(points.df, nav, max_steps = 1e5) {
  pts  <- as.data.frame(points.df)
  name <- as.character(if ("NODENAME" %in% names(pts)) pts$NODENAME else pts$IDS)

  # integer positions instead of name lookups, so each step down the network is O(1)
  key <- names(nav$dn)
  dn  <- match(as.character(nav$dn),  key)            # NA = no downstream flowline
  dnm <- match(as.character(nav$dnm), key)            # NA = no side channel
  pos <- match(as.character(pts$COMID), key)
  if (anyNA(pos)) stop(sum(is.na(pos)), " node COMIDs are not in the flowline table")
  node_pos <- setNames(pos, name)

  # nodes on each flowline, upstream to downstream
  o     <- order(pts$DIST_FROMHWKM, seq_len(nrow(pts)))
  on_fl <- split(name[o], pos[o])
  first_node <- rep(NA_character_, length(key))
  first_node[as.integer(names(on_fl))] <- vapply(on_fl, `[`, "", 1)
  next_same <- setNames(rep(NA_character_, length(name)), name)
  for (v in on_fl) if (length(v) > 1) next_same[v[-length(v)]] <- v[-1]

  rows <- list()
  for (i in seq_along(name)) {
    x <- name[i]
    if (!is.na(next_same[x])) next                  # neighbour on the same flowline: no split in between

    # main path from X's flowline to the first downstream flowline with a node
    path <- pos[i]; main <- NA_character_; d <- dn[pos[i]]; k <- 0
    while (!is.na(d) && k < max_steps) {
      path <- c(path, d)
      if (!is.na(first_node[d])) { main <- first_node[d]; break }
      d <- dn[d]; k <- k + 1
    }
    scan <- if (is.na(main)) path else path[-length(path)]

    seen <- character(0)
    for (p in scan) {
      q <- dnm[p]
      if (is.na(q)) next
      f <- first_node[q]; k <- 0
      while (is.na(f) && k < max_steps) {             # side channel, then its main path
        q <- dn[q]
        if (is.na(q)) break
        f <- first_node[q]; k <- k + 1
      }
      if (!is.na(f) && (is.na(main) || f != main) && !(f %in% seen)) {
        seen <- c(seen, f)
        rows[[length(rows) + 1]] <- list(FROM_NODE = x, TO_NODE = f, SPLIT_COMID = as.numeric(key[p]))
      }
    }
  }

  out <- if (length(rows)) do.call(rbind.data.frame, c(rows, stringsAsFactors = FALSE)) else
    data.frame(FROM_NODE = character(0), TO_NODE = character(0), SPLIT_COMID = numeric(0))
  out$TO_ON_SIDE_CHANNEL <- if (is.null(nav$div)) rep(NA_integer_, nrow(out)) else
    as.integer(nav$div[node_pos[out$TO_NODE]] %in% 2)
  out <- out[order(out$FROM_NODE, out$TO_NODE), ]
  rownames(out) <- NULL
  out
}

#' side_channel_route: COMIDs of a downstream route from from_comid to to_comid that may take several side channels
#' (DnMinorHyd) and does not pass a flowline in avoid. Breadth first (fewest flowlines), main path tried first at
#' each step. Used for approved side-channel edges that need more than one side channel, which
#' find_divergence_edges() (one side channel) does not return. Returns NULL if there is no such route.
#'
#' @param from_comid,to_comid flowline COMIDs
#' @param nav output of make_nav(PlusFlowlineVAA)
#' @param avoid COMIDs of flowlines not to enter (the flowlines of other RICON nodes)
#'
#' @export
side_channel_route <- function(from_comid, to_comid, nav, avoid = numeric(0)) {
  key  <- names(nav$dn)
  dn   <- match(as.character(nav$dn),  key)
  dnm  <- match(as.character(nav$dnm), key)
  from <- match(as.character(from_comid), key)
  to   <- match(as.character(to_comid),   key)
  if (is.na(from) || is.na(to)) return(NULL)
  blocked <- rep(FALSE, length(key))
  blocked[stats::na.omit(match(as.character(avoid), key))] <- TRUE
  blocked[c(from, to)] <- FALSE
  prev <- integer(length(key)); prev[from] <- -1L
  queue <- from; head <- 1L
  while (head <= length(queue)) {
    cur <- queue[head]; head <- head + 1L
    for (nxt in c(dn[cur], dnm[cur])) {
      if (is.na(nxt) || prev[nxt] != 0L || blocked[nxt]) next
      prev[nxt] <- cur
      if (nxt == to) {
        p <- to
        while (p[1] != from) p <- c(prev[p[1]], p)
        return(key[p])
      }
      queue <- c(queue, nxt)
    }
  }
  NULL
}

#' main_path_next: the next RICON node down the main path (DnHydroseq) from the last node of some levelpaths
#'
#' For the most downstream node on each levelpath, walk the main path to the first flowline that carries a node
#' and take that flowline's most upstream node.
#'
#' @param points.df RICON points with NODENAME, COMID, LEVELPATHI and DIST_FROMHWKM
#' @param nav output of make_nav(PlusFlowlineVAA)
#' @param levelpaths LEVELPATHI values to do
#' @param max_steps cap on flowlines walked, as a guard against loops
#'
#' @return data.frame with FROM_NODE, TO_NODE (levelpaths whose main path reaches no other node are left out)
#'
#' @export
main_path_next <- function(points.df, nav, levelpaths, max_steps = 1e5) {
  pts  <- as.data.frame(points.df)
  key  <- names(nav$dn)
  dn   <- match(as.character(nav$dn), key)
  pos  <- match(as.character(pts$COMID), key)
  o    <- order(pts$DIST_FROMHWKM, seq_len(nrow(pts)))         # upstream to downstream
  first_node <- rep(NA_character_, length(key))
  for (i in rev(o)) if (!is.na(pos[i])) first_node[pos[i]] <- as.character(pts$NODENAME[i])
  from <- integer(0)
  for (lp in levelpaths) { on_lp <- o[pts$LEVELPATHI[o] %in% lp]; from <- c(from, on_lp[length(on_lp)]) }
  out <- lapply(from, function(i) {
    d <- dn[pos[i]]; k <- 0
    while (!is.na(d) && is.na(first_node[d]) && k < max_steps) { d <- dn[d]; k <- k + 1 }
    if (is.na(d) || is.na(first_node[d])) return(NULL)
    data.frame(FROM_NODE = as.character(pts$NODENAME[i]), TO_NODE = first_node[d], stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  if (is.null(out)) data.frame(FROM_NODE = character(0), TO_NODE = character(0)) else out
}
