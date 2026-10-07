#' make_nav: lookup tables for downstream navigation (build once)
#' @param vaa PlusFlowlineVAA table (NHDdata$flowlines in RICON)
make_nav <- function(vaa) {
  vaa  <- dplyr::rename_all(vaa, toupper)
  stopifnot(all(c("COMID", "HYDROSEQ", "DNHYDROSEQ", "DNMINORHYD", "LENGTHKM") %in% names(vaa)))
  hs2c <- setNames(vaa$COMID, as.character(vaa$HYDROSEQ))
  key  <- as.character(vaa$COMID)
  list(dn  = setNames(unname(hs2c[as.character(vaa$DNHYDROSEQ)]), key),  # NA where DnHydroseq = 0
       dnm = setNames(unname(hs2c[as.character(vaa$DNMINORHYD)]), key),  # NA where no divergence
       len = setNames(vaa$LENGTHKM, key),
       div = if ("DIVERGENCE" %in% names(vaa)) setNames(vaa$DIVERGENCE, key))  # 2 = minor (side) channel
}

#' route_between: COMIDs from from_comid to to_comid (inclusive), or NULL
#' Main path first; if that fails, breadth-first search that may also follow divergences.
route_between <- function(from_comid, to_comid, nav, it.max = 1e5) {
  from <- as.character(from_comid); to <- as.character(to_comid)
  if (from == to) return(from)
  path <- from; cur <- from
  for (i in seq_len(it.max)) {                     # 1) main path (DnHydroseq)
    nxt <- nav$dn[cur]
    if (is.na(nxt)) break
    nxt <- as.character(nxt); path <- c(path, nxt)
    if (nxt == to) return(path)
    cur <- nxt
  }
  prev <- setNames(from, from); queue <- from      # 2) allow DnMinorHyd
  while (length(queue) > 0) {
    cur <- queue[1]; queue <- queue[-1]
    for (nxt in c(nav$dn[cur], nav$dnm[cur])) {
      if (is.na(nxt)) next
      nxt <- as.character(nxt)
      if (!is.na(prev[nxt])) next
      prev[nxt] <- cur
      if (nxt == to) {
        p <- to
        while (p[1] != from) p <- c(prev[[p[1]]], p)
        return(p)
      }
      queue <- c(queue, nxt)
    }
  }
  NULL
}


#' @title creates edges from connectivity matrix 
#'
#' @param df 
#' @param nodeinfo 
#'
#' @return to from edge matrix with edge lengths in KM 
#' 
#' @import dplyr 
#' 
#' @export
#'
#' @examples
create_edges <- function(df, nodeinfo,NHDdata, 
                         Flowline.df,it.max = 200,nav=NULL,path=NULL){ 
  
  if(is.data.frame(df)){
    from_node <- df[1] %>% mutate_if(is.factor,as.character)
    to_node <- df[2] %>% mutate_if(is.factor,as.character)
  } else {
    from_node <- df[1]
    to_node <- df[2] 
  }
 
  
  PlusFlowlineVAA <- NHDdata$flowlines  %>% 
                     dplyr::rename_all(stringr::str_to_upper)
  if(is.null(nav)) nav <- make_nav(PlusFlowlineVAA)
  PlusFlow <- NHDdata$flownodes %>% 
                      dplyr::rename_all(stringr::str_to_upper)
  
  # # formula # Edge length = from_node_dist + to_node_dist + <length of
  # flowlines in between> 
  
  from_node_attr <- nodeinfo %>% 
                      dplyr::filter(NODENAME %in% c(from_node)) %>% 
                      dplyr::left_join(PlusFlowlineVAA,by = "COMID") %>% 
                      dplyr::select(-ends_with(".y")) %>% 
                      dplyr::rename_at(vars(ends_with(".x")),funs(str_remove(.,".x")))
                    
  to_node_attr <- nodeinfo %>% 
                      dplyr::filter(NODENAME %in% c(to_node)) %>% 
                      dplyr::left_join(PlusFlowlineVAA,by = "COMID") %>% 
                      dplyr::select(-ends_with(".y")) %>% 
                      dplyr::rename_at(vars(ends_with(".x")),funs(str_remove(.,".x")))
       
  
  if (!is.null(path)) {
    # side-channel edge: sum the flowlines on the given route (from divergence_route()),
    # whatever the levelpaths, so the length follows the side channel the edge stands for
    mid <- path[-c(1, length(path))]
    flowlines_btw <- PlusFlowlineVAA %>% dplyr::filter(COMID %in% as.numeric(mid))
    len_lines_bw  <- 1000 * sum(nav$len[mid])                      # metres
    from_node_dist <- nodeinfo %>% dplyr::filter(NODENAME %in% c(from_node)) %>% dplyr::select(DISTTONODE)
    to_node_dist   <- nodeinfo %>% dplyr::filter(NODENAME %in% c(to_node))   %>% dplyr::select(DISTFROMNODE)
    EdgeLengthKM  <- 0.001 * (unlist(to_node_dist) + len_lines_bw + unlist(from_node_dist))
  } else if(from_node_attr$COMID == to_node_attr$COMID){
    # On same flowline : just substract distance from one end 
    
    from_node_dist <- nodeinfo %>% dplyr::filter(NODENAME %in% c(from_node)) %>% 
      dplyr::select(DIST_FROMHWKM)
    
    to_node_dist <- nodeinfo %>% dplyr::filter(NODENAME %in% c(to_node)) %>% 
      dplyr::select(DIST_FROMHWKM) 
    
    EdgeLengthKM <-  unlist(to_node_dist) - unlist(from_node_dist)
    
    flowlines_btw <- PlusFlowlineVAA %>% 
      dplyr::filter(COMID %in% from_node_attr$COMID)  
    
  }else if ( (from_node_attr$COMID != to_node_attr$COMID) & 
             (from_node_attr$LEVELPATHI == to_node_attr$LEVELPATHI) ) {
    # different flowline but same river 
    # find lines with this levelpathid and hydroseq in between from/to lines 
    
    flowlines_btw <- PlusFlowlineVAA %>% 
                     dplyr::filter(LEVELPATHI %in% from_node_attr$LEVELPATHI) %>% 
                     dplyr::filter( (HYDROSEQ < from_node_attr$HYDROSEQ) & 
                                    (HYDROSEQ > to_node_attr$HYDROSEQ)) 
    
    len_lines_bw <- 1000*sum(flowlines_btw$LENGTHKM)  # in meter
    
    from_node_dist <- nodeinfo %>% dplyr::filter(NODENAME %in% c(from_node)) %>% 
      dplyr::select(DISTTONODE) # in meter 
    
    to_node_dist <- nodeinfo %>% dplyr::filter(NODENAME %in% c(to_node)) %>% 
      dplyr::select(DISTFROMNODE)  # in meter
    
    # edge length in km 
    EdgeLengthKM <-  0.001*(unlist(to_node_dist) + len_lines_bw + unlist(from_node_dist))
    
    
  } else {
    # different levelpaths: sum only the flowlines on the actual downstream route
    path <- route_between(from_node_attr$COMID, to_node_attr$COMID, nav)
    if (is.null(path)) {
      warning(sprintf("No downstream route from %s to %s", from_node, to_node))
      EdgeLengthKM  <- NA_real_
      flowlines_btw <- PlusFlowlineVAA[0, ]
    } else {
      mid <- path[-c(1, length(path))]
      flowlines_btw <- PlusFlowlineVAA %>% dplyr::filter(COMID %in% as.numeric(mid))
      len_lines_bw  <- 1000 * sum(nav$len[mid])                      # metres
      from_node_dist <- nodeinfo %>% dplyr::filter(NODENAME %in% c(from_node)) %>% dplyr::select(DISTTONODE)
      to_node_dist   <- nodeinfo %>% dplyr::filter(NODENAME %in% c(to_node))   %>% dplyr::select(DISTFROMNODE)
      EdgeLengthKM  <- 0.001 * (unlist(to_node_dist) + len_lines_bw + unlist(from_node_dist))
    }
  }
  
 
  
  return( list ( EDGELENGTH =  as.numeric(unlist(EdgeLengthKM)) ,
                 NHDflowlines_btw = flowlines_btw)    )
} 

#' @title find_distance 
#' @description Calculates distance between points using edge list of the network. 
#' 
#' @param edges edge list 
#' @param point1 ToNode 
#' @param point2 FromNode 
#' @param direction upstream or downstream 
#'
#' @return
#' @export
#'
#' @examples
find_distance <- function(edges, point1, point2, direction="downstream"){ 
  # Check if points belong to the edge list 
  
  
  edges <- edges %>% dplyr::rename_all(stringr::str_to_upper)
  
  direction <- tolower(direction)
  
  dist_p1_p2 <- list() #numeric(length(point2))
  for(i in 1: length(point2)) { 
    
    thisNode <- point2[i] # 
    print(paste0("Starting from ",thisNode)) 
    
    len <- dist_nodes(point1,edges,thisNode, 
                      direction,c())
    
    dist_p1_p2[[i]] <- len
    
  }
  return(dist_p1_p2)
}

#' Title
#'
#' @param pt # TO_NODE
#' @param e 
#' @param p1 # FROM_NODE
#' @param direction 
#' @param out 
#'
#' @return
#' @export
#'
#' @examples
dist_nodes <- function(pt,e,p1,direction,out){
# Always move towards downstream 
  
  direction <- tolower(direction)
  e <- e %>% dplyr::rename_all(stringr::str_to_upper) 
  
  #print(paste0(p1," --> "))
  
  if (direction == "upstream")  
  {
    tmp1 = p1 
    tmp2 = pt 
    # flip points 
    pt = tmp1 
    p1 = tmp2 
    direction = "downstream"
  } 
  
  
  node_attr <- e %>% 
    filter(FROM_NODE %in% p1) %>% mutate(NODE = TO_NODE) %>% 
    select(NODE,EDGE_LENGTHKM) %>% 
    mutate_if(is.factor,as.character) 
  
  
  check_pt <- node_attr %>% filter(NODE %in% pt) 
  # print(check_pt)
  
  if(dim(check_pt)[1] == 0){
    # no match : update 
    
    new_p1 <- node_attr$NODE 
    add <- node_attr$EDGE_LENGTHKM
    names(add) <- new_p1
    out <- c(out,add)
    # names(out) <- c(names(out), node_attr$NODE)
    # recursion 
    dist_nodes(pt,e,new_p1,direction,out)
    
  } else if (dim(check_pt)[1] == 1){ 
    # exact match found 
    add <- node_attr$EDGE_LENGTHKM
    names(add) <- node_attr$NODE 
    print(paste0("reached ",names(add)))
    out <- c(out,add)
    return(out)
  } else{
    # stop 
    return(out)
  }
}
