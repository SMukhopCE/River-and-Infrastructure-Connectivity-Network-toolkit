#' Creates a river network with point data
#'
#' @param points 
#' @param nodes 
#' @param NHDdata 
#' @param Flowline.df
#' @param approved_divergence data.frame with FROM_NODE, TO_NODE: side-channel edges to add
#'   (A4 review, decision == "add"). NULL (default) adds none, so v1 results stay reproducible.
#'
#' @return
#' @export
#'
#' @examples
create_network <- function(points, nodes = NULL, NHDdata, Flowline.df = NULL, approved_divergence = NULL){
  # Creates a complete network with all data 
  ## INPUT 
  # points : list of point data frames 
  # nodes : n x n matrix with margin names for points names. Initial
  # value is NA 
  # NHDdata : list of 'flowlines' (PlusFlowlineVAA) and 'flownodes' (PlusFlow)
  # Flowline.df : output of "join_flow_data" function 
  ## OUTPUT 
  # connectivity = n x n matrix with margin names for points names.Rows [i] : child node, 
  # Columns [j] : Parent node, so that elemnt[i,j] : 1/0 (j is a parent node of i or not)
  # edges : n x n matrix same as connectivity. For each '1' in connectivity, edges has length 
  # of the edge connecting i and j 
  


  visited_index.list <- c()
  

 
  ########## data prep ########################################
  if (is.list(points)){
   
    points.df <- dplyr::bind_rows(points) %>% 
                  dplyr::select(-GEOMETRY)  %>% 
                  dplyr::mutate(NODENAME = IDS)
               
   } else{
     points.df <- as.data.frame(points)
   }
  
  if(is.null(nodes)){
    
    nodes <- matrix(NA,nrow = dim(points.df)[1], ncol = dim(points.df)[1],
                    dimnames = list(points.df$IDS, points.df$IDS))
    node_names <- dimnames(nodes)[[1]] 
    
  } else {
    # Combined data.frame 
    if(dim(points.df)[1] != dim(nodes)[1]) {stop("Dimension mismatch")} 
  }
  
  NHDdata <- lapply(NHDdata, function(x) rename_all(x,str_to_upper))
  
  Flowline.df <- join_flow_data(points[[1]],points[[2]],NHDdata$flowlines,"NEAREST_LINE_ID") 
   
  tmp <- Flowline.df %>% select(COMID,LEVELPATHI)
  
  # final point df 
  points.df <- points.df  %>% dplyr::left_join(tmp,by='COMID')  %>% dplyr::select(-ends_with(".y")) %>% 
    dplyr::rename_at(vars(ends_with(".x")),funs(str_remove(.,".x")))
  
 ##### start network analysis##############################################
   sink('logfile.txt')
  ###########################  step 1 ##########################################
  # #  headwater lines with nodes
  hwlines_with_nodes <- Flowline.df %>%  
    dplyr::filter((COMID %in% points.df$NEAREST_LINE_ID) & (STARTFLAG == 1)) %>% 
    dplyr::select(everything()) 
  
  hw_nodes <- points.df %>% dplyr::filter(NEAREST_LINE_ID %in% hwlines_with_nodes$COMID) %>% 
    dplyr::group_by(COMID) %>% dplyr::arrange(DIST_FROMHWKM)
  
 dupl_line0 <- table(hw_nodes$NEAREST_LINE_ID) 
 
# Populate nodes matrix 
 for (i in 1:length(dupl_line0))
   {
   tmp <- hw_nodes %>% dplyr::filter(COMID %in% names(dupl_line0)[i]) %>% 
     dplyr::arrange(DIST_FROMHWKM)
   
   tmp.index.list <- match(tmp$NODENAME, node_names) 
   
   visited_index.list <- c(visited_index.list, tmp.index.list)
   
   if (length(tmp.index.list)>1) { # if more than one point
     for (j in 2:length(tmp.index.list)){
       nodes[tmp.index.list[j], tmp.index.list[j-1]] <- 1
     }
   } 
   # else {
   #   nodes[trib.index.list,ds.index.list] <- 1 
   # }
   # print(tmp.index.list)
   } 
rm(i,tmp,tmp.index.list)



# # first part of initial df 
dn_hw_nods <- hw_nodes %>%
                    dplyr::group_by(COMID) %>% 
                    dplyr::top_n(1,DIST_FROMHWKM)
# farthest from head water for each COMID 

    
 ########### Step 2  #####################################################   
  # nodes NOT visited in step 1  : Non head water nodes  
 #subset.point.df <- missed_nodes(visited_index.list) 

  # ALL HEAD WATER LINES 
  hwflowlines <- NHDdata$flowlines %>% 
                 dplyr::filter(STARTFLAG == 1) %>% 
                dplyr::select(everything())
    
  # downstream nodes AFTER head water lines with NO PARENT NODE   
  ds_line_wo_parent <-  Flowline.df  %>% 
                  filter(LEVELPATHI %in% hwflowlines$LEVELPATHI) %>% 
                  filter(STARTFLAG != 1) %>% 
                   select(everything()) 
  
  # Note : Grouping by LEVELPATHI 
  sub_df <- points.df %>% filter(NEAREST_LINE_ID %in% ds_line_wo_parent$COMID) %>% 
  group_by(LEVELPATHI) %>% arrange(DIST_FROMHWKM)
  
  #join with downstream points of head water lines 
  # these two will be updated after every downstream trace 
  sub_df <- bind_rows(sub_df, dn_hw_nods) 
  # points to start moving downstream at 
  sub_df <- sub_df %>% group_by(LEVELPATHI) %>% arrange(DIST_FROMHWKM) 
  
  duplline <- table(sub_df$LEVELPATHI) 
  
  ########## Step 3 ###########################################
 # print("moving along main stem" )
  
  L0 <- driver_join_trib(initial_list = list(dupl_line = duplline,
                              initial_df = sub_df, 
                              initial_nodes = nodes,
                              index_list = unique(visited_index.list)), 
                         NHDdata = NHDdata, 
                         Flowline.df = Flowline.df,
                         points.df = points.df, tag = "major")
  

  ########## Step 4 check initial result ####################################
  # # other connections / divergence/ convergences / minor paths 
 # print("checking for complex connections ")
  
 # length(unique(L0$index_list)) # 
  # visited nodes 
  visited_index.list <- unique(L0$index_list)
  visited.nodes <- node_names[visited_index.list]
  missed.nodes <- node_names[-visited_index.list]
  
  
   tmp.nodes <- L0$initial_nodes 
   tmp.nodes[is.na(tmp.nodes)] <- 0

   missing_FromNode <- which(colSums(tmp.nodes) == 0)
   
   

  
  ######## Step 5 check for minor connections ##################################
 #  print("check for minor connections")
  # points to start moving downstream at 
  sub_df <- points.df %>% filter(NODENAME %in% missed.nodes) %>% 
              group_by(LEVELPATHI) %>% arrange(DIST_FROMHWKM) 
  
  dn_nodes <- points.df %>% filter(NODENAME %in% visited.nodes) %>% 
    group_by(LEVELPATHI) %>% top_n(1,DIST_FROMHWKM)
  
  missed_nodes <- points.df %>% filter(NODENAME %in% names(missing_FromNode)) %>% 
    group_by(LEVELPATHI) %>% arrange(DIST_FROMHWKM) 
  
  # every node on a levelpath that still has a missed node or a node with no downstream edge, so the chain along
  # that levelpath is complete (levelpaths that start at a divergence have no headwater and miss step 2)
  lp_open  <- unique(points.df$LEVELPATHI[points.df$NODENAME %in% c(missed.nodes, names(missing_FromNode))])
  lp_nodes <- points.df %>% filter(LEVELPATHI %in% lp_open)
  sub_df <- bind_rows(sub_df, dn_nodes, missed_nodes, lp_nodes) %>% 
    dplyr::distinct(NODENAME, .keep_all = TRUE)  # a node can be in more than one of these
  # points to start moving downstream at 
  sub_df <- sub_df %>% group_by(LEVELPATHI) %>% arrange(DIST_FROMHWKM) 
  
  
  duplline <- table(sub_df$LEVELPATHI) 
  
  
  # # move along MINOR stem 
 
  L1 <- driver_join_trib(initial_list = list(dupl_line = duplline,
                              initial_df = sub_df, 
                              initial_nodes = L0$initial_nodes,
                              index_list = visited_index.list),
                             NHDdata, Flowline.df,points.df,tag = "minor")
  
 
  
  
  # visited nodes 
  visited_index.list <- unique(L1$index_list)
  visited.nodes <- unique(node_names[visited_index.list])
  missed.nodes <- node_names[-visited_index.list] # empty 
 
  # Update nodes 
  nodes <- L1$initial_nodes
  nodes[is.na(nodes)] <- 0
  nav <- make_nav(NHDdata$flowlines)

  # levelpaths with no headwater flowline miss step 3, so their last node is only traced by the minor pass, which can
  # leave by a side channel and never record the main-path edge. Add that edge (the side-channel edge is kept).
  lp_nohw   <- setdiff(unique(points.df$LEVELPATHI), hwflowlines$LEVELPATHI)
  main_next <- main_path_next(points.df, nav, lp_nohw)
  for (k in seq_len(nrow(main_next))) nodes[main_next$TO_NODE[k], main_next$FROM_NODE[k]] <- 1

  # side-channel (divergence) edges: find all, add only the approved ones
  div_all <- find_divergence_edges(points.df, nav)
  div_add <- if (is.null(approved_divergence)) div_all[0, ] else
    dplyr::semi_join(div_all, approved_divergence, by = c("FROM_NODE", "TO_NODE"))
  n_approved <- if (is.null(approved_divergence)) 0 else
    nrow(dplyr::distinct(approved_divergence, FROM_NODE, TO_NODE))
  # approved pairs that need more than one side channel: find_divergence_edges() does not return them. If the pair is
  # already linked, it is retyped and measured along side_channel_route(), which does not pass another node's flowline
  side_paths <- list()
  if (!is.null(approved_divergence)) {
    more <- dplyr::distinct(dplyr::anti_join(approved_divergence, div_all, by = c("FROM_NODE", "TO_NODE")), FROM_NODE, TO_NODE)
    for (k in seq_len(nrow(more))) {
      f <- as.character(more$FROM_NODE[k]); t <- as.character(more$TO_NODE[k])
      if (!(f %in% node_names && t %in% node_names) || !nodes[t, f] %in% 1) next
      fc <- points.df$COMID[match(f, points.df$NODENAME)]; tc <- points.df$COMID[match(t, points.df$NODENAME)]
      path <- side_channel_route(fc, tc, nav, avoid = points.df$COMID)
      if (!is.null(path)) side_paths[[paste(f, t)]] <- path
    }
  }
  n_found <- nrow(div_add) + length(side_paths)
  if (n_found < n_approved)
    warning(n_approved - n_found, " approved side-channel edges are not found by find_divergence_edges()")
  for (k in seq_len(nrow(div_add))) {
    nodes[div_add$TO_NODE[k], div_add$FROM_NODE[k]] <- 1   # rows = child (TO), columns = parent (FROM)
  }
 
####### completed network creation ############################
  sink()

###### Create edge list ###############################################
  print("Creating edge list ...")
  
  check <- melt(nodes,id.vars = 1:ncol(nodes)) 
  check <- check %>% dplyr::filter(value != 0) # 
  
  Edge_List <- data.frame(FROM_NODE = check[,2], 
                          TO_NODE = check[,1]) #, 
                        #  Edgeval = check[,3]) equals 1 
  
  Edge_List <- Edge_List %>% dplyr::mutate(EDGE_LENGTHKM = NA) 
  NHDFlowlines_Visited <- list()
  
  # side-channel edges are measured along their own side route (divergence_route())
  div_key   <- paste(div_all$FROM_NODE, div_all$TO_NODE)
  node_comid <- setNames(points.df$COMID, points.df$NODENAME)
  for(i in 1 : dim(Edge_List)[1]){
    
    pair <- paste(Edge_List$FROM_NODE[i], Edge_List$TO_NODE[i])
    k <- match(pair, div_key)
    side_path <- if (pair %in% names(side_paths)) side_paths[[pair]] else if (is.na(k)) NULL else
      divergence_route(node_comid[[as.character(div_all$FROM_NODE[k])]], div_all$SPLIT_COMID[k],
                       node_comid[[as.character(div_all$TO_NODE[k])]], nav)
    x <- create_edges(df = as.matrix(Edge_List[i,1:2]), 
                      nodeinfo = points.df, 
                      NHDdata = NHDdata, 
                      Flowline.df = Flowline.df,
                      nav=nav, path = side_path)
    
    Edge_List$EDGE_LENGTHKM[i] <- x$EDGELENGTH 
    NHDFlowlines_Visited[[i]] <- x$NHDflowlines_btw
    
  #  print(i)
    rm(x)
  }
  
  
  check_edge <- which(Edge_List$EDGE_LENGTHKM < 0)
  
  if(length(check_edge) > 0){Edge_List <- Edge_List[- check_edge,]}
  # Remove edge with <0 length ! these are few duplicate edges

  # drop edges whose FROM sits on a flowline with no downstream link (isolated starts; no route exists)
  vaa <- NHDdata$flowlines
  from_comid <- points.df$COMID[match(Edge_List$FROM_NODE, points.df$NODENAME)]
  to_comid   <- points.df$COMID[match(Edge_List$TO_NODE,   points.df$NODENAME)]
  isolated   <- (vaa$DNHYDROSEQ[match(from_comid, vaa$COMID)] %in% 0) & from_comid != to_comid
  lost_start <- as.character(Edge_List$FROM_NODE[isolated])
  Edge_List  <- Edge_List[!isolated, ]
  Edge_List$EDGE_TYPE <- ifelse(paste(Edge_List$FROM_NODE, Edge_List$TO_NODE) %in%
                                c(paste(div_all$FROM_NODE, div_all$TO_NODE), names(side_paths)), "divergence", "main")
  
  
  # add more attributes from points.df  
  # Pointtype 
  tmp1 <- match(Edge_List$FROM_NODE,points.df$NODENAME)
  Edge_List$FROM_NODETYPE <- points.df$POINTTYPE[tmp1] 
  
  tmp2 <- match(Edge_List$TO_NODE,points.df$NODENAME)
  Edge_List$TO_NODETYPE <- points.df$POINTTYPE[tmp2]
  
  # COMID 
  tmp1 <- match(Edge_List$FROM_NODE,points.df$NODENAME)
  Edge_List$FROM_COMID <- points.df$NEAREST_LINE_ID[tmp1] 
  
  tmp2 <- match(Edge_List$TO_NODE,points.df$NODENAME)
  Edge_List$TO_COMID <- points.df$NEAREST_LINE_ID[tmp2] 
  

  # LevelPathID 
  tmp1 <- match(Edge_List$FROM_NODE,points.df$NODENAME)
  Edge_List$FROM_LEVELPATHI <- points.df$LEVELPATHI[tmp1] 
  
  tmp2 <- match(Edge_List$TO_NODE,points.df$NODENAME)
  Edge_List$TO_LEVELPATHI <- points.df$LEVELPATHI[tmp2] 
  
  
  # Node Name 
  tmp1 <- match(Edge_List$FROM_NODE,points.df$NODENAME)
  Edge_List$FROM_NODE_NAME <- points.df$NAME[tmp1]
  
  
  tmp2 <- match(Edge_List$TO_NODE,points.df$NODENAME)
  Edge_List$TO_NODE_NAME <- points.df$NAME[tmp2]
  
  # add network end points at the end 
  logfile <- read.delim('logfile.txt',header = F)
  logfile1 <-  as.list(t(logfile))  
  
  tmp1 <- unlist(lapply(logfile1,function(s){grep("To Node :  ",s,value=T)}))
  end.node.ids <- gsub("From Node : |To Node :  ","",tmp1)
  end.node.ids <- unique(as.numeric(end.node.ids))
  end.node.ids <- end.node.ids[!is.na(end.node.ids)]
  
  end.points <- points.df[end.node.ids,]
  
 com <- which(end.points$IDS %in% Edge_List$FROM_NODE) ; # this can happen because some nodes are visited for minor connection and major connection
 if (length(com)) end.points <- end.points[-com,]   # x[-integer(0), ] would drop every row

 # nodes whose only downstream edge was an isolated-start edge (dropped above) but that still have an upstream
 # neighbour end their chain: list them as terminal
 lost_start <- setdiff(intersect(lost_start, as.character(Edge_List$TO_NODE)), c(as.character(Edge_List$FROM_NODE), end.points$IDS))
 end.points <- rbind(end.points, points.df[points.df$NODENAME %in% lost_start, ])

 # nodes with no edge and no terminal role (e.g. their only edge was an isolated-start edge,
 # dropped above): returned separately so every input node is accounted for
 connected <- unique(c(as.character(Edge_List$FROM_NODE), as.character(Edge_List$TO_NODE), end.points$IDS))
 isolated.points <- points.df[!points.df$NODENAME %in% connected, ]
 if (nrow(isolated.points) > 0)
   message(nrow(isolated.points), " node(s) have no network connection; see isolated_nodes")

 check1 <- length(as.character(unique(c(Edge_List$FROM_NODE))))
 check2 <- length(unique(c(end.points$IDS)))
 
NN <- length(unique(c(as.character(Edge_List$TO_NODE), 
                 end.points$IDS,
                 as.character(Edge_List$FROM_NODE),
                 isolated.points$NODENAME)))
 
status = ifelse(NN == dim(points.df)[1], 'TRUE','Check logfile') 
  
  # RETURN 
  return(list(edge_list = Edge_List, 
              connectivity = nodes,
              combined_Points = points.df,
              joined_flowline = Flowline.df, 
              terminal_nodes = end.points,
              isolated_nodes = isolated.points,   # nodes with no edge (no route on NHDPlusV2)
              status = status,
              visited_flowline = NHDFlowlines_Visited, # for each edge (could be HUGE) 
              visited_index.list = visited_index.list, 
              visited.nodes = visited.nodes, 
              missed.nodes = missed.nodes,
              check_edge = check_edge,
              logfile = logfile1))
}
