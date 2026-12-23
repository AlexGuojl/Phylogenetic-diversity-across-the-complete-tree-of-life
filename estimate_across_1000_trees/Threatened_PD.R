##threatened PD:

##1000 trees are stored in the following path:_____________

##For each complete tree:
   # delete "EX","EW" species
   #calculate PD for "Testudines","Amphibia","Crocodylidae","Lepidosauria","Actinopterygii","Mammalia","Aves"

    #find all threatened species
      #threatened_ott <- iucn$ott[
       # iucn$status_code %in%
        #  c("VU", "EN", "CR", "RE")]
      #remove_labels <- sub_tree$tip.label[sub_tree$tip.ott %in% threatened_ott] 
    #calculate remaining_PD using tree that removed all threatened species only for "Testudines","Amphibia","Crocodylidae","Lepidosauria","Actinopterygii","Mammalia","Aves"
    #calculate threatened PD by PD-remaining_PD


    #find all threatened species in a worse circumstance
      #threatened_status_w <- c("VU",  "EN",  "CR",  "RE",  "DD")
      #threatened_ott_w <- iucn$ott[iucn$status_code %in% threatened_status_w]
      #missing_ott <- sub_tree$tip.ott[!(sub_tree$tip.ott %in% iucn$ott)]
      #remove_ott_w <- unique(c(threatened_ott_w, missing_ott))
      #calculate remaining_PD_W using tree that removed all threatened species (worse) only for "Testudines","Amphibia","Crocodylidae","Lepidosauria","Actinopterygii","Mammalia","Aves"
      #calculate threatened PD by PD-remaining_PD_W

#store the result in 2 dataframes: each tree has 7 threatened_pd and 7 threatened_pd_w
#all the pd contain the branch connect the parent node to its closest ancestor


library(ape)
library(dplyr)


############################################################
# Load IUCN
############################################################

iucn <- read.csv(
  "/Users/alexgjl/dated-complete-tree/config/latest_iucn_2025.csv",
  stringsAsFactors = FALSE
)


leaves_table <- read.csv(
  "/Users/alexgjl/Desktop/third_submission_to_nc/updated_fields/updated_ordered_leaves_3.0.csv",
  stringsAsFactors = FALSE
)


ott_name <- select(
  leaves_table,
  ott,
  name
)


iucn <- merge(
  iucn,
  ott_name,
  by="ott",
  all.x=TRUE
)


iucn <- select(
  iucn,
  ott,
  name,
  status_code
)



############################################################
# tree files
############################################################


tree_files <- list.files(
  "/Volumes/PortableSSD/equal_splits_both",
  pattern="\\.tre$",
  full.names=TRUE
)



############################################################
# target clades
############################################################




############################################################
# calculate PD for every node
############################################################


calc_PD_all_nodes <- function(tree, remove_tips=NULL){
  n_tips <- Ntip(tree)
  n_nodes <- n_tips + tree$Nnode
  if(length(remove_tips)>0){
    alive <- rep(TRUE,n_tips)
    alive[remove_tips] <- FALSE
  }else{
    alive <- rep(TRUE,n_tips)
  }
  
  tree_post <- reorder(tree,"postorder")
  edges <- tree_post$edge

  branch.length <- numeric(n_nodes)
  branch.length[
    edges[,2]
  ] <- tree_post$edge.length
  # number of surviving descendants
  desc_alive <- numeric(n_nodes)
  desc_alive[1:n_tips] <- alive
  PD <- numeric(n_nodes)
  for(i in seq_len(nrow(edges))){
    parent <- edges[i,1]
    child  <- edges[i,2]
    desc_alive[parent] <-
      desc_alive[parent] +
      desc_alive[child]
    
    PD[parent] <-
      PD[parent]+
      PD[child]+
      branch.length[child] *
      (desc_alive[child]>0)
  }
  return(
    PD + branch.length
  )
}



############################################################
# storage
############################################################
df_threatened_PD <- matrix(NA,  nrow=length(target_clades), ncol=1000,
  dimnames=list(target_clades,NULL))
df_threatened_PD_w <- df_threatened_PD

############################################################
# main loop
############################################################
for(t in 1:1000){
  cat("Tree:",t,"\n")
  tree <- read.tree(
    tree_files[t]
  )
  ################################################
  # OTT
  ################################################
  tree$tip.ott <- as.numeric(
    sub(".*_ott([0-9]+)$",
      "\\1",tree$tip.label))
  ################################################
  # remove EX EW
  ################################################
  drop <- tree$tip.label[
    tree$tip.ott %in%  iucn$ott[iucn$status_code %in%
          c("EX","EW")]]
  
  if(length(drop)>0){
    tree <- drop.tip(tree,  drop,
      collapse.singles=TRUE)}
  tree$tip.ott <- as.numeric(sub(".*_ott([0-9]+)$", "\\1",  tree$tip.label))
  
  ################################################
  # PD all nodes
  ################################################
  PD_all <- calc_PD_all_nodes(tree)
  
  ################################################
  # threatened
  ################################################
  threatened_ott <- iucn$ott[
    iucn$status_code %in%
      c(
        "VU",
        "EN",
        "CR",
        "RE"
      )
  ]

  remove_tips <- which(
    tree$tip.ott %in%
      threatened_ott
  )
  
  PD_remaining <- calc_PD_all_nodes(
    tree,
    remove_tips
  )

  Threat_PD <- PD_all-PD_remaining
  
  ################################################
  # worse
  ################################################

  threatened_ott_w <- iucn$ott[
    iucn$status_code %in%
      c("VU", "EN", "CR", "RE", "DD")]
  missing_ott <- tree$tip.ott[
    !(tree$tip.ott %in% iucn$ott)
  ]
  
  remove_tips_w <- which(
    tree$tip.ott %in%
      unique(
        c(
          threatened_ott_w,
          missing_ott
        )
      )
  )

  PD_remaining_w <- calc_PD_all_nodes(
    tree,
    remove_tips_w
  )
  
  Threat_PD_w <- PD_all-PD_remaining_w

  ################################################
  # extract seven nodes
  ################################################
  node_names <- sub(
    "_ott[0-9]+$",
    "",
    tree$node.label
  )
  
  
  
  for(clade in target_clades){
    id <- which(
      node_names==clade
    )
    if(length(id)==1){
      node <- Ntip(tree)+id
      df_threatened_PD[
        clade,t
      ] <-
        Threat_PD[node]
      df_threatened_PD_w[
        clade,t
      ] <-
        Threat_PD_w[node]
    }
  }

  rm(tree)
  gc()
}



############################################################
# dataframe
############################################################


df_threatened_PD <-
  as.data.frame(df_threatened_PD)

df_threatened_PD_w <-
  as.data.frame(df_threatened_PD_w)

colnames(df_threatened_PD) <-
  paste0(
    "tree_",
    1:1000
  )

colnames(df_threatened_PD_w) <-
  paste0(
    "tree_",
    1:1000
  )



#calculate median value
df_threatened_PD$median <- apply(
  df_threatened_PD, 1,  median,  na.rm = TRUE)

df_threatened_PD_w$median <- apply(
  df_threatened_PD_w, 1,  median,  na.rm = TRUE)

write.csv(
  df_threatened_PD,
  "/Users/alexgjl/Desktop/Dated_tree_paper/threatened_PD.csv"
)

write.csv(
  df_threatened_PD_w,
  "/Users/alexgjl/Desktop/Dated_tree_paper/threatened_PD_worse.csv"
)



t_med<-select(df_threatened_PD,median)
tw_med<-select(df_threatened_PD_w,median)



