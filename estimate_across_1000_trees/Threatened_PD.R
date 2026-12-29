##threatened PD (2026-2 IUCN; tip.label <-> iucn$leaf_label matching)

## 2026-2 update:
##   - IUCN table: /Volumes/PortableSSD/updated_IUCN/tree_species_iucn_2026_2.csv
##     (one row per leaf_label, status_code already disambiguated, no "|" values)
##   - tips are matched by tree$tip.label == iucn$leaf_label (leaf labels only;
##     leaf OTT is NOT used - it can be 0000)
##   - target clades: ALL named clades whose tree$node.label has the format
##     "<name>_ott<digits>" (e.g. "Bacteria_ott844192", "Candidimonas_ott673147").
##     mrcaott... / mrcaimp / mrcapoly labels are NOT target clades.
##     The union of these labels across the 1000 trees is used as rows; a clade
##     absent (or collapsed after EX/EW removal) in a given tree stays NA there.
##     Row names keep the full node label (name + _ott), e.g. "Candidimonas_ott673147".
##   - outputs: /Volumes/PortableSSD/updated_seed_results2.0/threatened_PD.csv
##              /Volumes/PortableSSD/updated_seed_results2.0/threatened_PD_worse.csv

##1000 trees are stored in the following path:_____________

##For each complete tree:
   # delete "EX","EW" species
   #calculate PD for every named clade ("<name>_ott<digits>" node labels)

    #find all threatened species
      #threatened_label <- iucn$leaf_label[
      #  iucn$status_code %in%
      #    c("VU", "EN", "CR", "RE")]
      #remove_labels <- tree$tip.label[tree$tip.label %in% threatened_label]
    #calculate remaining_PD using tree that removed all threatened species for every named clade
    #calculate threatened PD by PD-remaining_PD

    #find all threatened species in a worse circumstance
      #threatened_status_w <- c("VU",  "EN",  "CR",  "RE",  "DD")
      #threatened_label_w <- iucn$leaf_label[iucn$status_code %in% threatened_status_w]
      #missing_label <- tree$tip.label[!(tree$tip.label %in% iucn$leaf_label)]
      #remove_label_w <- unique(c(threatened_label_w, missing_label))
      #calculate remaining_PD_W using tree that removed all threatened species (worse) for every named clade
      #calculate threatened PD by PD-remaining_PD_W

#store the result in 2 dataframes: each tree has threatened_pd and threatened_pd_w for every named clade
#all the pd contain the branch connect the parent node to its closest ancestor


library(ape)
library(dplyr)
library(data.table)
library(matrixStats)


############################################################
# Load IUCN (2026-2, matched table: leaf_label + status_code)
############################################################

iucn <- read.csv(
  "/Volumes/PortableSSD/updated_IUCN/tree_species_iucn_2026_2.csv",
  stringsAsFactors = FALSE
)


iucn <- select(
  iucn,
  leaf_label,
  status_code
)


stopifnot(nrow(iucn) > 0L, !anyDuplicated(iucn$leaf_label))


############################################################
# tree files
############################################################


tree_files <- list.files(
  "/Volumes/PortableSSD/equal_splits_both",
  pattern="\\.tre$",
  full.names=TRUE
)

n_trees <- 1000L
stopifnot(length(tree_files) >= n_trees)


############################################################
# target clades: all named clades, node.label matching "<name>_ott<digits>"
############################################################

# Regex for named/confirmed clades (e.g. "Bacteria_ott844192").
# It excludes "mrcaott50ott3311", "mrcaott1000029ott1000039", "mrcaimp", "mrcapoly".
named_clade_pattern <- "_ott[0-9]+$"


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

# The union of named-clade labels is built tree by tree (before EX/EW removal),
# so the matrices are preallocated and grown only if more labels appear.
all_clades <- character(0)
initial_cap <- 130000L
df_threatened_PD <- matrix(NA_real_, nrow=initial_cap, ncol=n_trees)
df_threatened_PD_w <- matrix(NA_real_, nrow=initial_cap, ncol=n_trees)

grow_storage <- function(needed_rows){
  if(needed_rows <= nrow(df_threatened_PD)) return(invisible(NULL))
  new_cap <- max(needed_rows, ceiling(nrow(df_threatened_PD) * 1.1))
  add <- new_cap - nrow(df_threatened_PD)
  df_threatened_PD <<- rbind(
    df_threatened_PD,
    matrix(NA_real_, nrow=add, ncol=n_trees)
  )
  df_threatened_PD_w <<- rbind(
    df_threatened_PD_w,
    matrix(NA_real_, nrow=add, ncol=n_trees)
  )
  invisible(NULL)
}

############################################################
# main loop
############################################################
for(t in seq_len(n_trees)){
  cat("Tree:",t,"\n")
  tree <- read.tree(
    tree_files[t]
  )

  ################################################
  # collect named clades (name + _ott<digits>) from raw node.label
  ################################################
  raw_labels <- tree$node.label
  is_named_raw <- !is.na(raw_labels) &
    grepl(named_clade_pattern, raw_labels)
  raw_named <- raw_labels[is_named_raw]
  new_clades <- unique(raw_named[!(raw_named %in% all_clades)])
  if(length(new_clades) > 0L){
    all_clades <- c(all_clades, new_clades)
    grow_storage(length(all_clades))
  }

  ################################################
  # remove EX EW (tip.label matched to iucn$leaf_label)
  ################################################
  drop <- tree$tip.label[
    tree$tip.label %in% iucn$leaf_label[iucn$status_code %in%
          c("EX","EW")]]
  
  if(length(drop)>0){
    tree <- drop.tip(tree,  drop,
      collapse.singles=TRUE)}
  
  ################################################
  # PD all nodes
  ################################################
  PD_all <- calc_PD_all_nodes(tree)
  
  ################################################
  # threatened
  ################################################
  threatened_label <- iucn$leaf_label[
    iucn$status_code %in%
      c(
        "VU",
        "EN",
        "CR",
        "RE"
      )
  ]

  remove_tips <- which(
    tree$tip.label %in%
      threatened_label
  )
  
  PD_remaining <- calc_PD_all_nodes(
    tree,
    remove_tips
  )

  Threat_PD <- PD_all-PD_remaining
  
  ################################################
  # worse
  ################################################

  threatened_label_w <- iucn$leaf_label[
    iucn$status_code %in%
      c("VU", "EN", "CR", "RE", "DD")]
  missing_label <- tree$tip.label[
    !(tree$tip.label %in% iucn$leaf_label)
  ]
  
  remove_tips_w <- which(
    tree$tip.label %in%
      unique(
        c(
          threatened_label_w,
          missing_label
        )
      )
  )

  PD_remaining_w <- calc_PD_all_nodes(
    tree,
    remove_tips_w
  )
  
  Threat_PD_w <- PD_all-PD_remaining_w

  ################################################
  # extract all named clade nodes present in this tree
  # (node.label format "<name>_ott<digits>"; mrcaott.../mrcaimp/mrcapoly excluded)
  ################################################
  node_labels <- tree$node.label
  is_named <- !is.na(node_labels) &
    grepl(named_clade_pattern, node_labels)
  present_clades <- node_labels[is_named]
  node_ids <- Ntip(tree) + which(is_named)

  if(anyDuplicated(present_clades)){
    stop("duplicated named clade node.label in tree ", t)
  }
  rows <- match(present_clades, all_clades)
  if(anyNA(rows)){
    stop("named clade not found in target clade list in tree ", t)
  }

  df_threatened_PD[rows, t] <- Threat_PD[node_ids]
  df_threatened_PD_w[rows, t] <- Threat_PD_w[node_ids]

  rm(tree)
  gc()
}



############################################################
# dataframe / output
############################################################

n_clades <- length(all_clades)
cat("Named clades (union across", n_trees, "trees):", n_clades, "\n")

ord <- order(all_clades)
clade_names <- all_clades[ord]
out_dir <- "/Volumes/PortableSSD/updated_seed_results2.0"

write_result <- function(mat, out_file){
  mat <- mat[ord, , drop=FALSE]
  colnames(mat) <- paste0("tree_", seq_len(n_trees))

  med <- rowMedians(mat, na.rm=TRUE)
  med[is.nan(med)] <- NA_real_

  cat(basename(out_file), ":",
      nrow(mat), "clades x", ncol(mat), "trees;",
      "NA cells:", sum(is.na(mat)), ";",
      "all-NA clades:", sum(rowSums(!is.na(mat)) == 0L), "\n")

  dt <- data.table(clade=clade_names)
  dt <- cbind(dt, as.data.table(mat))
  setnames(dt, c("", colnames(mat)))
  dt[, median := med]

  fwrite(dt, out_file, quote=TRUE, na="NA")
  invisible(NULL)
}

write_result(
  df_threatened_PD,
  file.path(out_dir, "threatened_PD.csv")
)
rm(df_threatened_PD)
gc()

write_result(
  df_threatened_PD_w,
  file.path(out_dir, "threatened_PD_worse.csv")
)
rm(df_threatened_PD_w)
gc()
