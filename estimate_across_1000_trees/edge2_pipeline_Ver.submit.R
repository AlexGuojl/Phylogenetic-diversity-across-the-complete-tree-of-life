
######### Modified EDGE2 calculation code #########

# Original code by Rikki Gumbs
# Modified by Ruth Brown
# Adapted to run with predictions by Rikki Gumbs and Felix Forest
#
# This version uses leaf_label for direct IUCN matching.
# ED, ED2, EDGE2 and PD calculations are retained.
# ePD includes the clade stem branch.
#
# submit3.0 fixes (2026-12-26):
#   1. Fixed the `for (t in 1:2))` syntax error and run all 1000 trees.
#   2. Trees are processed and written in the same 12 batches as the
#      existing submit2.0 result files (<lo>_<hi>, e.g. 1_85, 86_171, ...).
#      For every batch the five tables are written directly to
#      <output_root>/<metric>/<lo>_<hi>_tree_*.csv with columns tree_<t>
#      using the GLOBAL tree index, which is exactly the layout that
#      calculate_median.R reads.
#      (The old single write.csv(complete_tree_*) design needs ~120 GB of
#      disk and >50 GB of RAM for all 1000 trees; batching keeps memory to
#      one batch and lets a single batch be rerun.)
#      Optional CLI: Rscript edge2_pipeline_Ver.submit3.0.R [batch_id ...]
#      e.g. `... 1` only computes trees 1-85. No argument = all batches.
#   3. OTT ids stay character strings. Previously as.numeric() followed by
#      as.character() turned 7000000 into "7e+06", so the
#      Asgard_group_ott7000000 clade (PD/ePD) could not be mapped and got NA.
#   4. IUCN table guards: stop if status_code contains '|' (ambiguous
#      multi-ID rows) in addition to the duplicated-leaf_label stop.
#      /Volumes/PortableSSD/updated_IUCN/tree_species_iucn_2026_2.csv is
#      unique per leaf_label after the disambiguation in build_tree_iucn.py.
#      Because every leaf now has a single status, the EX/EW drop via
#      leaf_label is unambiguous (382 tips: 306 EX + 76 EW).
#
# Output root can be overridden with the environment variable
# EDGE2_OUTPUT_ROOT (default: /Volumes/PortableSSD/updated_seed_results).

library(ape)
library(dplyr)

# ============================================================
# 1. Reproducibility
# ============================================================

set.seed(12345)


# ============================================================
# 2. Extinction probability settings
# ============================================================

pext.vals <- data.frame(
  rl.cat = rev(c("CR", "EN", "VU", "NT", "LC")),
  pext = rev(c(0.97, 0.97/2, 0.97/4, 0.97/8, 0.97/16))
)


GE.2.calc <- function(pext) {
  
  iucn <- sample(1:5, size = 1000000, replace = TRUE)
  
  data <- data.frame(
    species = seq_len(1000000),
    pext = pext$pext[iucn]
  )
  
  data <- data[order(data$pext), ]
  data$rank <- seq_len(nrow(data))
  
  rank <- c(0, with(data, tapply(rank, pext, median)))
  pext.tap <- c(0, pext$pext)
  
  rank.sq <- rank^2
  rank.cub <- rank^3
  rank.qu <- rank^4
  
  model <- lm(pext.tap ~ rank + rank.sq + rank.cub + rank.qu)
  
  data$rank.sq <- data$rank^2
  data$rank.cub <- data$rank^3
  data$rank.qu <- data$rank^4
  data$rank.quu <- data$rank^5
  
  data$rank.pext <- predict(model, data)
  
  data$rank.pext[data$rank.pext <= 0] <- 0.0001
  data$rank.pext[data$rank.pext >= 1] <- 0.9999
  
  pext.LC <- data.frame(
    RL.cat = "LC",
    pext = data$rank.pext[data$pext == pext.tap[2]]
  )
  
  pext.NT <- data.frame(
    RL.cat = "NT",
    pext = data$rank.pext[data$pext == pext.tap[3]]
  )
  
  pext.VU <- data.frame(
    RL.cat = "VU",
    pext = data$rank.pext[data$pext == pext.tap[4]]
  )
  
  pext.EN <- data.frame(
    RL.cat = "EN",
    pext = data$rank.pext[data$pext == pext.tap[5]]
  )
  
  pext.CR <- data.frame(
    RL.cat = "CR",
    pext = data$rank.pext[data$pext == pext.tap[6]]
  )
  
  pext.obj <- rbind(
    pext.CR,
    pext.EN,
    pext.VU,
    pext.NT,
    pext.LC
  )
  
  pext.obj.sample <- NULL
  
  for (i in unique(pext.obj$RL.cat)) {
    
    a <- pext.obj$pext[pext.obj$RL.cat == i]
    
    if (median(a) < pext$pext[pext$rl.cat == i]) {
      
      while (median(a) < pext$pext[pext$rl.cat == i]) {
        a <- a[-sample(seq_along(a), 50, prob = rev(a))]
      }
      
    } else {
      
      while (median(a) > pext$pext[pext$rl.cat == i]) {
        a <- a[-sample(seq_along(a), 50, prob = a)]
      }
      
    }
    
    pext.obj.sample <- rbind(
      pext.obj.sample,
      data.frame(RL.cat = i, pext = a)
    )
  }
  
  return(pext.obj.sample)
}


# Generate extinction probability distribution
pext.dist <- GE.2.calc(pext.vals)


# ============================================================
# 3. Read input data
# ============================================================

start_time <- Sys.time()

tree_files <- list.files(
  "/Volumes/PortableSSD/equal_splits_both",
  pattern = "\\.tre$",
  full.names = TRUE
)

if (length(tree_files) == 0) {
  stop("No tree files found in the specified directory.")
}


# Read the updated IUCN table
iucn <- read.csv(
  file = "/Volumes/PortableSSD/updated_IUCN/tree_species_iucn_2026_2.csv",
  stringsAsFactors = FALSE
)

# Check required columns
required_columns <- c("leaf_label", "status_code")

if (!all(required_columns %in% colnames(iucn))) {
  stop(
    "The IUCN table must contain both 'leaf_label' and 'status_code' columns."
  )
}

# Retain only the columns required for IUCN status assignment
iucn <- iucn %>%
  select(leaf_label, status_code)

iucn$leaf_label <- trimws(as.character(iucn$leaf_label))
iucn$status_code <- as.character(iucn$status_code)

# Check missing and duplicated leaf labels
if (any(is.na(iucn$leaf_label)) || any(iucn$leaf_label == "")) {
  stop("Missing or empty leaf_label values found in the IUCN table.")
}

if (anyDuplicated(iucn$leaf_label)) {
  duplicated_labels <- unique(
    iucn$leaf_label[
      duplicated(iucn$leaf_label) |
        duplicated(iucn$leaf_label, fromLast = TRUE)
    ]
  )
  
  stop(
    paste(
      "Duplicated leaf_label values found in the IUCN table:",
      paste(head(duplicated_labels, 10), collapse = ", ")
    )
  )
}

# Guard against pipe-joined multi-ID status rows (pre-disambiguation table)
if (any(grepl("|", iucn$status_code, fixed = TRUE))) {
  stop(
    paste(
      "status_code contains '|' (pipe-joined multi-ID rows).",
      "Use the disambiguated tree_species_iucn_2026_2.csv",
      "(build_tree_iucn.py)."
    )
  )
}


# ============================================================
# 4. ED calculation (Faith ED)
# ============================================================

ED_calculation <- function(tree) {
  
  # Reorder tree
  tree_post <- reorder(tree, "postorder")
  edges_post <- tree_post$edge
  
  n_tips <- length(tree$tip.label)
  n_nodes <- n_tips + tree$Nnode
  
  # Branch lengths
  branch.length <- numeric(n_nodes)
  branch.length[edges_post[, 2]] <- tree_post$edge.length
  
  # Postorder: descendant count
  desc_count <- numeric(n_nodes)
  desc_count[1:n_tips] <- 1
  
  for (i in seq_len(nrow(edges_post))) {
    
    parent <- edges_post[i, 1]
    child <- edges_post[i, 2]
    
    desc_count[parent] <- desc_count[parent] + desc_count[child]
  }
  
  # Preorder: ED
  edges_pre <- edges_post[nrow(edges_post):1, ]
  
  ED <- numeric(n_nodes)
  
  root <- n_tips + 1
  ED[root] <- 0
  
  for (i in seq_len(nrow(edges_pre))) {
    
    p <- edges_pre[i, 1]
    c <- edges_pre[i, 2]
    
    ED[c] <- ED[p] + branch.length[c] / desc_count[c]
  }
  
  return(list(
    ED = ED[1:n_tips],
    desc_count = desc_count,
    branch.length = branch.length
  ))
  
}  # Faith ED


# ============================================================
# 5. Combined ED2 / EDGE2 / PD / ePD calculation
# ============================================================

EDGE_PD_combined <- function(tree, sp.pext) {
  
  tree_post <- reorder(tree, "postorder")
  edges_post <- tree_post$edge
  
  n_tips <- length(tree$tip.label)
  n_nodes <- n_tips + tree$Nnode
  
  # Branch lengths
  branch.length <- numeric(n_nodes)
  branch.length[edges_post[, 2]] <- tree_post$edge.length
  
  
  # ----------------------------------------------------------
  # Species-level extinction probabilities
  # ----------------------------------------------------------
  
  idx <- match(tree$tip.label, sp.pext$label)
  pext_tips <- sp.pext$pext[idx]
  
  if (anyNA(pext_tips)) {
    stop("Some tree tips have no matched pext value.")
  }
  
  
  # ----------------------------------------------------------
  # Postorder: pext_product + PD + ePD
  # ----------------------------------------------------------
  
  pext_product <- rep(1, n_nodes)
  pext_product[1:n_tips] <- pext_tips
  
  PD_all <- numeric(n_nodes)
  ePD_all <- numeric(n_nodes)
  
  for (i in seq_len(nrow(edges_post))) {
    
    parent <- edges_post[i, 1]
    child <- edges_post[i, 2]
    bl <- tree_post$edge.length[i]
    
    # Probability that all descendant species of the parent
    # node go extinct
    pext_product[parent] <-
      pext_product[parent] * pext_product[child]
    
    # PD below the parent node
    PD_all[parent] <-
      PD_all[parent] + PD_all[child] + bl
    
    # Expected PD loss on the child branch and all branches below it
    ePD_all[parent] <-
      ePD_all[parent] +
      ePD_all[child] +
      bl * pext_product[child]
  }
  
  
  # ----------------------------------------------------------
  # Preorder: ED2 / EDGE2
  # ----------------------------------------------------------
  
  edges_pre <- edges_post[nrow(edges_post):1, ]
  
  ed2_inter <- numeric(n_nodes)
  ED <- numeric(n_nodes)
  EDGE <- numeric(n_nodes)
  
  root <- n_tips + 1
  
  ed2_inter[root] <-
    branch.length[root] * pext_product[root]
  
  for (i in seq_len(nrow(edges_pre))) {
    
    p <- edges_pre[i, 1]
    c <- edges_pre[i, 2]
    
    if (c <= n_tips) {
      
      ED[c] <- branch.length[c] +
        ed2_inter[p] / pext_tips[c]
      
      EDGE[c] <- pext_tips[c] * ED[c]
      
    } else {
      
      ed2_inter[c] <- ed2_inter[p] +
        branch.length[c] * pext_product[c]
      
    }
  }
  
  
  # ----------------------------------------------------------
  # Node mapping for clade PD / ePD extraction
  # (names are character OTT ids, e.g. "7000000")
  # ----------------------------------------------------------
  
  node_labels <- tree$node.label
  
  ott <- sub(".*ott([0-9]+).*", "\\1", node_labels)
  
  ott_map <- setNames(
    seq_along(node_labels) + n_tips,
    ott
  )
  
  
  return(list(
    ED = ED[1:n_tips],
    EDGE = EDGE[1:n_tips],
    PD_all = PD_all,
    ePD_all = ePD_all,
    pext_product = pext_product,
    ott_map = ott_map,
    branch.length = branch.length
  ))
  
}


# ============================================================
# 6. Batch setup
# ============================================================

output_root <- Sys.getenv(
  "EDGE2_OUTPUT_ROOT",
  unset = "/Volumes/PortableSSD/updated_seed_results"
)

n_trees <- length(tree_files)

# Same 12 batch boundaries as the existing submit2.0 batch files, so that
# calculate_median.R (expects <lo>_<hi>_tree_*.csv with columns
# tree_1..tree_1000) works on the new results without modification.
if (n_trees == 1000L) {
  batch_ranges <- list(
    c(1, 85), c(86, 171), c(172, 257), c(258, 343),
    c(344, 429), c(430, 515), c(516, 601), c(602, 687),
    c(688, 773), c(774, 859), c(860, 945), c(946, 1000)
  )
} else {
  batch_ranges <- lapply(
    split(seq_len(n_trees), ceiling(seq_len(n_trees) / 86)),
    range
  )
}

# Optional CLI: select batches, e.g. `Rscript script.R 1 3` -> batches 1 and 3
args <- commandArgs(trailingOnly = TRUE)

if (length(args) > 0) {
  batch_sel <- suppressWarnings(as.integer(args))
  if (anyNA(batch_sel) ||
      any(batch_sel < 1L | batch_sel > length(batch_ranges))) {
    stop(
      "Invalid batch index. Valid indices: 1..",
      length(batch_ranges)
    )
  }
} else {
  batch_sel <- seq_along(batch_ranges)
}

for (d in c("ED2", "EDGE2", "Faith_ED", "PD", "ePD")) {
  dir.create(
    file.path(output_root, d),
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# ============================================================
# 7. Process phylogenetic trees, batch by batch
# ============================================================

for (b in batch_sel) {
  
  lo <- batch_ranges[[b]][1]
  hi <- batch_ranges[[b]][2]
  
  cat(
    sprintf(
      "===== Batch %d/%d: trees %d-%d =====\n",
      b, length(batch_ranges), lo, hi
    )
  )
  
  df_ed_final <- NULL
  df_edge_final <- NULL
  df_faith_ed_final <- NULL
  
  pd_store <- list()
  epd_store <- list()
  ott_store <- list()
  
  for (t in lo:hi) {
    
    k <- t - lo + 1L
    
    cat("Tree:", t, "\n")
    
    tree_file <- tree_files[t]
    
    if (is.na(tree_file) || tree_file == "" || !file.exists(tree_file)) {
      cat("Skip invalid tree file:", tree_file, "\n")
      next
    }
    
    tree <- read.tree(tree_file)
    
    if (!inherits(tree, "phylo")) {
      cat("Skip non-phylo tree:", tree_file, "\n")
      next
    }
    
    
    # ----------------------------------------------------------
    # Extract tip OTTs
    # OTT is retained for clade mapping and cross-tree alignment.
    # It is NOT used for IUCN status matching.
    # ----------------------------------------------------------
    
    tree$tip.ott <- as.numeric(
      sub(".*_ott([0-9]+)$", "\\1", tree$tip.label)
    )
    
    
    # ----------------------------------------------------------
    # Drop EX / EW species using leaf_label
    # ----------------------------------------------------------
    
    extinct_leaf_labels <- iucn$leaf_label[
      iucn$status_code %in% c("EX", "EW")
    ]
    
    drop_labels <- intersect(
      tree$tip.label,
      extinct_leaf_labels
    )
    
    tree <- drop.tip(
      tree,
      drop_labels,
      collapse.singles = TRUE
    )
    
    # Re-extract tip OTTs after dropping EX/EW species
    tree$tip.ott <- as.numeric(
      sub(".*_ott([0-9]+)$", "\\1", tree$tip.label)
    )
    
    
    # ----------------------------------------------------------
    # IUCN mapping: direct leaf_label matching
    # ----------------------------------------------------------
    
    df <- data.frame(
      Species = tree$tip.label,
      stringsAsFactors = FALSE
    )
    
    # Direct matching:
    # tree$tip.label <-> iucn$leaf_label
    idx <- match(
      df$Species,
      iucn$leaf_label
    )
    
    df$status_code <- iucn$status_code[idx]
    
    
    # Report unmatched tips
    unmatched_labels <- df$Species[is.na(idx)]
    
    if (length(unmatched_labels) > 0) {
      
      cat(
        "Warning:",
        length(unmatched_labels),
        "tree tips have no matching IUCN leaf_label in tree",
        t, "\n"
      )
      
      if (t == 1) {
        cat(
          "Examples of unmatched labels:",
          paste(head(unmatched_labels, 10), collapse = "; "),
          "\n"
        )
      }
    }
    
    
    # ----------------------------------------------------------
    # Convert IUCN categories
    # ----------------------------------------------------------
    
    draw <- df$status_code
    
    draw[draw %in% c("LR/nt", "LR/cd")] <- "NT"
    draw[draw %in% c("LR/lc")] <- "LC"
    draw[draw == "RE"] <- "CR"
    draw[draw == "DD"] <- NA
    
    
    # ----------------------------------------------------------
    # Assign extinction probabilities
    # ----------------------------------------------------------
    
    set.seed(t)
    
    df$pext <- NA_real_
    
    pool_CR <- pext.dist$pext[pext.dist$RL.cat == "CR"]
    pool_EN <- pext.dist$pext[pext.dist$RL.cat == "EN"]
    pool_VU <- pext.dist$pext[pext.dist$RL.cat == "VU"]
    pool_NT <- pext.dist$pext[pext.dist$RL.cat == "NT"]
    pool_LC <- pext.dist$pext[pext.dist$RL.cat == "LC"]
    
    pool_ALL <- pext.dist$pext
    
    py_sample <- function(x, n) {
      x[sample.int(length(x), n, replace = TRUE)]
    }
    
    fill_pext <- function(cond, pool) {
      
      idx <- which(cond)
      
      if (length(idx) > 0) {
        df$pext[idx] <<- py_sample(pool, length(idx))
      }
    }
    
    fill_pext(draw == "CR", pool_CR)
    fill_pext(draw == "EN", pool_EN)
    fill_pext(draw == "VU", pool_VU)
    fill_pext(draw == "NT", pool_NT)
    fill_pext(draw == "LC", pool_LC)
    
    # Unmatched species and DD species are sampled from the overall pool
    fill_pext(is.na(draw), pool_ALL)
    
    
    # ----------------------------------------------------------
    # Species extinction probability table
    # ----------------------------------------------------------
    
    sp.pext <- data.frame(
      label = tree$tip.label,
      pext = df$pext
    )
    
    
    # ----------------------------------------------------------
    # Main calculations
    # ----------------------------------------------------------
    
    res <- EDGE_PD_combined(tree, sp.pext)
    ed_res <- ED_calculation(tree)
    
    
    # ----------------------------------------------------------
    # Node mapping
    # ----------------------------------------------------------
    
    labels <- tree$node.label
    
    # Keep OTT ids as character strings (do NOT convert to numeric):
    # as.character(as.numeric("7000000")) gives "7e+06" and would fail to
    # match names(res$ott_map), giving NA for clades with OTT >= 1e5.
    ott_list <- sub(
      ".*_ott([0-9]+)$",
      "\\1",
      labels[grepl("_ott[0-9]+$", labels)]
    )
    
    nodes <- res$ott_map[ott_list]
    
    
    # ----------------------------------------------------------
    # Extract clade PD
    # Includes the incoming stem branch
    # ----------------------------------------------------------
    
    pd_vec <- rep(NA_real_, length(nodes))
    epd_vec <- rep(NA_real_, length(nodes))
    
    valid_pd <- !is.na(nodes) &
      nodes > 0 &
      nodes <= length(res$PD_all)
    
    pd_vec[valid_pd] <-
      res$PD_all[nodes[valid_pd]] +
      res$branch.length[nodes[valid_pd]]
    
    
    # ----------------------------------------------------------
    # Extract clade ePD
    # Includes the incoming stem branch
    # ----------------------------------------------------------
    
    valid_epd <- !is.na(nodes) &
      nodes > 0 &
      nodes <= length(res$ePD_all) &
      nodes <= length(res$pext_product) &
      nodes <= length(res$branch.length)
    
    if (any(valid_epd)) {
      
      clade_nodes <- as.integer(nodes[valid_epd])
      
      epd_vec[valid_epd] <-
        res$ePD_all[clade_nodes] +
        res$branch.length[clade_nodes] *
        res$pext_product[clade_nodes]
    }
    
    
    # ----------------------------------------------------------
    # Initialize species-level result tables (first tree of batch)
    # ----------------------------------------------------------
    
    if (is.null(df_ed_final)) {
      
      df_ed_final <- data.frame(
        Species = df$Species
      )
      
      df_edge_final <- data.frame(
        Species = df$Species
      )
      
      df_faith_ed_final <- data.frame(
        Species = df$Species
      )
    }
    
    
    # ----------------------------------------------------------
    # ED2
    # ----------------------------------------------------------
    
    ed_map <- setNames(
      res$ED,
      tree$tip.label
    )
    
    df_ed_final[[paste0("tree_", t)]] <-
      ed_map[df_ed_final$Species]
    
    
    # ----------------------------------------------------------
    # EDGE2
    # ----------------------------------------------------------
    
    edge_map <- setNames(
      res$EDGE,
      tree$tip.label
    )
    
    df_edge_final[[paste0("tree_", t)]] <-
      edge_map[df_edge_final$Species]
    
    
    # ----------------------------------------------------------
    # Faith ED
    # ----------------------------------------------------------
    
    faith_map <- setNames(
      ed_res$ED,
      tree$tip.label
    )
    
    df_faith_ed_final[[paste0("tree_", t)]] <-
      faith_map[df_faith_ed_final$Species]
    
    
    # ----------------------------------------------------------
    # Store clade-level PD / ePD
    # ----------------------------------------------------------
    
    pd_store[[k]] <- pd_vec
    epd_store[[k]] <- epd_vec
    ott_store[[k]] <- ott_list
    
    
    # ----------------------------------------------------------
    # Clean up
    # ----------------------------------------------------------
    
    rm(tree, res, ed_res)
    gc()
    
  }
  
  
  # ----------------------------------------------------------
  # Combine PD and ePD values across the trees of this batch
  # ----------------------------------------------------------
  
  lens <- sapply(ott_store, length)
  
  if (length(lens) == 0 || all(lens == 0)) {
    stop(sprintf("No valid tree results were generated in batch %d.", b))
  }
  
  ref_id <- which.max(lens)
  
  master_ott <- ott_store[[ref_id]]
  
  df_pd_final <- data.frame(
    ott = master_ott
  )
  
  df_epd_final <- data.frame(
    ott = master_ott
  )
  
  for (k in seq_len(hi - lo + 1L)) {
    
    t <- lo + k - 1L
    
    ott_vec <- ott_store[[k]]
    pd_vec <- pd_store[[k]]
    epd_vec <- epd_store[[k]]
    
    if (is.null(ott_vec) || length(ott_vec) == 0) {
      
      df_pd_final[[paste0("tree_", t)]] <- NA_real_
      df_epd_final[[paste0("tree_", t)]] <- NA_real_
      
      next
    }
    
    # Original PD alignment
    pd_map <- setNames(
      pd_vec,
      ott_vec
    )
    
    df_pd_final[[paste0("tree_", t)]] <-
      pd_map[master_ott]
    
    
    # Revised ePD alignment
    epd_map <- setNames(
      epd_vec,
      ott_vec
    )
    
    df_epd_final[[paste0("tree_", t)]] <-
      epd_map[master_ott]
  }
  
  # write OTT ids as integers (same format as the existing batch files)
  df_pd_final$ott <- as.integer(df_pd_final$ott)
  df_epd_final$ott <- as.integer(df_epd_final$ott)
  
  
  # ----------------------------------------------------------
  # Save batch outputs
  # ----------------------------------------------------------
  
  write.csv(
    x = df_epd_final,
    file = file.path(
      output_root, "ePD",
      sprintf("%d_%d_tree_ePD_2.0.csv", lo, hi)
    ),
    row.names = FALSE
  )
  
  write.csv(
    x = df_pd_final,
    file = file.path(
      output_root, "PD",
      sprintf("%d_%d_tree_pd_2.0.csv", lo, hi)
    ),
    row.names = FALSE
  )
  
  write.csv(
    x = df_ed_final,
    file = file.path(
      output_root, "ED2",
      sprintf("%d_%d_tree_ed2_2.0.csv", lo, hi)
    ),
    row.names = FALSE
  )
  
  write.csv(
    x = df_edge_final,
    file = file.path(
      output_root, "EDGE2",
      sprintf("%d_%d_tree_edge2_2.0.csv", lo, hi)
    ),
    row.names = FALSE
  )
  
  write.csv(
    x = df_faith_ed_final,
    file = file.path(
      output_root, "Faith_ED",
      sprintf("%d_%d_tree_ed_2.0.csv", lo, hi)
    ),
    row.names = FALSE
  )
  
  cat(
    sprintf(
      "Batch %d saved: trees %d-%d to %s\n",
      b, lo, hi, output_root
    )
  )
  
  rm(
    df_pd_final, df_epd_final,
    df_ed_final, df_edge_final, df_faith_ed_final,
    pd_store, epd_store, ott_store
  )
  gc()
}


# ============================================================
# 8. Finish
# ============================================================

end_time <- Sys.time()

running_time <- as.numeric(
  difftime(end_time, start_time, units = "hours")
)

cat(
  "Total running time:",
  round(running_time, 3),
  "hours\n"
)

cat("Analysis completed.\n")


# ============================================================
# 9. Clean up
# ============================================================

rm(list = ls())
