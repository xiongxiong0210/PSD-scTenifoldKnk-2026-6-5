###############################################################################
# Paper 5 - Step 9: Pairwise Virtual KO (Sequential Double KO)
# GSE276202 Peri-infarct Recovery GRN
# 55 pairs: C(11 Recovery Network genes, 2)
# Approach: Sequential KO — remove geneA, then KO geneB on the residual matrix
# Classifies: Synergistic | Additive | Redundant interactions
###############################################################################

.libPaths(c('D:/Rlibs/4.6', 'C:/Program Files/R/R-4.6.0/library'))

suppressPackageStartupMessages({
  library(Seurat)
  library(Matrix)
  library(scTenifoldKnk)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(igraph)
})

outdir <- "results/step9_pairwise_ko"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
FIG_DIR <- "figures"

cat("===== Step 9: Pairwise Virtual KO (Sequential Double KO) =====\n")
cat("Time:", as.character(Sys.time()), "\n\n")

# Load Seurat
merged <- readRDS("results/step2_localization/GSE276202_merged_annotated.rds")
merged <- JoinLayers(merged)

pi_cells <- colnames(merged)[merged$condition == "ibz"]
cat("PI cells:", length(pi_cells), "\n")

merged_sub <- subset(merged, cells = pi_cells)
merged_sub <- NormalizeData(merged_sub, normalization.method = "LogNormalize",
                             scale.factor = 10000)
merged_sub <- FindVariableFeatures(merged_sub, selection.method = "vst",
                                    nfeatures = 2000)
hvgs <- VariableFeatures(merged_sub)

# Load single KO DR data
master_dr <- read.csv("results/step3_ko/DR_gene_master_PSD.csv", stringsAsFactors = FALSE)
single_ko_dr <- split(master_dr$gene, master_dr$KO_Gene)

# 11 Recovery Network genes
RN_GENES <- c("Snhg11", "Meg3", "Nrg3", "Syt1", "Nrxn3", "Grin2a",
              "Csmd1", "Dlgap2", "Tenm2", "Rbfox1", "Erc2")

rn_matched <- intersect(RN_GENES, rownames(merged_sub))
cat("RN genes matched:", length(rn_matched), "\n")

all_genes <- union(hvgs, rn_matched)
cm <- GetAssayData(merged_sub, assay = "RNA", layer = "counts")
cm <- cm[all_genes, ]
cat("Matrix:", nrow(cm), "x", ncol(cm), "\n\n")

# Generate all pairwise combinations
pairs <- combn(rn_matched, 2, simplify = FALSE)
cat("Total pairs:", length(pairs), "\n\n")

###############################################################################
# Resume support
###############################################################################
results_file <- file.path(outdir, "Pairwise_KO_results.rds")
if (file.exists(results_file)) {
  results <- readRDS(results_file)
  done_pairs <- names(results)
  cat("Resuming:", length(done_pairs), "pairs already done\n\n")
} else {
  results <- list()
  done_pairs <- character(0)
}

###############################################################################
# Run sequential double KOs
#
# For each pair (A, B):
#   1. Remove A from count matrix → cm_noA
#   2. Run scTenifoldKnk(cm_noA, gKO = B) → DR_B|A
#   3. DR_double = DR_A ∪ DR_B|A
###############################################################################
to_do <- setdiff(seq_along(pairs), which(sapply(pairs, function(p) {
  paste(sort(p), collapse = "_")
}) %in% done_pairs))

if (length(to_do) > 0) {
  to_do_pairs <- pairs[to_do]
  cat("Running", length(to_do_pairs), "pairs...\n\n")
  
  for (i in seq_along(to_do_pairs)) {
    pair <- to_do_pairs[[i]]
    geneA <- pair[1]; geneB <- pair[2]
    pair_name <- paste(sort(c(geneA, geneB)), collapse = "_")
    
    cat(sprintf("[%d/%d] %s + %s  %s\n",
        i, length(to_do_pairs), geneA, geneB,
        format(Sys.time(), "%H:%M:%S")))
    
    # Remove geneA from matrix
    cm_noA <- cm[!rownames(cm) %in% geneA, ]
    
    res <- tryCatch({
      scTenifoldKnk(
        countMatrix = cm_noA,
        gKO = geneB,
        qc = FALSE,
        nc_nNet = 3,
        nc_nCells = min(200, ncol(cm_noA)),
        nc_nComp = 3,
        nc_scaleScores = TRUE,
        nc_symmetric = FALSE,
        nc_q = 0.9,
        td_K = 2,
        td_maxIter = 500,
        td_maxError = 1e-04,
        ma_nDim = 2,
        nCores = 1
      )
    }, error = function(e) {
      cat("  ERROR:", e$message, "\n")
      NULL
    })
    
    if (!is.null(res)) {
      dr <- res$diffRegulation
      n_dr <- if (!is.null(dr)) nrow(dr[dr$p.adj < 0.05, ]) else 0
      cat("  OK:", n_dr, "DR genes (sequential)\n")
      results[[pair_name]] <- list(
        sequential_dr = dr,
        geneA = geneA,
        geneB = geneB
      )
    }
    
    # Incremental save
    saveRDS(results, results_file)
    cat("  [SAVED]\n")
  }
}

cat("\n===== Pairwise KOs complete: ", length(results), "/", length(pairs), " =====\n\n")

###############################################################################
# Interaction Classification
###############################################################################
cat("===== Interaction Classification =====\n\n")

pairwise_summary <- data.frame(
  Pair = character(),
  GeneA = character(),
  GeneB = character(),
  N_DR_double = integer(),
  N_DR_A = integer(),
  N_DR_B = integer(),
  N_Overlap_A_B = integer(),
  N_Unique_double = integer(),
  Synergy_Score = numeric(),
  Interaction_Type = character(),
  stringsAsFactors = FALSE
)

for (pair_name in names(results)) {
  res <- results[[pair_name]]
  geneA <- res$geneA
  geneB <- res$geneB
  
  # Single KO DR genes (from Step3)
  dr_A <- unique(single_ko_dr[[geneA]])
  dr_B <- unique(single_ko_dr[[geneB]])
  if (is.null(dr_A)) dr_A <- character(0)
  if (is.null(dr_B)) dr_B <- character(0)
  
  # Sequential KO: DR_B|A
  seq_dr <- res$sequential_dr
  dr_B_given_A <- if (!is.null(seq_dr)) {
    unique(seq_dr$gene[seq_dr$p.adj < 0.05])
  } else {
    character(0)
  }
  
  # Combined double KO effect: DR_A ∪ DR_B|A
  dr_double <- unique(c(dr_A, dr_B_given_A))
  
  n_dr_double <- length(dr_double)
  n_dr_A <- length(dr_A)
  n_dr_B <- length(dr_B)
  overlap_A_B <- length(intersect(dr_A, dr_B))
  union_A_B <- unique(c(dr_A, dr_B))
  
  # Unique to double KO
  unique_double <- setdiff(dr_double, union_A_B)
  n_unique <- length(unique_double)
  
  # Synergy Score
  if (n_dr_double > 0) {
    synergy_score <- n_unique / n_dr_double
  } else {
    synergy_score <- 0
  }
  
  # Classify
  if (synergy_score >= 0.5) {
    itype <- "Synergistic"
  } else if (synergy_score >= 0.2) {
    itype <- "Additive"
  } else {
    itype <- "Redundant"
  }
  
  pairwise_summary <- rbind(pairwise_summary, data.frame(
    Pair = pair_name,
    GeneA = geneA,
    GeneB = geneB,
    N_DR_double = n_dr_double,
    N_DR_A = n_dr_A,
    N_DR_B = n_dr_B,
    N_Overlap_A_B = overlap_A_B,
    N_Unique_double = n_unique,
    Synergy_Score = round(synergy_score, 3),
    Interaction_Type = itype,
    stringsAsFactors = FALSE
  ))
}

pairwise_summary <- pairwise_summary[order(-pairwise_summary$Synergy_Score), ]
write.csv(pairwise_summary, file.path(outdir, "Pairwise_Interaction_Summary.csv"),
          row.names = FALSE)

# Summary
cat("\nInteraction Type Distribution:\n")
type_counts <- table(pairwise_summary$Interaction_Type)
print(type_counts)

cat("\nTop 10 Synergistic Pairs:\n")
syn <- pairwise_summary %>% filter(Interaction_Type == "Synergistic")
if (nrow(syn) > 0) {
  print(head(syn, 10)[, c("GeneA", "GeneB", "N_DR_double", "N_Unique_double", "Synergy_Score")])
}

cat("\nTop 5 Redundant Pairs:\n")
red <- pairwise_summary %>% filter(Interaction_Type == "Redundant")
if (nrow(red) > 0) {
  print(head(red, 5)[, c("GeneA", "GeneB", "N_DR_double", "Synergy_Score")])
}

###############################################################################
# Visualizations
###############################################################################
cat("\n===== Generating Visualizations =====\n\n")

if (nrow(pairwise_summary) > 0) {
  # Synergy Heatmap
  genes_mat <- sort(rn_matched)
  synergy_mat <- matrix(NA, nrow = length(genes_mat), ncol = length(genes_mat))
  rownames(synergy_mat) <- genes_mat; colnames(synergy_mat) <- genes_mat
  
  for (i in 1:nrow(pairwise_summary)) {
    a <- pairwise_summary$GeneA[i]; b <- pairwise_summary$GeneB[i]
    s <- pairwise_summary$Synergy_Score[i]
    synergy_mat[a, b] <- s; synergy_mat[b, a] <- s
  }
  
  synergy_df <- as.data.frame(as.table(synergy_mat))
  colnames(synergy_df) <- c("GeneA", "GeneB", "Synergy_Score")
  synergy_df <- synergy_df[!is.na(synergy_df$Synergy_Score), ]
  synergy_df$GeneA <- factor(synergy_df$GeneA, levels = genes_mat)
  synergy_df$GeneB <- factor(synergy_df$GeneB, levels = genes_mat)
  
  p1 <- ggplot(synergy_df, aes(x = GeneA, y = GeneB, fill = Synergy_Score)) +
    geom_tile(color = "white", size = 0.5) +
    scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                         midpoint = 0.5, limits = c(0, 1),
                         name = "Synergy\nScore") +
    labs(title = "Pairwise Sequential KO Synergy Heatmap",
         subtitle = "1 = entirely novel | 0 = fully redundant",
         x = "", y = "") +
    theme_minimal(base_size = 11) +
    theme(axis.text.x = element_text(angle = 45, hjust = 1, face = "italic"),
          axis.text.y = element_text(face = "italic"),
          panel.grid = element_blank())
  
  pdf(file.path(FIG_DIR, "Fig6_Pairwise_KO_Synergy_Heatmap.pdf"), width = 10, height = 8)
  print(p1); dev.off()
  cat("  -> Fig6_Pairwise_KO_Synergy_Heatmap.pdf\n")
  
  # Interaction Type Bar Chart
  if (length(type_counts) > 0) {
    type_df <- as.data.frame(type_counts)
    colnames(type_df) <- c("Type", "Count")
    type_df$Type <- factor(type_df$Type, levels = c("Synergistic", "Additive", "Redundant"))
    
    p2 <- ggplot(type_df, aes(x = Type, y = Count, fill = Type)) +
      geom_bar(stat = "identity", width = 0.6) +
      scale_fill_manual(values = c("Synergistic" = "#E64B35", "Additive" = "#F39C12",
                                    "Redundant" = "#3498DB")) +
      geom_text(aes(label = Count), vjust = -0.5, size = 5) +
      labs(title = "Distribution of Pairwise Interaction Types",
           x = "", y = "Number of Gene Pairs") +
      theme_classic(base_size = 12) +
      theme(legend.position = "none")
    
    pdf(file.path(FIG_DIR, "Fig6_Pairwise_Interaction_Types.pdf"), width = 6, height = 5)
    print(p2); dev.off()
    cat("  -> Fig6_Pairwise_Interaction_Types.pdf\n")
  }
  
  # Synergy Network
  top_syn <- head(pairwise_summary %>% filter(Interaction_Type == "Synergistic"), 10)
  if (nrow(top_syn) > 0) {
    edges <- data.frame(
      from = top_syn$GeneA, to = top_syn$GeneB,
      weight = top_syn$Synergy_Score, stringsAsFactors = FALSE
    )
    g <- graph_from_data_frame(edges, directed = FALSE)
    
    pdf(file.path(FIG_DIR, "Fig6_Synergy_Network.pdf"), width = 9, height = 7)
    par(mar = c(0, 0, 2, 0))
    plot(g, layout = layout_with_fr(g),
         vertex.size = 18, vertex.color = "#E64B3580",
         vertex.frame.color = "#E64B35", vertex.label.cex = 0.9,
         vertex.label.font = 3, vertex.label.color = "black",
         edge.width = edges$weight * 5, edge.color = "#B2182B60",
         main = "Synergistic Pairwise KO Network\n(Top 10 Synergistic Pairs)")
    dev.off()
    cat("  -> Fig6_Synergy_Network.pdf\n")
  }
}

###############################################################################
# Detailed Report
###############################################################################
sink(file.path(outdir, "Pairwise_KO_Report.txt"))
cat("==========================================\n")
cat("Pairwise Virtual KO Analysis Report\n")
cat("==========================================\n\n")
cat("Total pairs tested:", nrow(pairwise_summary), "\n\n")

cat("--- Interaction Type Distribution ---\n")
print(type_counts)
cat("\n")

cat("--- Top 10 Synergistic Pairs ---\n")
top_syn_full <- head(pairwise_summary, 10)
for (i in 1:nrow(top_syn_full)) {
  cat(sprintf("  %s + %s: Synergy=%.2f | Double DR=%d | Unique=%d\n",
      top_syn_full$GeneA[i], top_syn_full$GeneB[i],
      top_syn_full$Synergy_Score[i],
      top_syn_full$N_DR_double[i],
      top_syn_full$N_Unique_double[i]))
}
cat("\n")

cat("--- Key Synergistic Interactions ---\n")
for (i in 1:nrow(top_syn_full)) {
  if (top_syn_full$Synergy_Score[i] >= 0.5) {
    pair_name <- top_syn_full$Pair[i]
    res <- results[[pair_name]]
    geneA <- top_syn_full$GeneA[i]; geneB <- top_syn_full$GeneB[i]
    dr_A <- unique(single_ko_dr[[geneA]])
    dr_B <- unique(single_ko_dr[[geneB]])
    if (is.null(dr_A)) dr_A <- character(0)
    if (is.null(dr_B)) dr_B <- character(0)
    
    seq_dr <- res$sequential_dr
    dr_B_given_A <- if (!is.null(seq_dr)) unique(seq_dr$gene[seq_dr$p.adj < 0.05]) else character(0)
    dr_double <- unique(c(dr_A, dr_B_given_A))
    unique_dr <- setdiff(dr_double, union(dr_A, dr_B))
    
    cat(sprintf("\n  %s + %s (Synergy=%.2f):\n", geneA, geneB, top_syn_full$Synergy_Score[i]))
    cat("    Novel DR genes:", paste(unique_dr, collapse = ", "), "\n")
  }
}

cat("\n--- Key Redundant Pairs ---\n")
red_full <- pairwise_summary[pairwise_summary$Interaction_Type == "Redundant", ]
for (i in 1:min(5, nrow(red_full))) {
  cat(sprintf("  %s + %s: Synergy=%.2f | Double DR=%d | Overlap=%d\n",
      red_full$GeneA[i], red_full$GeneB[i],
      red_full$Synergy_Score[i],
      red_full$N_DR_double[i],
      red_full$N_Overlap_A_B[i]))
}
sink()
cat("  -> Pairwise_KO_Report.txt\n")

cat("\n===== Step 9 Complete =====\n")
cat("Pairs:", nrow(pairwise_summary), "\n")
cat("Synergistic:", sum(pairwise_summary$Interaction_Type == "Synergistic"), "\n")
cat("Additive:", sum(pairwise_summary$Interaction_Type == "Additive"), "\n")
cat("Redundant:", sum(pairwise_summary$Interaction_Type == "Redundant"), "\n")
cat("Mean synergy:", round(mean(pairwise_summary$Synergy_Score), 3), "\n")