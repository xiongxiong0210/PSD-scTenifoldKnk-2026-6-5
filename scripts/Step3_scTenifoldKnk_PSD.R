###############################################################################
# Paper 5 - Step 3: scTenifoldKnk Virtual KO (Incremental Save)
# GSE276202 Peri-infarct Recovery GRN
# Saves after EACH KO — crash-proof
###############################################################################

.libPaths(c('D:/Rlibs/4.6', 'C:/Program Files/R/R-4.6.0/library'))

suppressPackageStartupMessages({
  library(Seurat)
  library(Matrix)
  library(scTenifoldKnk)
  library(ggplot2)
  library(dplyr)
})

outdir <- "results/step3_ko"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
FIG_DIR <- "figures"

cat("===== Step 3: scTenifoldKnk (Incremental) =====\n")
cat("Time:", as.character(Sys.time()), "\n\n")

# Load Seurat
merged <- readRDS("results/step2_localization/GSE276202_merged_annotated.rds")
merged <- JoinLayers(merged)

# Peri-infarct cells ONLY
pi_cells <- colnames(merged)[merged$condition == "ibz"]
cat("PI cells:", length(pi_cells), "\n")

merged_sub <- subset(merged, cells = pi_cells)
merged_sub <- NormalizeData(merged_sub, normalization.method = "LogNormalize",
                             scale.factor = 10000)
merged_sub <- FindVariableFeatures(merged_sub, selection.method = "vst",
                                    nfeatures = 3000)
hvgs <- VariableFeatures(merged_sub)

# KO genes — reduced to 25 most important
KO_GENES <- c(
  "Tlr4", "Tlr2", "Stat3", "Myd88", "Cd86", "Cebpb", "Cxcl16", "Casp1",
  "Apoe", "Hmox1", "Cldn5",
  "Bdnf", "Gap43", "Nrxn1", "Nrg1", "Robo2",
  "Fos", "Jun", "Egr1",
  "Syt1", "Snap25", "Dlg4", "Tubb3", "Map2",
  "Mctp2", "Arntl"
)

ko_matched <- intersect(KO_GENES, rownames(merged_sub))
cat("KO genes to test:", length(ko_matched), "\n")

all_genes <- union(hvgs, ko_matched)
cm <- GetAssayData(merged_sub, assay = "RNA", layer = "counts")
cm <- cm[all_genes, ]
cat("Matrix:", nrow(cm), "x", ncol(cm), "\n\n")

###############################################################################
# Load previous progress (resume support)
###############################################################################
results_file <- file.path(outdir, "scTenifoldKnk_PSD_results.rds")
if (file.exists(results_file)) {
  results <- readRDS(results_file)
  done_genes <- names(results)
  cat("Resuming:", length(done_genes), "already done\n")
  cat("Done:", paste(done_genes, collapse=", "), "\n\n")
} else {
  results <- list()
  done_genes <- character(0)
}

###############################################################################
# Run KOs with incremental save
###############################################################################
to_do <- setdiff(ko_matched, done_genes)
cat("Remaining:", length(to_do), "KOs\n\n")

for (i in seq_along(to_do)) {
  gene <- to_do[i]
  n_done <- length(results) + i
  cat(sprintf("[%d/%d] KO: %-10s %s\n", n_done, length(ko_matched), gene,
              format(Sys.time(), "%H:%M:%S")))
  
  res <- tryCatch({
    scTenifoldKnk(
      countMatrix = cm,
      gKO = gene,
      qc = FALSE,
      nc_nNet = 3,
      nc_nCells = min(200, ncol(cm)),
      nc_nComp = 3,
      nc_scaleScores = TRUE,
      nc_symmetric = FALSE,
      nc_q = 0.9,
      td_K = 3,
      td_maxIter = 1000,
      td_maxError = 1e-05,
      ma_nDim = 2,
      nCores = 1
    )
  }, error = function(e) {
    cat("  ERROR:", e$message, "\n")
    NULL
  })
  
  if (!is.null(res)) {
    results[[gene]] <- res
    n_dr <- nrow(res$diffRegulation)
    cat("  OK:", n_dr, "DR genes\n")
  }
  
  # SAVE after EVERY KO
  saveRDS(results, results_file)
  cat("  [SAVED]\n")
}

cat("\n===== All KOs complete: ", length(results), "/", length(ko_matched), " =====\n")

###############################################################################
# Recovery Network
###############################################################################
all_dr <- list()
for (gene in names(results)) {
  dr <- results[[gene]]$diffRegulation
  if (!is.null(dr) && nrow(dr) > 0) {
    dr$KO_Gene <- gene
    dr_sig <- dr[dr$p.adj < 0.05, ]
    if (nrow(dr_sig) > 0) all_dr[[gene]] <- dr_sig
  }
}

if (length(all_dr) > 0) {
  master_dr <- do.call(rbind, all_dr)
  write.csv(master_dr, file.path(outdir, "DR_gene_master_PSD.csv"), row.names = FALSE)
  
  gene_ko_breadth <- master_dr %>%
    group_by(gene) %>%
    summarise(N_KO = n_distinct(KO_Gene), Mean_FC = mean(abs(FC), na.rm = TRUE),
              .groups = "drop") %>%
    arrange(desc(N_KO), desc(Mean_FC))
  
  n_kos <- length(unique(master_dr$KO_Gene))
  threshold <- max(2, ceiling(n_kos * 0.5))
  rn <- gene_ko_breadth %>% filter(N_KO >= threshold)
  
  cat("\nRecovery Network (>= ", threshold, "/", n_kos, "): ", nrow(rn), " genes\n")
  cat(paste(head(rn$gene, 20), collapse=", "), "\n")
  write.csv(rn, file.path(outdir, "Recovery_Network_Core.csv"), row.names = FALSE)
  
  top <- head(rn, 20)
  p <- ggplot(top, aes(x = reorder(gene, N_KO), y = N_KO, fill = Mean_FC)) +
    geom_bar(stat = "identity") + coord_flip() +
    scale_fill_gradient(low = "#4DBBD5", high = "#E64B35") +
    labs(title = "PSD Recovery Network — Top 20",
         subtitle = paste0("GSE276202 Peri-infarct | KO breadth >= ", threshold),
         x = "", y = "KO Breadth") +
    theme_bw(base_size = 11) + theme(axis.text.y = element_text(face = "italic"))
  
  pdf(file.path(FIG_DIR, "Fig3_Recovery_Network.pdf"), width = 10, height = 7)
  print(p); dev.off()
}

cat("\n===== Step 3 Complete =====\n")
cat("KOs:", length(results), "| Recovery Network:", if(exists("rn")) nrow(rn) else 0, "\n")