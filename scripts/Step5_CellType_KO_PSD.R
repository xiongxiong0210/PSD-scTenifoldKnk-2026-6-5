###############################################################################
# Paper 5 - Step 5: Cell-Type-Specific Virtual KO (PSD Recovery)
# Uses Step2 annotated Seurat — no re-annotation needed
# Priority: Microglia + Neuron (inflammation resolution + neuroplasticity)
# KO genes: Recovery Network core genes
###############################################################################

.libPaths(c('D:/Rlibs/4.6', 'C:/Program Files/R/R-4.6.0/library'))

suppressPackageStartupMessages({
  library(Seurat)
  library(Matrix)
  library(scTenifoldKnk)
  library(ggplot2)
  library(dplyr)
  library(patchwork)
  library(ragg)
})

outdir <- "results/step5_celltype_ko"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
FIG_DIR <- "figures"

cat("===== Step 5: Cell-Type-Specific Virtual KO =====\n")
cat("Time:", as.character(Sys.time()), "\n\n")

###############################################################################
# Load Step2 annotated Seurat + Recovery Network genes
###############################################################################
merged <- readRDS("results/step2_localization/GSE276202_merged_annotated.rds")
merged <- JoinLayers(merged)

rn <- read.csv("results/step3_ko/Recovery_Network_Core.csv")
rn_genes <- rn$gene
cat("Recovery Network KO genes:", length(rn_genes), "\n")
cat(paste(rn_genes, collapse=", "), "\n\n")

# Check cell types
ct_dist <- table(merged$cell_type)
cat("Cell types available:\n")
print(ct_dist)

# Focus on Microglia + Neuron (the key cell types for swallowing recovery)
priority_ct <- c("Microglia", "Neuron")
# Also run Astrocyte if enough cells
other_ct <- setdiff(names(ct_dist), c(priority_ct, "Unknown"))
other_ct <- other_ct[ct_dist[other_ct] >= 50]

###############################################################################
# Run KO per cell type with incremental save
###############################################################################
results_file <- file.path(outdir, "CellType_KO_results.rds")

if (file.exists(results_file)) {
  ct_results <- readRDS(results_file)
  done_keys <- names(ct_results)
  cat("Resuming:", length(done_keys), "already done\n\n")
} else {
  ct_results <- list()
  done_keys <- character(0)
}

PAL_CT <- c(
  Microglia = "#E64B35", Neuron = "#3C5488",
  Astrocyte = "#4DBBD5", Endothelial = "#00A087",
  Oligodendrocyte = "#7E6148"
)

for (ct in c(priority_ct, other_ct)) {
  ct_cells <- colnames(merged)[merged$cell_type == ct]
  cat(sprintf("\n=== %s: %d cells ===\n", ct, length(ct_cells)))
  
  if (length(ct_cells) < 50) {
    cat("  Too few cells, skipping\n")
    next
  }
  
  # Subset
  ct_seu <- subset(merged, cells = ct_cells)
  ct_seu <- NormalizeData(ct_seu, normalization.method = "LogNormalize", scale.factor = 10000)
  ct_seu <- FindVariableFeatures(ct_seu, selection.method = "vst", nfeatures = 500)
  hvgs_ct <- VariableFeatures(ct_seu)
  
  ko_matched <- intersect(rn_genes, rownames(ct_seu))
  cat(sprintf("  KO genes matched: %d/%d\n", length(ko_matched), length(rn_genes)))
  
  ct_seu <- JoinLayers(ct_seu)
  cm <- GetAssayData(ct_seu, assay = "RNA", layer = "counts")
  all_genes <- union(hvgs_ct, ko_matched)
  all_genes <- intersect(all_genes, rownames(cm))
  cm <- cm[all_genes, ]
  cat(sprintf("  Matrix: %d genes x %d cells\n", nrow(cm), ncol(cm)))
  
  for (gene in ko_matched) {
    key <- paste(ct, gene, sep = "_")
    if (key %in% done_keys) {
      cat(sprintf("  %-12s: SKIP (already done)\n", gene))
      next
    }
    
    cat(sprintf("  %-12s: KO...", gene))
    flush.console()
    
    res <- tryCatch({
      scTenifoldKnk(
        countMatrix = cm, gKO = gene, qc = FALSE,
        nc_nNet = 3, nc_nCells = min(200, ncol(cm)),
        nc_nComp = 3, nc_scaleScores = TRUE,
        nc_symmetric = FALSE, nc_q = 0.9,
        td_K = 2, td_maxIter = 500, td_maxError = 1e-04,
        ma_nDim = 2, nCores = 1
      )
    }, error = function(e) {
      cat(sprintf(" ERROR: %s\n", e$message))
      return(NULL)
    })
    
    if (!is.null(res)) {
      dr <- res$diffRegulation
      dr_sig <- dr[dr$p.adj < 0.05 & dr$gene != gene, ]
      n_dr <- nrow(dr_sig)
      cat(sprintf(" %d DR genes\n", n_dr))
      
      ct_results[[key]] <- list(
        cell_type = ct, ko_gene = gene, n_cells = ncol(cm),
        n_dr = n_dr, dr_genes = if (n_dr > 0) dr_sig$gene else character(0),
        dr_full = dr_sig
      )
    }
    
    # Save after each KO
    saveRDS(ct_results, results_file)
  }
}

cat(sprintf("\nTotal KO experiments: %d\n", length(ct_results)))

###############################################################################
# Summary
###############################################################################
if (length(ct_results) == 0) {
  cat("No results to summarize.\n")
  quit(save = "no")
}

ct_summary <- do.call(rbind, lapply(names(ct_results), function(k) {
  x <- ct_results[[k]]
  data.frame(CellType = x$cell_type, KO_Gene = x$ko_gene,
             N_Cells = x$n_cells, DR_Count = x$n_dr, stringsAsFactors = FALSE)
}))

# Per cell-type aggregation
ct_agg <- ct_summary %>%
  group_by(CellType) %>%
  summarise(
    N_KO = n(),
    Total_DR = sum(DR_Count),
    Mean_DR = round(mean(DR_Count), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(Mean_DR))

cat("\nCell-type KO summary:\n")
print(ct_agg)
write.csv(ct_summary, file.path(outdir, "CellType_KO_Summary.csv"), row.names = FALSE)
write.csv(ct_agg, file.path(outdir, "CellType_KO_Aggregated.csv"), row.names = FALSE)

###############################################################################
# Figure: Cell-type KO comparison
###############################################################################
cat("\n--- Generating Figure ---\n")

theme_pub <- function(base_size = 10) {
  theme_bw(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      panel.border = element_rect(linewidth = 0.6, color = "black", fill = NA),
      axis.text = element_text(size = base_size, color = "black"),
      axis.title = element_text(size = base_size + 1, face = "bold"),
      plot.title = element_text(size = base_size + 2, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = base_size - 1, hjust = 0.5, color = "grey30")
    )
}

# Panel A: Per-KO DR gene count by cell type
p1 <- ggplot(ct_summary, aes(x = KO_Gene, y = DR_Count, fill = CellType)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  scale_fill_manual(values = PAL_CT) +
  labs(title = "GRN Perturbation by Cell Type",
       subtitle = "Recovery Network genes KO'd in Microglia vs Neuron",
       x = "KO Gene", y = "DR Genes (FDR<0.05)") +
  theme_pub() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, face = "italic"))

# Panel B: Total DR per cell type
p2 <- ggplot(ct_agg, aes(x = reorder(CellType, -Total_DR), y = Total_DR, fill = CellType)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_text(aes(label = Total_DR), vjust = -0.5, size = 4) +
  scale_fill_manual(values = PAL_CT, guide = "none") +
  labs(title = "Total GRN Perturbation Impact",
       subtitle = "Microglia: inflammation | Neuron: neuroplasticity",
       x = "", y = "Total DR Genes") +
  theme_pub()

# Combine
fig_ct <- p1 / p2 +
  plot_layout(heights = c(1.5, 1)) +
  plot_annotation(
    title = "Cell-Type-Specific Recovery Network Perturbation",
    subtitle = sprintf("GSE276202 Peri-infarct | %d KO genes x %d cell types",
                       length(rn_genes), length(unique(ct_summary$CellType))),
    theme = theme(plot.title = element_text(size = 13, face = "bold", hjust = 0.5))
  )

agg_png(file.path(FIG_DIR, "FigS3_CellType_KO.png"), width = 14, height = 10,
        units = "in", res = 400, bg = "white")
print(fig_ct)
dev.off()

pdf(file.path(FIG_DIR, "FigS3_CellType_KO.pdf"), width = 14, height = 10)
print(fig_ct)
dev.off()

cat("Figure saved.\n")

###############################################################################
# Cell-type-specific DR gene overlap analysis
###############################################################################
cat("\n--- Cell-Type-Specific DR Genes ---\n")

ct_dr_sets <- list()
for (ct in unique(ct_summary$CellType)) {
  genes <- unique(unlist(lapply(names(ct_results), function(k) {
    x <- ct_results[[k]]
    if (x$cell_type == ct) x$dr_genes else NULL
  })))
  ct_dr_sets[[ct]] <- genes
  cat(sprintf("  %s: %d unique DR genes\n", ct, length(genes)))
}

if (length(ct_dr_sets) >= 2) {
  shared <- Reduce(intersect, ct_dr_sets)
  cat(sprintf("\n  Shared across all cell types: %d genes\n", length(shared)))
  if (length(shared) > 0) cat("  ", paste(shared, collapse=", "), "\n")
  
  for (i in 1:(length(ct_dr_sets)-1)) {
    for (j in (i+1):length(ct_dr_sets)) {
      ct1 <- names(ct_dr_sets)[i]
      ct2 <- names(ct_dr_sets)[j]
      s <- intersect(ct_dr_sets[[ct1]], ct_dr_sets[[ct2]])
      u <- union(ct_dr_sets[[ct1]], ct_dr_sets[[ct2]])
      jac <- if (length(u) > 0) length(s) / length(u) else 0
      cat(sprintf("  %s vs %s: %d shared, Jaccard=%.3f\n", ct1, ct2, length(s), jac))
    }
  }
}

cat("\n===== Step 5 Complete =====\n")
