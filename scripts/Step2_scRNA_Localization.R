###############################################################################
# Paper 5 - Step 2: scRNA-seq Cell-Type Localization (GSE276202 修复期)
# GSE276202: Weber RZ et al. 2025, J Neuroinflammation
# Mouse photothrombotic stroke, 1 MONTH post-injury (REPAIR PHASE)
# 
# 3 samples:
#   GSM8493161_stroke  — stroke infarct core
#   GSM8493162_ibz     — peri-infarct (ischemic border zone)
#   GSM8493163_contra  — contralateral intact cortex
###############################################################################

# .libPaths for R-4.6.0
.libPaths(c('D:/Rlibs/4.6', 'C:/Program Files/R/R-4.6.0/library'))

cat("==========================================\n")
cat("Paper 5 - Step 2: scRNA-seq Cell-Type Localization\n")
cat("GSE276202: Stroke Repair Phase snRNA-seq Atlas\n")
cat("==========================================\n\n")

suppressPackageStartupMessages({
  library(Seurat)
  library(Matrix)
  library(ggplot2)
  library(patchwork)
  library(dplyr)
})

outdir <- "results/step2_localization"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
FIG_DIR <- "figures"
if (!dir.exists(FIG_DIR)) dir.create(FIG_DIR, recursive = TRUE)

###############################################################################
# 2A. Load GSE276202 data
###############################################################################

cat("--- 2A. Loading GSE276202 snRNA-seq ---\n")

DATA_DIR <- "data/GSE276202_Stroke_Repair"

samples <- list(
  stroke = "GSM8493161_stroke",
  ibz    = "GSM8493162_ibz",
  contra = "GSM8493163_contra"
)

set.seed(42)
seu_list <- list()

for (nm in names(samples)) {
  prefix <- samples[[nm]]
  cat("  Loading:", nm, "(", prefix, ") ...\n")
  
  bc_file  <- file.path(DATA_DIR, paste0(prefix, "_barcodes.tsv.gz"))
  ft_file  <- file.path(DATA_DIR, paste0(prefix, "_features.tsv.gz"))
  mtx_file <- file.path(DATA_DIR, paste0(prefix, "_norm_counts.mtx.gz"))
  
  if (!file.exists(mtx_file)) {
    cat("    ERROR: Missing", mtx_file, "\n")
    next
  }
  
  # Read barcodes
  barcodes <- read.table(bc_file, stringsAsFactors = FALSE)[, 1]
  
  # Read features (genes) — handle both 1-col and 3-col formats
  features <- read.table(ft_file, stringsAsFactors = FALSE)
  if (ncol(features) >= 2) {
    feature_names <- make.unique(features[, 2])
  } else {
    feature_names <- make.unique(features[, 1])
  }
  
  # Read matrix
  counts <- readMM(mtx_file)
  
  # Assign row/col names
  rownames(counts) <- feature_names
  colnames(counts) <- paste0(nm, "_", barcodes)
  
  cat("    Dimensions:", nrow(counts), "genes x", ncol(counts), "cells\n")
  
  # Create Seurat object
  seu <- CreateSeuratObject(counts = counts, project = nm,
                             min.cells = 3, min.features = 200)
  seu$condition <- nm
  seu$tissue <- ifelse(nm == "stroke", "Stroke_Infarct",
                ifelse(nm == "ibz", "Peri_infarct", "Intact_Cortex"))
  
  cat("    After QC:", ncol(seu), "cells\n")
  seu_list[[nm]] <- seu
}

if (length(seu_list) == 0) {
  stop("No samples loaded!")
}

merged <- merge(seu_list[[1]], seu_list[-1])
cat("\n  Total merged cells:", ncol(merged), "\n")
cat("  Genes:", nrow(merged), "\n")

# Sample distribution
for (nm in names(samples)) {
  n <- sum(merged$condition == nm)
  cat(sprintf("    %s: %d cells\n", nm, n))
}

###############################################################################
# 2B. Cell-Type Annotation
###############################################################################

cat("\n--- 2B. Cell-Type Annotation ---\n")

merged <- NormalizeData(merged, normalization.method = "LogNormalize", 
                         scale.factor = 10000)
merged <- FindVariableFeatures(merged, selection.method = "vst", nfeatures = 2000)
merged <- ScaleData(merged, features = rownames(merged))
merged <- RunPCA(merged, features = VariableFeatures(merged), npcs = 30)
merged <- FindNeighbors(merged, dims = 1:20)
merged <- FindClusters(merged, resolution = 0.5)
merged <- RunUMAP(merged, dims = 1:20)
merged <- JoinLayers(merged)

# Canonical brain cell type markers (mouse)
canonical_markers <- list(
  Microglia       = c("Cx3cr1", "Tmem119", "P2ry12", "Csf1r", "Aif1", "Itgam"),
  Astrocyte       = c("Aqp4", "Gfap", "Slc1a3", "Aldh1l1", "S100b"),
  Endothelial     = c("Cldn5", "Pecam1", "Cdh5", "Tek", "Flt1"),
  Neuron          = c("Rbfox3", "Syt1", "Snap25", "Tubb3", "Map2"),
  Oligodendrocyte = c("Mbp", "Mog", "Plp1", "Olig1", "Olig2", "Sox10")
)

# Score-based annotation
marker_scores <- list()
for (ct in names(canonical_markers)) {
  markers_present <- intersect(canonical_markers[[ct]], rownames(merged))
  cat("  ", ct, ":", length(markers_present), "/",
      length(canonical_markers[[ct]]), "markers\n")
  
  if (length(markers_present) > 0) {
    expr_data <- GetAssayData(merged, assay = "RNA", layer = "data")[
      markers_present, , drop = FALSE]
    marker_scores[[ct]] <- if (nrow(expr_data) > 1) {
      colMeans(as.matrix(expr_data))
    } else {
      as.numeric(expr_data)
    }
  }
}

score_matrix <- do.call(cbind, marker_scores)
ct_assign <- apply(score_matrix, 1, function(x) {
  ct <- names(which.max(x))
  if (max(x) < 0.1) return("Unknown")
  return(ct)
})

merged$cell_type <- ct_assign
ct_dist <- table(merged$cell_type)
cat("\n  Cell type distribution:\n")
for (nm in names(sort(ct_dist, decreasing = TRUE))) {
  cat(sprintf("    %-16s: %6d cells (%5.1f%%)\n",
    nm, ct_dist[nm], ct_dist[nm] / sum(ct_dist) * 100))
}

###############################################################################
# 2C. UMAP Visualization
###############################################################################

cat("\n--- 2C. UMAP ---\n")

ct_colors <- c(
  "Microglia"       = "#E64B35",
  "Astrocyte"       = "#4DBBD5",
  "Endothelial"     = "#00A087",
  "Neuron"          = "#3C5488",
  "Oligodendrocyte" = "#7E6148",
  "Unknown"         = "#999999"
)

umap_coords <- Embeddings(merged, "umap")
umap_df <- data.frame(
  UMAP_1   = umap_coords[, 1],
  UMAP_2   = umap_coords[, 2],
  CellType = merged$cell_type,
  Tissue   = merged$tissue
)

p_ct <- ggplot(umap_df, aes(x = UMAP_1, y = UMAP_2, color = CellType)) +
  geom_point(size = 0.6, alpha = 0.7) +
  scale_color_manual(values = ct_colors) +
  labs(title = "GSE276202 — Stroke Repair Phase (1 Month Post-Injury)",
       subtitle = paste0(ncol(merged), " nuclei | ",
         length(setdiff(names(ct_dist), "Unknown")), " cell types")) +
  theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        legend.key.size = unit(0.3, "cm"))

p_tissue <- ggplot(umap_df, aes(x = UMAP_1, y = UMAP_2, color = Tissue)) +
  geom_point(size = 0.6, alpha = 0.7) +
  scale_color_manual(values = c(
    "Stroke_Infarct" = "#E64B35",
    "Peri_infarct"   = "#F39B7F",
    "Intact_Cortex"  = "#4DBBD5"
  )) +
  labs(title = "GSE276202 — by Tissue Region",
       subtitle = "Stroke | Peri-infarct (Recovery) | Intact (Control)") +
  theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank())

pdf(file.path(FIG_DIR, "Fig2_UMAP_CellTypes.pdf"), width = 14, height = 6)
print(p_ct + p_tissue)
dev.off()
cat("  UMAP saved.\n")

###############################################################################
# 2D. PSD DEG Cell-Type Localization
###############################################################################

cat("\n--- 2D. PSD DEG Cell-Type Localization ---\n")

deg_file <- "results/step1_deg/Core_PSD_DEG.csv"
if (!file.exists(deg_file)) {
  stop("Core_PSD_DEG.csv not found. Run Step 1 first.")
}

core_deg <- read.csv(deg_file, stringsAsFactors = FALSE)
cat("  Core DEGs:", nrow(core_deg), "\n")

# Convert human to mouse gene names
human_to_mouse <- function(g) {
  paste0(toupper(substr(g, 1, 1)), tolower(substr(g, 2, nchar(g))))
}
mouse_deg <- human_to_mouse(core_deg$Gene)

# Expression per cell type
expr_data <- GetAssayData(merged, assay = "RNA", layer = "data")
cell_types <- setdiff(names(ct_dist), "Unknown")

deg_expr_ct <- data.frame()
for (ct in cell_types) {
  ct_cells <- colnames(merged)[merged$cell_type == ct]
  if (length(ct_cells) < 10) next
  
  ct_expr <- expr_data[, ct_cells, drop = FALSE]
  
  for (i in seq_len(min(100, nrow(core_deg)))) {
    hg <- core_deg$Gene[i]
    mg <- mouse_deg[i]
    
    if (mg %in% rownames(ct_expr)) {
      avg <- mean(ct_expr[mg, ])
      pct <- sum(ct_expr[mg, ] > 0) / length(ct_cells) * 100
    } else if (hg %in% rownames(ct_expr)) {
      avg <- mean(ct_expr[hg, ])
      pct <- sum(ct_expr[hg, ] > 0) / length(ct_cells) * 100
    } else {
      avg <- 0; pct <- 0
    }
    
    deg_expr_ct <- rbind(deg_expr_ct, data.frame(
      Gene = hg, CellType = ct,
      AvgExpression = avg, PctExpressed = pct,
      Direction = core_deg$Direction[i],
      stringsAsFactors = FALSE
    ))
  }
}

# Assign each gene to its highest-expressing cell type
gene_ct_assign <- deg_expr_ct %>%
  group_by(Gene) %>%
  slice_max(AvgExpression, n = 1, with_ties = FALSE) %>%
  ungroup()

ct_gene_count <- gene_ct_assign %>%
  group_by(CellType) %>%
  summarise(N_Genes = n(), .groups = "drop") %>%
  arrange(desc(N_Genes))

cat("\n  DEGs per cell type:\n")
print(ct_gene_count)

###############################################################################
# 2E. Dot Plot
###############################################################################

cat("\n--- 2E. Dot Plot ---\n")

top_deg <- gene_ct_assign %>%
  arrange(desc(AvgExpression)) %>%
  head(20) %>%
  pull(Gene)

dot_data <- deg_expr_ct %>% filter(Gene %in% top_deg)

p_dot <- ggplot(dot_data, aes(x = CellType, y = Gene, 
                               size = PctExpressed, color = AvgExpression)) +
  geom_point() +
  scale_color_gradient(low = "#4DBBD5", high = "#E64B35", name = "Avg Expr") +
  scale_size_continuous(range = c(1, 6), name = "% Expressed") +
  labs(title = "PSD Recovery DEG Expression Across Brain Cell Types",
       subtitle = paste0("GSE276202 Repair Phase | Top ", length(top_deg),
                         " DEGs by expression"),
       x = "Cell Type", y = "Gene") +
  theme_bw(base_size = 11) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1),
        axis.text.y = element_text(face = "italic"))

pdf(file.path(FIG_DIR, "Fig2_DEG_DotPlot.pdf"), width = 10, height = 8)
print(p_dot)
dev.off()

###############################################################################
# 2F. Tissue-region cell proportion comparison
###############################################################################

cat("\n--- 2F. Tissue Region Proportion ---\n")

# Cell type proportions across tissue regions
ct_tissue <- table(merged$cell_type, merged$tissue)
ct_tissue <- ct_tissue[rownames(ct_tissue) != "Unknown", ]
ct_prop <- prop.table(ct_tissue, margin = 2)
ct_prop_df <- as.data.frame(ct_prop)
names(ct_prop_df) <- c("CellType", "Tissue", "Proportion")

p_prop <- ggplot(ct_prop_df, aes(x = Tissue, y = Proportion, fill = CellType)) +
  geom_bar(stat = "identity", position = "fill") +
  scale_fill_manual(values = ct_colors) +
  labs(title = "Cell-Type Composition by Tissue Region",
       subtitle = "Stroke vs Peri-infarct vs Intact — 1 Month Post-Injury",
       x = "", y = "Proportion") +
  theme_bw(base_size = 11)

pdf(file.path(FIG_DIR, "Fig2_CellType_Proportion.pdf"), width = 8, height = 6)
print(p_prop)
dev.off()

###############################################################################
# 2G. Save Results
###############################################################################

write.csv(gene_ct_assign, file.path(outdir, "DEG_CellType_Localization.csv"),
          row.names = FALSE)
write.csv(deg_expr_ct, file.path(outdir, "DEG_All_CellType_Expression.csv"),
          row.names = FALSE)
write.csv(ct_gene_count, file.path(outdir, "Genes_Per_CellType.csv"),
          row.names = FALSE)
saveRDS(merged, file.path(outdir, "GSE276202_merged_annotated.rds"))

# Save tissue region info for Step 3
region_info <- data.frame(
  cell_barcode = colnames(merged),
  cell_type    = merged$cell_type,
  tissue       = merged$tissue,
  condition    = merged$condition
)
write.csv(region_info, file.path(outdir, "cell_metadata.csv"), row.names = FALSE)

cat("\n==========================================\n")
cat("Step 2 Complete!\n")
cat("Cells:", ncol(merged), "\n")
cat("Cell types:", length(cell_types), "\n")
cat("DEGs localized:", nrow(gene_ct_assign), "\n")
cat("==========================================\n")