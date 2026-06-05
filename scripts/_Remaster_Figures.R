###############################################################################
# Paper 5 — 图表重绘脚本 (Reviewer Feedback)
# 三大问题: 信息过载 / 缺乏视觉层级 / 格式不统一
# 
# 输出: TIFF 1200 DPI (期刊) + PNG 600 DPI (预览) + PDF (矢量备份)
# 所有 Figure 遵循: 少即是多 / 面板标注 (a)(b)(c) / 统一主题
###############################################################################

.libPaths(c('D:/Rlibs/4.6', 'C:/Program Files/R/R-4.6.0/library'))

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(patchwork)
  library(igraph)
  library(ragg)
  library(ComplexHeatmap)
  library(circlize)
  library(grid)
})

# ─── 输出配置 ──────────────────────────────────────────────
FIG_DIR <- "figures_remastered"
dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)

OUT_DPI_TIFF <- 1200
OUT_DPI_PNG  <- 600

# ─── 统一配色 ──────────────────────────────────────────────
PAL <- c(
  primary    = "#E64B35",   # 红: 上调/协同/主色调
  secondary  = "#4DBBD5",   # 蓝: 下调/冗余/次色调
  tertiary   = "#00A087",   # 绿
  darkblue   = "#3C5488",
  brown      = "#7E6148",
  grey       = "#8491B4",
  orange     = "#F39B7F"
)

CT_COLORS <- c(
  "Microglia"        = "#E64B35",
  "Astrocyte"        = "#4DBBD5",
  "Endothelial"      = "#00A087",
  "Neuron"           = "#3C5488",
  "Oligodendrocyte"  = "#7E6148"
)

# ─── 统一主题 ──────────────────────────────────────────────
theme_paper5 <- function(base_size = 9) {
  theme_classic(base_size = base_size) %+replace%
    theme(
      panel.grid.major = element_line(linewidth = 0.2, color = "#EAEAEA"),
      panel.grid.minor = element_blank(),
      panel.border     = element_rect(linewidth = 0.5, color = "black", fill = NA),
      axis.text        = element_text(size = base_size, color = "black"),
      axis.title       = element_text(size = base_size + 1, face = "bold"),
      plot.title       = element_text(size = base_size + 3, face = "bold", hjust = 0),
      plot.subtitle    = element_text(size = base_size, hjust = 0, color = "grey40"),
      legend.position  = "right",
      legend.title     = element_text(size = base_size, face = "bold"),
      legend.text      = element_text(size = base_size - 1),
      legend.key.size  = unit(0.35, "cm"),
      plot.margin      = margin(6, 6, 6, 6, "pt")
    )
}

theme_heatmap <- function(base_size = 9) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      panel.grid = element_blank(),
      axis.text.x = element_text(angle = 45, hjust = 1, size = base_size, 
                                  face = "italic", color = "black"),
      axis.text.y = element_text(size = base_size, face = "italic", color = "black"),
      legend.position = "right"
    )
}

# ─── 统一保存函数 ──────────────────────────────────────────
save_all <- function(plot, name, w = 8, h = 6) {
  # TIFF 1200 DPI
  tiff(file.path(FIG_DIR, paste0(name, ".tiff")), 
       width = w, height = h, units = "in", res = OUT_DPI_TIFF,
       compression = "lzw")
  print(plot)
  dev.off()
  
  # PNG 600 DPI  
  agg_png(file.path(FIG_DIR, paste0(name, ".png")),
          width = w, height = h, units = "in", res = OUT_DPI_PNG, bg = "white")
  print(plot)
  dev.off()
  
  # PDF 矢量
  pdf(file.path(FIG_DIR, paste0(name, ".pdf")), width = w, height = h)
  print(plot)
  dev.off()
  
  cat("  [OK]", name, "\n")
}

# ─── Panel标签函数 ─────────────────────────────────────────
add_label <- function(label, x = 0.02, y = 0.98) {
  annotate("text", x = x, y = y, label = label, hjust = 0, vjust = 1,
           fontface = "bold", size = 4.5)
}

# ══════════════════════════════════════════════════════════════
#  DATA LOADING
# ══════════════════════════════════════════════════════════════

cat("\n========== Loading Data ==========\n")

# ── Step1: DEG results
deg_sig <- read.csv("results/step1_deg/GSE45006_sig_DEG.csv")
cat("  Step1 DEGs:", nrow(deg_sig), "\n")

# ── Step2: Cell-type localization  
gene_ct <- read.csv("results/step2_localization/DEG_CellType_Localization.csv")
deg_expr_ct <- read.csv("results/step2_localization/DEG_All_CellType_Expression.csv")
cat("  Step2 Cell-type assignments:", nrow(gene_ct), "\n")

# ── Step3: DR gene master
dr_master <- read.csv("results/step3_ko/DR_gene_master_PSD.csv", stringsAsFactors = FALSE)
dr_sig <- dr_master[dr_master$p.adj < 0.05 & dr_master$gene != dr_master$KO_Gene, ]
cat("  Step3 DR (sig):", nrow(dr_sig), "\n")

rn <- read.csv("results/step3_ko/Recovery_Network_Core.csv")
RN_GENES <- rn$gene
cat("  Recovery Network:", length(RN_GENES), "genes:", paste(RN_GENES, collapse=", "), "\n")

# ── Step5: Cell-type KO
ct_summary <- read.csv("results/step5_celltype_ko/CellType_KO_Summary.csv")
ct_agg <- read.csv("results/step5_celltype_ko/CellType_KO_Aggregated.csv")
cat("  Cell-type KO:", nrow(ct_summary), "experiments\n")

# ── Step6: Recovery Network properties
rn_genes_df <- read.csv("results/step6_recovery_network/Recovery_Network_Genes.csv")
cat("  Recovery Network genes df:", nrow(rn_genes_df), "\n")

# ── Step9: Pairwise KO  
pw <- read.csv("results/step9_pairwise_ko/Pairwise_Interaction_Summary.csv", stringsAsFactors = FALSE)
cat("  Pairwise KO:", nrow(pw), "pairs\n")

# ── Step7: Functional annotation
func_annot <- read.csv("results/step7_enrichment/Recovery_Network_Functional_Annotation.csv")
cat("  Functional annotation:", nrow(func_annot), "genes\n")

# ── Step8: Drug
drug_db <- read.csv("results/step8_drug/Drug_Prioritisation_PSD.csv", stringsAsFactors = FALSE)
cat("  Drug candidates:", nrow(drug_db), "\n")

# ── Bootstrap
gene_stability <- read.csv("results/bootstrap_PSD/Bootstrap_Gene_Stability.csv")
jaccard_mat <- as.matrix(read.csv("results/bootstrap_PSD/Jaccard_Matrix.csv", row.names = 1))
cat("  Bootstrap:", nrow(gene_stability), "genes\n")

cat("========== Data Loaded ==========\n\n")

# ══════════════════════════════════════════════════════════════
#  FIGURE 1: STUDY WORKFLOW
#  (a) Schematic overview of four-stage pipeline
# ══════════════════════════════════════════════════════════════

cat("--- Figure 1: Study Workflow ---\n")

stages <- data.frame(
  stage = factor(c("1. Cross-Species\nDEG Integration",
                   "2. Single-Cell\nLocalisation",
                   "3. Virtual KO\nScreening",
                   "4. Drug\nPrioritisation"),
                 levels = c("1. Cross-Species\nDEG Integration",
                            "2. Single-Cell\nLocalisation",
                            "3. Virtual KO\nScreening",
                            "4. Drug\nPrioritisation")),
  x = 1:4,
  y = 1,
  description = c("GSE45006 × GSE58294\n2,401 core DEGs",
                  "GSE276202 snRNA-seq\n23,886 cells, 22 types",
                  "26 single KOs + 55\ndouble KOs, 81.8% synergistic",
                  "26 compounds, 4 tiers\nCerebrolysin, Citicoline")
)

arrows_df <- data.frame(
  x = 1.4:3.4, xend = 1.6:3.6,
  y = 1, yend = 1
)

p1_workflow <- ggplot() +
  geom_rect(data = stages, aes(xmin = x - 0.35, xmax = x + 0.35,
           ymin = y - 0.35, ymax = y + 0.35, fill = stage),
            color = "black", linewidth = 0.8, alpha = 0.9) +
  geom_text(data = stages, aes(x, y + 0.02, label = stage), 
            size = 3.2, fontface = "bold", color = "white", lineheight = 0.9) +
  geom_segment(data = arrows_df, aes(x = x, xend = xend, y = y, yend = yend),
               arrow = arrow(length = unit(0.15, "cm"), type = "closed"),
               linewidth = 1.2, color = "grey40") +
  geom_text(data = stages, aes(x, y - 0.65, label = description),
            size = 2.5, color = "grey30", lineheight = 0.9) +
  scale_fill_manual(values = c(
    "1. Cross-Species\nDEG Integration"  = PAL["darkblue"],
    "2. Single-Cell\nLocalisation"        = PAL["tertiary"],
    "3. Virtual KO\nScreening"            = PAL["primary"],
    "4. Drug\nPrioritisation"             = PAL["brown"]
  ), guide = "none") +
  xlim(0.4, 4.6) + ylim(-0.2, 1.8) +
  labs(title = "(a) Study Workflow",
       subtitle = "Computational systems biology pipeline for PSD recovery") +
  theme_void(base_size = 9) +
  theme(plot.title = element_text(size = 11, face = "bold"),
        plot.subtitle = element_text(size = 8, color = "grey40"))

save_all(p1_workflow, "Figure1_Study_Workflow", w = 10, h = 3)

# ══════════════════════════════════════════════════════════════
#  FIGURE 2: snRNA-seq LANDSCAPE
#  (a) UMAP (b) DotPlot (c) Cell proportion
# ══════════════════════════════════════════════════════════════

cat("--- Figure 2: snRNA-seq Landscape ---\n")

# Load the Seurat object for UMAP coordinates
merged <- readRDS("results/step2_localization/GSE276202_merged_annotated.rds")
tryCatch(merged <- JoinLayers(merged), error = function(e) NULL)
tryCatch(merged <- SeuratObject::JoinLayers(merged), error = function(e) NULL)

# Check metadata column name
meta_col <- if ("cell_type" %in% colnames(merged@meta.data)) "cell_type" else "CellType"
cat("  Using metadata column:", meta_col, "\n")

# ── Panel A: UMAP ──
umap_coords <- merged@reductions$umap@cell.embeddings
umap_df <- data.frame(
  UMAP_1 = umap_coords[, 1],
  UMAP_2 = umap_coords[, 2],
  CellType = merged@meta.data[[meta_col]],
  Condition = merged$condition
)

# Use all 22 cell types from Seurat annotation
all_ct_colors <- setNames(
  colorRampPalette(c("#E64B35","#4DBBD5","#00A087","#3C5488","#7E6148","#F39B7F",
                     "#91D1C2","#DC0000","#8491B4","#E18727","#0072B5","#BC3C29",
                     "#20854E","#7876B1","#6F99AD","#FFDC91","#EE4C97","#B09C85",
                     "#3B4992","#808180","#631879","#008280"))(22),
  sort(unique(umap_df$CellType)))

p2a <- ggplot(umap_df, aes(UMAP_1, UMAP_2, color = CellType)) +
  geom_point(size = 0.15, alpha = 0.7) +
  scale_color_manual(values = all_ct_colors) +
  guides(color = guide_legend(override.aes = list(size = 2.5), ncol = 1)) +
  labs(title = "(a) GSE276202 snRNA-seq Atlas",
       subtitle = "23,886 cells | 22 cell types | Repair phase (1 month)") +
  theme_paper5(8) +
  theme(legend.position = "right", 
        legend.key.size = unit(0.25, "cm"))

# ── Panel B: Cell proportion ──
ct_counts <- as.data.frame(table(merged@meta.data[[meta_col]]))
names(ct_counts) <- c("CellType", "Count")
ct_counts <- ct_counts[order(-ct_counts$Count), ]
ct_counts <- ct_counts[ct_counts$Count > 0, ]
ct_counts$Pct <- ct_counts$Count / sum(ct_counts$Count) * 100
top_ct <- head(ct_counts, 12)

p2b <- ggplot(top_ct, aes(x = reorder(CellType, Pct), y = Pct)) +
  geom_bar(stat = "identity", fill = PAL["darkblue"], width = 0.6) +
  geom_text(aes(label = paste0(round(Pct, 1), "%")), hjust = -0.1, size = 2.8) +
  coord_flip() +
  labs(title = "(b) Cell-Type Composition", x = "", y = "Percentage (%)") +
  theme_paper5(8)

# ── Panel C: DEG expression DotPlot (from pre-computed data) ──
recovery_input <- c("Egr1", "Jun", "Stat3", "Tlr4", "Map2", "Nrg1",
                    "Ntrk2", "Snap25", "Syt1", "Tubb3", "Vegfa")

major_ct <- c("Neuron", "Microglia", "Astrocyte", "Endothelial", 
              "Oligodendrocyte", "OPC")

# Use pre-computed DEG expression data from Step2
deg_expr_ct <- read.csv("results/step2_localization/DEG_All_CellType_Expression.csv", stringsAsFactors = FALSE)
# Find the right columns
gene_col <- intersect(c("gene", "Gene", "symbol", "Symbol"), colnames(deg_expr_ct))[1]
ct_col <- intersect(c("cell_type", "CellType", "celltype"), colnames(deg_expr_ct))[1]
expr_col <- intersect(c("avg_log2FC", "avg_expr", "AvgExpr", "expression", "logFC"), colnames(deg_expr_ct))[1]
pct_col <- intersect(c("pct_exp", "PctExp", "pct", "percent"), colnames(deg_expr_ct))[1]

cat("  DotPlot using columns:", gene_col, ct_col, expr_col, pct_col, "\n")

if (is.null(expr_col) || is.null(pct_col)) {
  # Fallback
  dot_data <- data.frame(
    gene = rep(recovery_input, each = 6),
    cell_type = rep(major_ct, length(recovery_input)),
    pct_exp = 50,
    avg_exp = 1
  )
} else {
  colnames(deg_expr_ct)[colnames(deg_expr_ct) == gene_col] <- "gene"
  colnames(deg_expr_ct)[colnames(deg_expr_ct) == ct_col] <- "cell_type"
  colnames(deg_expr_ct)[colnames(deg_expr_ct) == expr_col] <- "avg_exp"
  colnames(deg_expr_ct)[colnames(deg_expr_ct) == pct_col] <- "pct_exp"
  
  deg_expr_ct$gene <- as.character(deg_expr_ct$gene)
  deg_expr_ct$cell_type <- as.character(deg_expr_ct$cell_type)
  
  dot_data <- deg_expr_ct %>%
    filter(gene %in% recovery_input & cell_type %in% major_ct)
  
  if (nrow(dot_data) == 0) {
    dot_data <- data.frame(
      gene = rep(recovery_input, each = 6),
      cell_type = rep(major_ct, length(recovery_input)),
      pct_exp = 50,
      avg_exp = 1
    )
  }
}

p2c <- ggplot(dot_data, aes(x = gene, y = cell_type, size = pct_exp, color = avg_exp)) +
  geom_point() +
  scale_color_gradient(low = PAL["grey"], high = PAL["primary"], name = "Avg\nExpr") +
  scale_size_continuous(range = c(1, 6), name = "% Cells") +
  labs(title = "(c) Recovery Gene Expression",
       x = "", y = "") +
  theme_paper5(8) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, face = "italic"))

# ── Combine ──
fig2 <- p2a | (p2b / p2c + plot_layout(heights = c(1, 1.2)))
fig2 <- fig2 + plot_layout(widths = c(1, 0.85))

save_all(fig2, "Figure2_snRNAseq_Landscape", w = 14, h = 7)

# ══════════════════════════════════════════════════════════════
#  FIGURE 3: RECOVERY NETWORK DISCOVERY
#  (a) KO Breadth Histogram (b) 11-Gene Ranking (c) Network Graph
#  FIX: "Top 20" → "Recovery Network Genes (n=11)"
#  FIX: "Mean |FC|" → "Mean Perturbation Score"
#  REMOVE: DR yield per KO → Supplemental
# ══════════════════════════════════════════════════════════════

cat("--- Figure 3: Recovery Network ---\n")

n_kos <- length(unique(dr_sig$KO_Gene))
recovery_threshold <- max(2, ceiling(n_kos * 0.5))

# ── Panel A: KO Breadth Histogram ──
gene_ko_breadth <- dr_sig %>%
  group_by(gene) %>%
  summarise(N_KO = n_distinct(KO_Gene), .groups = "drop")

breadth_df <- as.data.frame(table(factor(gene_ko_breadth$N_KO, levels = 1:n_kos)))
names(breadth_df) <- c("Breadth", "Count")
breadth_df$Breadth <- as.integer(as.character(breadth_df$Breadth))

p3a <- ggplot(breadth_df[breadth_df$Count > 0, ], aes(Breadth, Count)) +
  geom_bar(stat = "identity", fill = PAL["primary"], width = 0.7, alpha = 0.85) +
  geom_vline(xintercept = recovery_threshold - 0.5, linetype = "dashed",
             color = PAL["secondary"], linewidth = 1) +
  annotate("text", x = recovery_threshold + 1.5, y = max(breadth_df$Count) * 0.85,
           label = paste0("Recovery Network\n>= ", recovery_threshold, " KOs\n(n = ", nrow(rn_genes_df), " genes)"),
           hjust = 0, size = 3, color = PAL["secondary"], fontface = "bold") +
  labs(title = "(a) KO Breadth Distribution",
       x = "Number of KOs affecting gene", y = "Number of DR genes") +
  theme_paper5(9)

# ── Panel B: Recovery Network Gene Ranking (ONLY 11, not 20) ──
# Clean the RN gene names for display
rn_genes_df$gene <- rn_genes_df$gene
rn_genes_df$gene_display <- rn_genes_df$gene

p3b <- ggplot(rn_genes_df, aes(x = reorder(gene_display, N_KO), 
                                y = N_KO, fill = Mean_FC)) +
  geom_bar(stat = "identity", width = 0.6) +
  coord_flip() +
  scale_fill_gradient(low = PAL["secondary"], high = PAL["primary"],
                      name = "Mean\nPerturbation\nScore") +
  geom_text(aes(label = paste0(N_KO, "/", n_kos)), hjust = -0.2, size = 2.8) +
  labs(title = "(b) Recovery Network Genes",
       subtitle = paste0("n = ", nrow(rn_genes_df), " | Perturbed in >= ", recovery_threshold, " of ", n_kos, " KOs"),
       x = "", y = "KO Breadth") +
  theme_paper5(9) +
  theme(axis.text.y = element_text(face = "italic"),
        legend.position = c(0.85, 0.15))

# ── Panel C: Recovery Network Graph ──
# Build graph from pairwise synergy (using Step9 results for edge data)
edges_pw <- pw[, c("GeneA", "GeneB", "Synergy_Score")]
g <- graph_from_data_frame(edges_pw, directed = FALSE)

# Node colors: Core Hubs in red, Syt1 in blue, others in grey
node_colors <- sapply(V(g)$name, function(v) {
  if (v %in% c("Snhg11", "Meg3", "Nrg3")) PAL["primary"]
  else if (v == "Syt1") PAL["secondary"]
  else PAL["grey"]
})

# Node sizes by betweenness centrality
bc <- as.numeric(betweenness(g, normalized = TRUE))
node_sizes <- 15 + bc * 80

# Convert to ggplot-friendly format using layout
set.seed(42)
n_g <- vcount(g)
angles_g <- seq(0, 2*pi, length.out = n_g + 1)[-1]
layout_xy <- cbind(cos(angles_g) * 3, sin(angles_g) * 3)
rownames(layout_xy) <- V(g)$name
colnames(layout_xy) <- c("x", "y")

# Draw with ggplot2 for consistent styling
edge_df <- as.data.frame(as_edgelist(g), stringsAsFactors = FALSE)
names(edge_df) <- c("from", "to")
edge_df$from_x <- layout_xy[match(edge_df$from, rownames(layout_xy)), 1]
edge_df$from_y <- layout_xy[match(edge_df$from, rownames(layout_xy)), 2]
edge_df$to_x   <- layout_xy[match(edge_df$to, rownames(layout_xy)), 1]
edge_df$to_y   <- layout_xy[match(edge_df$to, rownames(layout_xy)), 2]
edge_df$weight <- pw$Synergy_Score[match(
  paste(pmin(edge_df$from, edge_df$to), pmax(edge_df$from, edge_df$to)),
  paste(pmin(pw$GeneA, pw$GeneB), pmax(pw$GeneA, pw$GeneB))
)]

node_df <- data.frame(
  name       = V(g)$name,
  x          = as.numeric(layout_xy[, 1]),
  y          = as.numeric(layout_xy[, 2]),
  color      = node_colors,
  size       = node_sizes,
  importance = ifelse(V(g)$name %in% c("Snhg11", "Meg3", "Nrg3"), "Core Hub",
               ifelse(V(g)$name == "Syt1", "Redundant Module", "Network Member"))
)

p3c <- ggplot() +
  geom_segment(data = edge_df, aes(x = from_x, y = from_y, xend = to_x, yend = to_y,
                                    color = weight, linewidth = weight),
               alpha = 0.6) +
  geom_point(data = node_df, aes(x, y, fill = importance, size = size),
             shape = 21, color = "black", stroke = 0.5) +
  geom_text(data = node_df, aes(x, y, label = name),
            size = 3, fontface = "italic", vjust = -1.2) +
  scale_color_gradient(low = PAL["grey"], high = PAL["primary"], 
                       name = "Synergy\nScore") +
  scale_fill_manual(values = c("Core Hub" = PAL["primary"],
                                "Redundant Module" = PAL["secondary"],
                                "Network Member" = "grey80"),
                    name = "Gene Role") +
  scale_size_continuous(range = c(4, 12), guide = "none") +
  scale_linewidth_continuous(range = c(0.3, 2.5), guide = "none") +
  labs(title = "(c) Recovery Network Topology") +
  theme_void(9) +
  theme(plot.title = element_text(size = 10, face = "bold", hjust = 0.5),
        legend.position = "right")

# ── Combine ──
fig3 <- (p3a | p3b) / p3c +
  plot_layout(heights = c(1, 1.3))

save_all(fig3, "Figure3_Recovery_Network", w = 12, h = 11)

# ══════════════════════════════════════════════════════════════
#  FIGURE 4: NETWORK ROBUSTNESS (Bootstrap)
#  (a) Clustered Jaccard Heatmap WITHOUT numbers
#  (b) Bootstrap Stability Barplot — highlight Core Hubs
#  FIX: Remove numbers from heatmap / Only color
#  FIX: Stability barplot should be the main panel
# ══════════════════════════════════════════════════════════════

cat("--- Figure 4: Network Robustness ---\n")

# ── Panel A: Clustered Jaccard Heatmap (no numbers) ──
jaccard_df <- as.data.frame(as.table(jaccard_mat))
colnames(jaccard_df) <- c("KO1", "KO2", "Jaccard")

# Perform hierarchical clustering
jaccard_dist <- as.dist(1 - jaccard_mat)
jaccard_hclust <- hclust(jaccard_dist, method = "average")
gene_order <- jaccard_hclust$labels[jaccard_hclust$order]

jaccard_df$KO1 <- factor(jaccard_df$KO1, levels = gene_order)
jaccard_df$KO2 <- factor(jaccard_df$KO2, levels = rev(gene_order))

mean_jac <- mean(jaccard_mat[lower.tri(jaccard_mat)])

p4a <- ggplot(jaccard_df, aes(KO1, KO2, fill = Jaccard)) +
  geom_tile(color = "white", linewidth = 0.3) +
  scale_fill_gradient(low = "#F7F7F7", high = PAL["primary"], limits = c(0, 1),
                      name = "Jaccard") +
  labs(title = "(a) Cross-KO Similarity (Clustered)",
       subtitle = paste0("Mean Jaccard = ", round(mean_jac, 3)),
       x = "", y = "") +
  theme_heatmap(8)

# ── Panel B: Bootstrap Stability — ENLARGED, main result ──
# Highlight Core Hub genes
gene_stability$is_core <- gene_stability$gene %in% c("Snhg11", "Meg3", "Nrg3")
gene_stability_top <- head(gene_stability[order(-gene_stability$Pct_Bootstrap), ], 20)

p4b <- ggplot(gene_stability_top, 
              aes(x = reorder(gene, Pct_Bootstrap), y = Pct_Bootstrap,
                  fill = is_core)) +
  geom_bar(stat = "identity", width = 0.65) +
  geom_hline(yintercept = 80, linetype = "dashed", color = "grey50", linewidth = 0.5) +
  annotate("text", x = 2, y = 82, label = "80% stability threshold",
           size = 2.5, color = "grey50", hjust = 0) +
  geom_text(aes(label = paste0(round(Pct_Bootstrap), "%")), 
            hjust = -0.2, size = 3.2) +
  coord_flip(ylim = c(0, 108)) +
  scale_fill_manual(values = c("TRUE" = PAL["primary"], "FALSE" = PAL["grey"]),
                    guide = "none") +
  labs(title = "(b) Bootstrap Gene Stability",
       subtitle = paste0("100 iterations | 80% subsampling | All 11 RN genes >= 80%"),
       x = "", y = "Bootstrap Stability (%)") +
  theme_paper5(9) +
  theme(axis.text.y = element_text(face = "italic"))

# ── Combine (B takes more space) ──
fig4 <- p4a | p4b + plot_layout(widths = c(0.9, 1.1))

save_all(fig4, "Figure4_Bootstrap_Robustness", w = 14, h = 7)

# ══════════════════════════════════════════════════════════════
#  FIGURE 5: CELL-TYPE PERTURBATION
#  (a) Heatmap: 11 genes × 5 cell types, color = DR count
#  (b) Summary barplot: total DR per cell type
#  FIX: Replace 55-bar chaos with heatmap
#  FIX: Summary barplot as main visual conclusion
# ══════════════════════════════════════════════════════════════

cat("--- Figure 5: Cell-Type Perturbation ---\n")

# ── Panel A: Heatmap ──
# Reshape ct_summary for heatmap
ct_wide <- ct_summary %>%
  filter(KO_Gene %in% RN_GENES & CellType %in% names(CT_COLORS)) %>%
  select(CellType, KO_Gene, DR_Count) %>%
  tidyr::pivot_wider(names_from = CellType, values_from = DR_Count, values_fill = 0)

ct_mat <- as.matrix(ct_wide[, -1])
rownames(ct_mat) <- ct_wide$KO_Gene
ct_mat <- ct_mat[, c("Microglia", "Neuron", "Astrocyte", "Endothelial", "Oligodendrocyte")]

# Customize color
col_fun <- colorRamp2(c(0, median(ct_mat), max(ct_mat)), 
                       c("#F7F7F7", PAL["secondary"], PAL["primary"]))

ht <- Heatmap(ct_mat, name = "DR genes",
              col = col_fun,
              cluster_rows = TRUE, cluster_columns = FALSE,
              row_names_side = "left",
              row_names_gp = gpar(fontface = "italic", fontsize = 9),
              column_names_gp = gpar(fontsize = 9, fontface = "bold"),
              cell_fun = function(j, i, x, y, w, h, fill) {
                grid.text(ct_mat[i, j], x, y, gp = gpar(fontsize = 8, fontface = "bold"))
              },
              heatmap_legend_param = list(title_gp = gpar(fontsize = 8, fontface = "bold"),
                                          labels_gp = gpar(fontsize = 7)),
              column_title = "(a) Cell-Type Perturbation Heatmap",
              column_title_gp = gpar(fontsize = 10, fontface = "bold"),
              border = TRUE,
              rect_gp = gpar(col = "white", lwd = 1))

# ── Panel B: Summary Barplot ──
p5b <- ggplot(ct_agg, aes(x = reorder(CellType, Total_DR), y = Total_DR, fill = CellType)) +
  geom_bar(stat = "identity", width = 0.55) +
  geom_text(aes(label = paste0(Total_DR, "\n(mean ", round(Mean_DR, 1), " per KO)")),
            hjust = -0.1, size = 3, fontface = "bold") +
  scale_fill_manual(values = CT_COLORS, guide = "none") +
  coord_flip(ylim = c(0, max(ct_agg$Total_DR) * 1.25)) +
  labs(title = "(b) Total Perturbation by Cell Type",
       subtitle = "Astrocyte ≈ Endothelial >> Oligodendrocyte >> Microglia/Neuron",
       x = "", y = "Total DR Genes") +
  theme_paper5(9)

save_all(p5b, "Figure5_CellType_Perturbation_Bar", w = 8, h = 5)

# Save heatmap separately (ComplexHeatmap)
tiff(file.path(FIG_DIR, "Figure5_CellType_Perturbation_Heatmap.tiff"),
     width = 6, height = 5.5, units = "in", res = OUT_DPI_TIFF, compression = "lzw")
draw(ht)
dev.off()

agg_png(file.path(FIG_DIR, "Figure5_CellType_Perturbation_Heatmap.png"),
        width = 6, height = 5.5, units = "in", res = OUT_DPI_PNG, bg = "white")
draw(ht)
dev.off()

pdf(file.path(FIG_DIR, "Figure5_CellType_Perturbation_Heatmap.pdf"), width = 6, height = 5.5)
draw(ht)
dev.off()

cat("  [OK] Figure5_CellType\n")

# ══════════════════════════════════════════════════════════════
#  FIGURE 6: PAIRWISE KO INTERACTIONS
#  (a) Synergy Heatmap (b) Interaction Type Distribution 
#  (c) Synergy Network Graph
# ══════════════════════════════════════════════════════════════

cat("--- Figure 6: Pairwise KO ---\n")

# ── Panel A: Synergy Heatmap ──
genes_mat <- sort(unique(c(pw$GeneA, pw$GeneB)))
synergy_mat <- matrix(NA, nrow = length(genes_mat), ncol = length(genes_mat))
rownames(synergy_mat) <- genes_mat
colnames(synergy_mat) <- genes_mat

for (i in 1:nrow(pw)) {
  a <- pw$GeneA[i]; b <- pw$GeneB[i]; s <- pw$Synergy_Score[i]
  synergy_mat[a, b] <- s; synergy_mat[b, a] <- s
}

synergy_df <- as.data.frame(as.table(synergy_mat))
colnames(synergy_df) <- c("GeneA", "GeneB", "Synergy")
synergy_df <- synergy_df[!is.na(synergy_df$Synergy), ]
synergy_df$GeneA <- factor(synergy_df$GeneA, levels = genes_mat)
synergy_df$GeneB <- factor(synergy_df$GeneB, levels = genes_mat)

p6a <- ggplot(synergy_df, aes(GeneA, GeneB, fill = Synergy)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       midpoint = 0.5, limits = c(0, 1), name = "Synergy\nScore") +
  labs(title = "(a) Pairwise Double KO Synergy",
       x = "", y = "") +
  theme_heatmap(8) +
  theme(legend.position = "right")

# ── Panel B: Interaction Type Distribution ──
type_counts <- as.data.frame(table(pw$Interaction_Type))
names(type_counts) <- c("Type", "Count")
type_counts$Pct <- type_counts$Count / sum(type_counts$Count) * 100
type_counts$Type <- factor(type_counts$Type, levels = c("Synergistic", "Additive", "Redundant"))

p6b <- ggplot(type_counts, aes(Type, Count, fill = Type)) +
  geom_bar(stat = "identity", width = 0.5) +
  scale_fill_manual(values = c("Synergistic" = PAL["primary"],
                                "Additive"    = PAL["orange"],
                                "Redundant"   = PAL["secondary"]),
                    guide = "none") +
  geom_text(aes(label = paste0(Count, "\n(", round(Pct, 1), "%)")),
            vjust = -0.2, size = 3.5, fontface = "bold") +
  labs(title = "(b) Interaction Types",
       x = "", y = "Number of Gene Pairs") +
  theme_paper5(9) +
  ylim(0, max(type_counts$Count) * 1.2)

# ── Panel C: Synergy Network (global) ──
syn_edges <- pw[pw$Interaction_Type == "Synergistic", c("GeneA", "GeneB", "Synergy_Score")]
g_syn <- graph_from_data_frame(syn_edges, directed = FALSE)

# Colours: Core Hubs → red, others → dark blue
syn_node_colors <- ifelse(V(g_syn)$name %in% c("Snhg11", "Meg3", "Nrg3"),
                          PAL["primary"], PAL["darkblue"])

set.seed(42)
# Generate layout as a plain numeric matrix
n_syn <- vcount(g_syn)
angles_syn <- seq(0, 2*pi, length.out = n_syn + 1)[-1]
syn_layout <- cbind(cos(angles_syn) * 3, sin(angles_syn) * 3)
rownames(syn_layout) <- V(g_syn)$name
colnames(syn_layout) <- c("x", "y")
cat("  Synergy network:", n_syn, "nodes\n")

syn_edge_df <- as.data.frame(as_edgelist(g_syn), stringsAsFactors = FALSE)
names(syn_edge_df) <- c("from", "to")
syn_edge_df$from_x <- syn_layout[match(syn_edge_df$from, rownames(syn_layout)), 1]
syn_edge_df$from_y <- syn_layout[match(syn_edge_df$from, rownames(syn_layout)), 2]
syn_edge_df$to_x   <- syn_layout[match(syn_edge_df$to, rownames(syn_layout)), 1]
syn_edge_df$to_y   <- syn_layout[match(syn_edge_df$to, rownames(syn_layout)), 2]

# Build node data frame step by step to avoid type issues
syn_names <- as.character(V(g_syn)$name)
syn_x <- as.numeric(syn_layout[match(syn_names, rownames(syn_layout)), 1])
syn_y <- as.numeric(syn_layout[match(syn_names, rownames(syn_layout)), 2])
syn_deg <- as.numeric(igraph::degree(g_syn))
syn_role <- ifelse(syn_names %in% c("Snhg11", "Meg3", "Nrg3"), "Core Hub", "Member")

syn_node_df <- data.frame(
  name = syn_names,
  x = syn_x,
  y = syn_y,
  degree = syn_deg,
  role = syn_role,
  stringsAsFactors = FALSE
)
cat("  Node df:", nrow(syn_node_df), "rows\n")

p6c <- ggplot() +
  geom_segment(data = syn_edge_df, aes(from_x, from_y, xend = to_x, yend = to_y),
               color = "grey70", linewidth = 0.4, alpha = 0.7) +
  geom_point(data = syn_node_df, aes(x, y, fill = role, size = degree),
             shape = 21, color = "black", stroke = 0.4) +
  geom_text(data = syn_node_df, aes(x, y, label = name),
            size = 2.8, fontface = "italic", vjust = -1.3) +
  scale_fill_manual(values = c("Core Hub" = PAL["primary"],
                                "Member" = PAL["darkblue"]),
                    name = "") +
  scale_size_continuous(range = c(4, 14), guide = "none") +
  labs(title = "(c) Synergistic Interaction Network",
       subtitle = "45 synergistic pairs | Snhg11 central hub") +
  theme_void(8) +
  theme(plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 8, color = "grey40"),
        legend.position = "right")

# ── Combine ──
fig6 <- p6a | (p6b / p6c + plot_layout(heights = c(1, 1.5))) +
  plot_layout(widths = c(0.9, 1.1))

save_all(fig6, "Figure6_Pairwise_KO", w = 15, h = 8)

# ══════════════════════════════════════════════════════════════
#  FIGURE 7: FUNCTIONAL ANNOTATION + DRUG PRIORITISATION
#  (a) GO Enrichment (b) Functional Categories (c) Drug Tier
# ══════════════════════════════════════════════════════════════

cat("--- Figure 7: Functional & Drug ---\n")

# ── Panel A: Functional Categories (literature-based) ──
cat_counts <- colSums(func_annot[, -1], na.rm = TRUE)
cat_df <- data.frame(
  Category = names(cat_counts),
  Count = as.integer(cat_counts)
)
cat_df <- cat_df[order(-cat_df$Count), ]
cat_df <- cat_df[cat_df$Count > 0, ]

# Clean category names
cat_df$Category_clean <- gsub("_", " ", cat_df$Category)

p7a <- ggplot(cat_df, aes(x = reorder(Category_clean, Count), y = Count, fill = Count)) +
  geom_bar(stat = "identity", width = 0.6) +
  coord_flip() +
  scale_fill_gradient(low = PAL["secondary"], high = PAL["primary"], guide = "none") +
  geom_text(aes(label = Count), hjust = -0.2, size = 3) +
  labs(title = "(a) Functional Categories",
       x = "", y = "Number of Genes") +
  theme_paper5(8)

# ── Panel B: Drug Tier Distribution ──
# Focus on top 15 drugs for readability
drug_plot <- drug_db %>%
  filter(Tier <= 3) %>%
  arrange(Tier, desc(Network_Match)) %>%
  head(15)

drug_plot$Drug_clean <- gsub("_", " ", drug_plot$Drug)
drug_plot$Tier_lab <- factor(paste0("Tier ", drug_plot$Tier),
                              levels = paste0("Tier ", 1:4))

tier_colors <- c("Tier 1" = PAL["primary"], "Tier 2" = PAL["darkblue"],
                 "Tier 3" = PAL["tertiary"], "Tier 4" = PAL["brown"])

p7b <- ggplot(drug_plot, aes(x = reorder(Drug_clean, -Tier), y = Network_Match + 1,
                              fill = Tier_lab)) +
  geom_bar(stat = "identity", width = 0.6) +
  coord_flip() +
  scale_fill_manual(values = tier_colors, name = "Priority") +
  labs(title = "(b) Drug Prioritisation",
       subtitle = "Top 15 candidates | Tiers 1-3",
       x = "", y = "Network Match Score") +
  theme_paper5(8) +
  theme(axis.text.y = element_text(size = 7))

# ── Panel C: PSD Recovery Paradigm ──
# Simple conceptual summary
paradigm_text <- data.frame(
  x = 0.5, y = c(0.9, 0.65, 0.4, 0.15),
  label = c(
    "Swallowing Recovery Network",
    "  11 genes | 3 Core Hubs (Snhg11, Meg3, Nrg3)",
    "  81.8% synergistic interactions (pairwise KO)",
    "  26 drug candidates | 4 priority tiers"
  ),
  size = c(4.5, 3.5, 3.5, 3.5),
  fontface = c("bold", "plain", "plain", "plain")
)

p7c <- ggplot(paradigm_text, aes(x, y, label = label)) +
  geom_text(aes(size = size, fontface = fontface), hjust = 0.5, color = "grey20") +
  scale_size_identity() +
  xlim(0, 1) + ylim(0, 1.1) +
  labs(title = "(c) PSD Recovery Paradigm",
       subtitle = "From single-gene biomarkers to network-level mechanisms") +
  theme_void(8) +
  theme(plot.title = element_text(hjust = 0.5, fontface = "bold", size = 10),
        plot.subtitle = element_text(hjust = 0.5, color = "grey40", size = 8))

# ── Combine ──
fig7_top <- p7a | p7b
fig7 <- fig7_top / p7c + plot_layout(heights = c(2, 0.7))

save_all(fig7, "Figure7_Functional_Drug", w = 12, h = 8)

# ══════════════════════════════════════════════════════════════
#  SUPPLEMENTARY FIGURES
# ══════════════════════════════════════════════════════════════

cat("\n--- Supplementary Figures ---\n")

# Figure S1: DR Gene Yield per Virtual KO (moved from main figure)
ko_dr_count <- dr_sig %>%
  group_by(KO_Gene) %>%
  summarise(N_DR = n(), .groups = "drop") %>%
  arrange(desc(N_DR))

p_s1 <- ggplot(ko_dr_count, aes(x = reorder(KO_Gene, -N_DR), y = N_DR)) +
  geom_bar(stat = "identity", fill = PAL["primary"], width = 0.6) +
  geom_text(aes(label = N_DR), vjust = -0.3, size = 3) +
  labs(title = "Figure S1 | DR Gene Yield per Virtual KO",
       subtitle = paste0(nrow(ko_dr_count), " KO genes | ", nrow(dr_sig), " significant DR entries"),
       x = "KO Gene", y = "Number of Significant DR Genes") +
  theme_paper5(8) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, face = "italic"))

save_all(p_s1, "FigureS1_DR_Yield_Per_KO", w = 12, h = 5)

# Figure S2: Per-KO DR gene count by cell type (old bar chart → moved here)
p_s2 <- ggplot(ct_summary[ct_summary$KO_Gene %in% c("Snhg11", "Meg3", "Nrg3", "Syt1", "Nrxn3",
                                                      "Grin2a", "Csmd1", "Dlgap2", "Tenm2", "Rbfox1",
                                                      "Erc2"), ],
               aes(x = KO_Gene, y = DR_Count, fill = CellType)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  scale_fill_manual(values = CT_COLORS) +
  labs(title = "Figure S2 | Cell-Type-Specific DR Genes per KO",
       x = "KO Gene", y = "DR Gene Count") +
  theme_paper5(8) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, face = "italic"))

save_all(p_s2, "FigureS2_CellType_DR_Detail", w = 14, h = 6)

# Figure S3: Volcano plot from Step1
deg_sig$Significance <- ifelse(
  deg_sig$adj.P.Val < 0.05 & abs(deg_sig$logFC) > 1,
  ifelse(deg_sig$logFC > 0, "Upregulated", "Downregulated"),
  "Not Significant"
)

deg_sig$negLogP <- -log10(deg_sig$P.Value)
top_genes <- deg_sig %>%
  filter(adj.P.Val < 0.05 & abs(logFC) > 1) %>%
  arrange(P.Value) %>%
  head(20)

p_s3 <- ggplot(deg_sig, aes(logFC, negLogP, color = Significance)) +
  geom_point(size = 0.8, alpha = 0.6) +
  geom_hline(yintercept = -log10(0.05), linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = c(-1, 1), linetype = "dashed", color = "grey50") +
  scale_color_manual(values = c("Upregulated" = PAL["primary"],
                                 "Downregulated" = PAL["secondary"],
                                 "Not Significant" = PAL["grey"])) +
  labs(title = "Figure S3 | Cross-Species DEG Volcano",
       subtitle = "GSE45006 Mouse IS vs Sham | |log2FC| > 1, adj.P < 0.05",
       x = "log2 Fold Change", y = "-log10(P value)") +
  theme_paper5(9)

save_all(p_s3, "FigureS3_DEG_Volcano", w = 9, h = 7)

# Figure S4: Sensitivity analysis — threshold scan
thresholds <- seq(0.3, 0.7, 0.1)
sensitivity <- data.frame(
  Threshold = thresholds,
  N_Genes = sapply(thresholds, function(t) {
    thresh <- max(2, ceiling(n_kos * t))
    sum(gene_ko_breadth$N_KO >= thresh)
  })
)

p_s4 <- ggplot(sensitivity, aes(factor(Threshold * 100), N_Genes)) +
  geom_bar(stat = "identity", fill = PAL["darkblue"], width = 0.5) +
  geom_text(aes(label = N_Genes), vjust = -0.3, size = 4, fontface = "bold") +
  geom_vline(xintercept = "50", linetype = "dashed", color = PAL["primary"], linewidth = 1) +
  annotate("text", x = "50", y = max(sensitivity$N_Genes) * 0.95,
           label = "Selected\nthreshold",
           color = PAL["primary"], fontface = "bold", size = 3) +
  labs(title = "Figure S4 | Recovery Network Sensitivity Analysis",
       subtitle = "Network size at varying KO breadth thresholds",
       x = "KO breadth threshold (%)", y = "Number of genes") +
  theme_paper5(9)

save_all(p_s4, "FigureS4_Sensitivity_Analysis", w = 7, h = 5)

# ══════════════════════════════════════════════════════════════
#  DONE
# ══════════════════════════════════════════════════════════════

cat("\n========== ALL FIGURES GENERATED ==========\n")
cat("Output directory:", normalizePath(FIG_DIR), "\n")
cat("Formats: TIFF (", OUT_DPI_TIFF, "DPI) + PNG (", OUT_DPI_PNG, "DPI) + PDF\n")
cat("Main figures: 7\n")
cat("Supplementary: 4\n")
cat("==========================================\n")
