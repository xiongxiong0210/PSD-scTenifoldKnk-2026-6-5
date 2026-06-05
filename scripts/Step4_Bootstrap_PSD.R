###############################################################################
# Paper 5 - Step 4: Bootstrap Robustness Analysis for PSD Recovery Network
# Approach: Cross-KO Jaccard similarity + KO Breadth stability
# Uses Step3 results directly — no re-runs needed
###############################################################################

.libPaths(c('D:/Rlibs/4.6', 'C:/Program Files/R/R-4.6.0/library'))

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(patchwork)
  library(ragg)
})

outdir <- "results/bootstrap_PSD"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
FIG_DIR <- "figures"
if (!dir.exists(FIG_DIR)) dir.create(FIG_DIR, recursive = TRUE)

PAL <- c(
  primary = "#E64B35", secondary = "#4DBBD5", tertiary = "#00A087",
  blue = "#3C5488", salmon = "#F39B7F", grey = "#8491B4", brown = "#7E6148"
)

cat("===== Step 4: Bootstrap Robustness =====\n")
cat("Time:", as.character(Sys.time()), "\n\n")

###############################################################################
# PART A: Load Step3 Results
###############################################################################
dr_master <- read.csv("results/step3_ko/DR_gene_master_PSD.csv")
cat("DR master:", nrow(dr_master), "rows\n")

# Filter significant DR genes (p.adj < 0.05) and exclude self-KO
dr_sig <- dr_master %>% filter(p.adj < 0.05, gene != KO_Gene)
cat("Significant DR (p.adj<0.05, excl self):", nrow(dr_sig), "rows\n")

ko_genes <- unique(dr_sig$KO_Gene)
cat("KO genes with sig DR:", length(ko_genes), "\n\n")

###############################################################################
# PART A1: Per-KO DR gene sets
###############################################################################
dr_gene_sets <- list()
for (ko in ko_genes) {
  genes <- unique(dr_sig$gene[dr_sig$KO_Gene == ko])
  dr_gene_sets[[ko]] <- genes
  cat(sprintf("  %-10s: %d DR genes\n", ko, length(genes)))
}

n_ko <- length(ko_genes)

###############################################################################
# PART A2: Pairwise Jaccard Similarity
###############################################################################
cat("\n--- Cross-KO Jaccard Similarity ---\n")

jaccard_mat <- matrix(NA, n_ko, n_ko)
rownames(jaccard_mat) <- ko_genes
colnames(jaccard_mat) <- ko_genes

for (i in 1:n_ko) {
  for (j in 1:n_ko) {
    if (i < j) {
      g1 <- dr_gene_sets[[ko_genes[i]]]
      g2 <- dr_gene_sets[[ko_genes[j]]]
      n_inter <- length(intersect(g1, g2))
      n_union <- length(union(g1, g2))
      jaccard_mat[i, j] <- if (n_union > 0) n_inter / n_union else 0
      jaccard_mat[j, i] <- jaccard_mat[i, j]  # symmetric
    }
  }
}
diag(jaccard_mat) <- 1

jaccard_vals <- jaccard_mat[lower.tri(jaccard_mat)]
cat(sprintf("Mean Jaccard: %.4f\n", mean(jaccard_vals)))
cat(sprintf("Median Jaccard: %.4f\n", median(jaccard_vals)))
cat(sprintf("Range: [%.4f, %.4f]\n", min(jaccard_vals), max(jaccard_vals)))

###############################################################################
# PART A3: KO Breadth — how many KOs share each DR gene
###############################################################################
cat("\n--- KO Breadth Analysis ---\n")

all_dr_genes <- unique(dr_sig$gene)
ko_breadth <- sapply(all_dr_genes, function(g) {
  sum(sapply(dr_gene_sets, function(s) g %in% s))
})

breadth_tab <- table(ko_breadth)
cat("Breadth distribution:\n")
print(breadth_tab)

# Top shared genes (Recovery Network candidates)
bread_df <- data.frame(
  gene = names(ko_breadth),
  N_KO = as.integer(ko_breadth),
  stringsAsFactors = FALSE
) %>% arrange(desc(N_KO))

cat("\nTop 20 shared DR genes:\n")
for (k in 1:min(20, nrow(bread_df))) {
  cat(sprintf("  %2d. %-10s: %d/%d KOs\n", k, bread_df$gene[k], bread_df$N_KO[k], n_ko))
}

# Check consistency with Step3 Recovery Network
rn_file <- "results/step3_ko/Recovery_Network_Core.csv"
if (file.exists(rn_file)) {
  rn <- read.csv(rn_file)
  rn_genes <- rn$gene
  cat(sprintf("\nStep3 Recovery Network: %d genes\n", length(rn_genes)))
  cat("Breadth of Recovery Network genes:\n")
  for (g in rn_genes) {
    if (g %in% names(ko_breadth)) {
      cat(sprintf("  %-10s: %d/%d KOs\n", g, ko_breadth[g], n_ko))
    } else {
      cat(sprintf("  %-10s: NOT in DR list\n", g))
    }
  }
}

###############################################################################
# PART B: Bootstrap Stability — subsampling KOs
###############################################################################
cat("\n--- Bootstrap: Subsampling Stability ---\n")

N_BOOT <- 100
bootstrap_breadth <- list()
set.seed(42)

for (b in 1:N_BOOT) {
  # Subsample 80% of KOs
  n_sample <- max(2, floor(n_ko * 0.8))
  ko_sample <- sample(ko_genes, n_sample)
  
  # Count breadth using only sampled KOs
  genes_in_sample <- unique(dr_sig$gene[dr_sig$KO_Gene %in% ko_sample])
  b_breadth <- sapply(genes_in_sample, function(g) {
    sum(sapply(ko_sample, function(k) g %in% dr_gene_sets[[k]]))
  })
  
  # Store top genes
  top_thresh <- max(2, ceiling(n_sample * 0.5))
  top_genes <- names(b_breadth)[b_breadth >= top_thresh]
  bootstrap_breadth[[b]] <- data.frame(
    iter = b, gene = top_genes, breadth = b_breadth[top_genes],
    n_kos = n_sample, threshold = top_thresh,
    stringsAsFactors = FALSE
  )
}

boot_all <- do.call(rbind, bootstrap_breadth)
cat(sprintf("Bootstrap iterations: %d\n", N_BOOT))

# Gene stability: in how many bootstrap iterations does each gene appear?
gene_stability <- boot_all %>%
  group_by(gene) %>%
  summarise(
    N_Bootstrap = n(),
    Mean_Breadth = mean(breadth),
    Pct_Bootstrap = n() / N_BOOT * 100,
    .groups = "drop"
  ) %>%
  arrange(desc(N_Bootstrap), desc(Mean_Breadth))

cat("\nGene stability in bootstrap:\n")
cat(sprintf("  >=90%%: %d genes\n", sum(gene_stability$Pct_Bootstrap >= 90)))
cat(sprintf("  >=80%%: %d genes\n", sum(gene_stability$Pct_Bootstrap >= 80)))
cat(sprintf("  >=50%%: %d genes\n", sum(gene_stability$Pct_Bootstrap >= 50)))

cat("\nTop 15 most stable genes:\n")
for (k in 1:min(15, nrow(gene_stability))) {
  cat(sprintf("  %2d. %-10s: %.0f%% (%d/%d)\n", k,
    gene_stability$gene[k], gene_stability$Pct_Bootstrap[k],
    gene_stability$N_Bootstrap[k], N_BOOT))
}

###############################################################################
# PART C: Figures
###############################################################################
cat("\n--- Generating Figures ---\n")

theme_pub <- function(base_size = 10) {
  theme_bw(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(linewidth = 0.3, color = "#E5E5E5"),
      panel.border = element_rect(linewidth = 0.6, color = "black", fill = NA),
      axis.text = element_text(size = base_size, color = "black"),
      axis.title = element_text(size = base_size + 1, face = "bold"),
      plot.title = element_text(size = base_size + 2, face = "bold", hjust = 0.5),
      plot.subtitle = element_text(size = base_size - 1, hjust = 0.5, color = "grey30"),
      legend.title = element_text(size = base_size, face = "bold"),
      legend.text = element_text(size = base_size - 1),
      strip.background = element_blank(),
      strip.text = element_text(size = base_size, face = "bold", hjust = 0.5)
    )
}

# Figure 1: Jaccard Heatmap
jaccard_long <- expand.grid(KO1 = ko_genes, KO2 = ko_genes, stringsAsFactors = FALSE)
jaccard_long$KO1 <- factor(jaccard_long$KO1, levels = ko_genes)
jaccard_long$KO2 <- factor(jaccard_long$KO2, levels = rev(ko_genes))
jaccard_long$Jaccard <- mapply(function(a, b) {
  if (a == b) return(1)
  i <- which(ko_genes == a); j <- which(ko_genes == b)
  if (i < j) jaccard_mat[i, j] else jaccard_mat[j, i]
}, jaccard_long$KO1, jaccard_long$KO2)

p_jaccard <- ggplot(jaccard_long[jaccard_long$KO1 != jaccard_long$KO2 | TRUE, ],
                    aes(x = KO1, y = KO2, fill = Jaccard)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.2f", Jaccard)), size = 2.8, fontface = "bold") +
  scale_fill_gradient(low = "#F5F5F5", high = PAL["primary"], limits = c(0, 1),
                      name = "Jaccard") +
  labs(x = "KO gene", y = "KO gene",
       title = "Cross-KO DR Gene Set Similarity",
       subtitle = sprintf("Mean Jaccard = %.3f | %d KO genes",
                          mean(jaccard_vals), n_ko)) +
  theme_minimal(base_size = 9) +
  theme(panel.grid = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, face = "italic"),
        axis.text.y = element_text(face = "italic"))

# Figure 2: KO Breadth Distribution
breadth_plot <- as.data.frame(table(factor(ko_breadth, levels = 1:n_ko)))
names(breadth_plot) <- c("Breadth", "Count")
breadth_plot$Breadth <- as.integer(as.character(breadth_plot$Breadth))
breadth_plot$Pct <- breadth_plot$Count / sum(breadth_plot$Count) * 100

p_breadth <- ggplot(breadth_plot[breadth_plot$Count > 0, ],
                    aes(x = factor(Breadth), y = Count)) +
  geom_bar(stat = "identity", fill = PAL["secondary"], width = 0.7) +
  geom_text(aes(label = ifelse(Pct >= 1, sprintf("%d\n(%.1f%%)", Count, Pct), "")),
            vjust = -0.3, size = 3) +
  labs(x = "Number of KOs sharing the DR gene", y = "Number of DR genes",
       title = "Recovery Network KO Breadth Distribution",
       subtitle = sprintf("%d total DR genes | %d KO experiments", length(ko_breadth), n_ko)) +
  theme_pub()

# Figure 3: Bootstrap Stability
top_stable <- head(gene_stability, 25)
p_stability <- ggplot(top_stable, aes(x = reorder(gene, Pct_Bootstrap), y = Pct_Bootstrap)) +
  geom_bar(stat = "identity", fill = PAL["blue"], width = 0.7) +
  geom_text(aes(label = sprintf("%.0f%%", Pct_Bootstrap)), hjust = -0.3, size = 3.2) +
  coord_flip(ylim = c(0, 105)) +
  labs(x = "", y = "Bootstrap stability (%)",
       title = "Gene Stability in Bootstrap Resampling",
       subtitle = sprintf("%d iterations | %.0f%% KO subsampling", N_BOOT, 80)) +
  theme_pub() +
  theme(axis.text.y = element_text(face = "italic"))

# Combine panels
fig_top <- p_jaccard
fig_bottom <- p_breadth | p_stability
fig_combined <- fig_top / fig_bottom +
  plot_layout(heights = c(1, 0.85)) +
  plot_annotation(
    title = "Bootstrap Robustness of PSD Recovery Network",
    subtitle = sprintf("GSE276202 Peri-infarct | %d KO genes | %s",
                       n_ko, format(Sys.time(), "%Y-%m-%d")),
    theme = theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
                  plot.subtitle = element_text(hjust = 0.5, color = "grey40"))
  )

# Save
png_file <- file.path(FIG_DIR, "FigS_Bootstrap_PSD.png")
agg_png(png_file, width = 16, height = 12, units = "in", res = 400, bg = "white")
print(fig_combined)
dev.off()
cat(sprintf("Figure saved: %s\n", png_file))

# Also PNG for direct viewing
png_file2 <- file.path(outdir, "Bootstrap_Stability_Heatmap.png")
agg_png(png_file2, width = 14, height = 10, units = "in", res = 300, bg = "white")
print(fig_combined)
dev.off()

# PDF version
pdf(file.path(FIG_DIR, "FigS_Bootstrap_PSD.pdf"), width = 16, height = 12)
print(fig_combined)
dev.off()

###############################################################################
# Save Results
###############################################################################

# Bootstrap summary
bootstrap_summary <- data.frame(
  Metric = c("N_KO_genes", "Mean_Jaccard", "Median_Jaccard",
             "Min_Jaccard", "Max_Jaccard", "N_DR_genes_total",
             "N_Bootstrap_iters", "N_genes_90pct_stable",
             "N_genes_80pct_stable", "N_genes_50pct_stable",
             "Recovery_Network_size"),
  Value = c(n_ko, round(mean(jaccard_vals), 4), round(median(jaccard_vals), 4),
            round(min(jaccard_vals), 4), round(max(jaccard_vals), 4),
            length(ko_breadth), N_BOOT,
            sum(gene_stability$Pct_Bootstrap >= 90),
            sum(gene_stability$Pct_Bootstrap >= 80),
            sum(gene_stability$Pct_Bootstrap >= 50),
            if (exists("rn_genes")) length(rn_genes) else NA)
)
write.csv(bootstrap_summary, file.path(outdir, "Bootstrap_Summary_PSD.csv"), row.names = FALSE)

# Gene stability table
gene_stability_out <- gene_stability %>%
  mutate(Recovery_Network = gene %in% rn_genes)
write.csv(gene_stability_out, file.path(outdir, "Bootstrap_Gene_Stability.csv"), row.names = FALSE)

# Jaccard matrix
write.csv(as.data.frame(jaccard_mat), file.path(outdir, "Jaccard_Matrix.csv"))

cat("\n===== Step 4 Complete =====\n")
cat(sprintf("Mean Jaccard: %.4f\n", mean(jaccard_vals)))
cat(sprintf("Stable genes (>=80%% bootstrap): %d\n",
    sum(gene_stability$Pct_Bootstrap >= 80)))
cat(sprintf("Figures saved in %s/\n", FIG_DIR))
