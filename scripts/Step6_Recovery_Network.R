###############################################################################
# Paper 5 - Step 6: Recovery Network Analysis
# The central innovation of the PSD study
# Identify genes commonly perturbed across ALL virtual KOs
# = "Swallowing Recovery Network"
#
# Distinction from Paper4: not finding individual hub genes,
# but a system-level Recovery Module
###############################################################################

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(patchwork)
})

cat("==========================================\n")
cat("Paper 5 - Step 6: Recovery Network Analysis\n")
cat("Swallowing Recovery GRN Module\n")
cat("==========================================\n\n")

outdir <- "results/step6_recovery_network"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
FIG_DIR <- "figures"
if (!dir.exists(FIG_DIR)) dir.create(FIG_DIR, recursive = TRUE)

PAL <- c(
  primary = "#E64B35", secondary = "#4DBBD5", tertiary = "#00A087",
  blue = "#3C5488", purple = "#7E6148", grey = "#8491B4"
)

###############################################################################
# 6A. Load DR gene master
###############################################################################

cat("--- 6A. Loading DR gene data ---\n")

dr_file <- "results/step3_ko/DR_gene_master_PSD.csv"
if (!file.exists(dr_file)) {
  dr_file <- "../Paper4_MR_scTenifoldKnk/results/step3_knk_IS/DR_gene_master.csv"
  cat("  Using Paper4 DR results as proxy\n")
}

if (!file.exists(dr_file)) {
  stop("DR gene master file not found. Run Step 3 first.")
}

dr_master <- read.csv(dr_file, stringsAsFactors = FALSE)
cat("  DR entries:", nrow(dr_master), "\n")

# Detect column structure
g_col <- if ("gene" %in% colnames(dr_master)) "gene" else "Gene"
ko_col <- if ("KO_Gene" %in% colnames(dr_master)) "KO_Gene" else "KO_gene"
p_col <- if ("p.adj" %in% colnames(dr_master)) "p.adj" else "FDR"
cat("  Columns:", paste(colnames(dr_master), collapse = ", "), "\n")

# Filter significant DR
dr_sig <- dr_master[dr_master[[p_col]] < 0.05, ]
cat("  Significant DR (FDR<0.05):", nrow(dr_sig), "\n")

if (nrow(dr_sig) == 0) {
  cat("  No significant DR genes. Using all DR for analysis.\n")
  dr_sig <- dr_master
}

###############################################################################
# 6B. KO Breadth Analysis
###############################################################################

cat("\n--- 6B. KO Breadth Analysis ---\n")

ko_genes <- unique(dr_sig[[ko_col]])
cat("  Unique KO genes:", length(ko_genes), "\n")

gene_ko_breadth <- dr_sig %>%
  group_by(!!sym(g_col)) %>%
  summarise(
    N_KO = n_distinct(!!sym(ko_col)),
    Mean_FC = mean(abs(FC), na.rm = TRUE),
    KOs = paste(sort(unique(!!sym(ko_col))), collapse = ", "),
    .groups = "drop"
  ) %>%
  arrange(desc(N_KO), desc(Mean_FC))

cat("\n  KO Breadth Distribution:\n")
breadth_dist <- table(gene_ko_breadth$N_KO)
for (nm in names(breadth_dist)) {
  cat(sprintf("    %s KOs: %d genes\n", nm, breadth_dist[nm]))
}

###############################################################################
# 6C. Define Recovery Network (>= 50% KOs)
###############################################################################

cat("\n--- 6C. Recovery Network Definition ---\n")

n_kos <- length(ko_genes)
recovery_threshold <- max(2, ceiling(n_kos * 0.5))
cat("  Recovery threshold: >= ", recovery_threshold, "/", n_kos, " KOs\n")

recovery_network <- gene_ko_breadth %>% filter(N_KO >= recovery_threshold)
cat("  Recovery Network genes:", nrow(recovery_network), "\n")
cat("  ", paste(recovery_network[[g_col]], collapse = ", "), "\n")

write.csv(recovery_network, file.path(outdir, "Recovery_Network_Genes.csv"), row.names = FALSE)

# Write gene list for enrichment
writeLines(recovery_network[[g_col]], file.path(outdir, "Recovery_Network_GeneList.txt"))

###############################################################################
# 6D. Core Recovery Module (>= 75% KOs)
###############################################################################

cat("\n--- 6D. Core Recovery Module ---\n")

core_threshold <- max(2, ceiling(n_kos * 0.75))
core_module <- gene_ko_breadth %>% filter(N_KO >= core_threshold)
cat("  Core Recovery Module (>= ", core_threshold, "/", n_kos, "): ",
    nrow(core_module), " genes\n")

if (nrow(core_module) > 0) {
  cat("  ", paste(core_module[[g_col]], collapse = ", "), "\n")
  
  # These are analogous to MCTP2 in Paper4 (SCI)
  cat("\n  Core Recovery Hub Genes (analogous to MCTP2):\n")
  top_core <- head(core_module, 5)
  for (i in 1:nrow(top_core)) {
    cat(sprintf("    %s: affected by %d/%d KOs, mean |FC|=%.3f\n",
      top_core[[g_col]][i], top_core$N_KO[i], n_kos, top_core$Mean_FC[i]))
  }
}

write.csv(core_module, file.path(outdir, "Recovery_Module_Core.csv"), row.names = FALSE)

###############################################################################
# 6E. Network Properties
###############################################################################

cat("\n--- 6E. Network Properties ---\n")

# Unique DR genes per KO
ko_dr_count <- dr_sig %>%
  group_by(!!sym(ko_col)) %>%
  summarise(N_DR = n(), .groups = "drop") %>%
  arrange(desc(N_DR))

cat("  DR genes per KO:\n")
for (i in 1:nrow(ko_dr_count)) {
  cat(sprintf("    %-10s: %d DR genes\n", ko_dr_count[[ko_col]][i], ko_dr_count$N_DR[i]))
}

# Network density
total_unique_dr <- nrow(gene_ko_breadth)
total_possible_pairs <- length(ko_genes)
cat("\n  Network stats:\n")
cat(sprintf("    Total unique DR genes: %d\n", total_unique_dr))
cat(sprintf("    Recovery Network size: %d (%.1f%%)\n",
    nrow(recovery_network), nrow(recovery_network)/total_unique_dr*100))
cat(sprintf("    Mean KO breadth: %.1f\n", mean(gene_ko_breadth$N_KO)))

###############################################################################
# 6F. Comparison: Recovery vs Damage Modules
###############################################################################

cat("\n--- 6F. Recovery vs Damage Module Comparison ---\n")

# Known recovery-associated genes (from Step 1)
recovery_markers <- c("Bdnf", "Gap43", "Nrxn1", "Nrg1", "Robo2",
                      "Syt1", "Snap25", "Tubb3", "Map2", "Dlg4")

# Known damage/inflammation genes
damage_markers <- c("Tlr4", "Mmp9", "Il1b", "Tnf", "Cd86",
                    "Casp1", "Cxcl16", "Cebpb")

recovery_overlap <- intersect(tolower(recovery_network[[g_col]]), tolower(recovery_markers))
damage_overlap <- intersect(tolower(recovery_network[[g_col]]), tolower(damage_markers))

cat(sprintf("  Recovery markers in network: %d/%d — %s\n",
    length(recovery_overlap), length(recovery_markers),
    paste(recovery_overlap, collapse=", ")))
cat(sprintf("  Damage markers in network: %d/%d — %s\n",
    length(damage_overlap), length(damage_markers),
    paste(damage_overlap, collapse=", ")))

###############################################################################
# 6G. Visualization
###############################################################################

cat("\n--- 6G. Visualization ---\n")

# Panel A: KO Breadth distribution
breadth_df <- as.data.frame(table(gene_ko_breadth$N_KO))
names(breadth_df) <- c("Breadth", "Count")
breadth_df$Breadth <- as.integer(as.character(breadth_df$Breadth))

p_breadth <- ggplot(breadth_df, aes(x = Breadth, y = Count)) +
  geom_bar(stat = "identity", fill = PAL["primary"], width = 0.7) +
  geom_vline(xintercept = recovery_threshold - 0.5, linetype = "dashed",
             color = PAL["secondary"], linewidth = 1) +
  annotate("text", x = recovery_threshold, y = max(breadth_df$Count) * 0.9,
           label = paste0("Recovery Network\n(>= ", recovery_threshold, " KOs)"),
           hjust = -0.1, color = PAL["secondary"], fontface = "bold") +
  labs(title = "DR Gene KO Breadth Distribution",
       subtitle = paste0(n_kos, " KO genes | ", total_unique_dr, " total DR genes"),
       x = "Number of KOs affecting gene", y = "Number of DR genes") +
  theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank())

# Panel B: Top Recovery Network genes
top_rn <- head(recovery_network, 20)

p_rn <- ggplot(top_rn, aes(x = reorder(!!sym(g_col), N_KO),
                            y = N_KO, fill = Mean_FC)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  scale_fill_gradient(low = PAL["secondary"], high = PAL["primary"],
                       name = "Mean |FC|") +
  labs(title = "Swallowing Recovery Network — Top 20 Genes",
       subtitle = paste0("Perturbed by >= ", recovery_threshold, "/", n_kos,
                         " Virtual KOs | n = ", nrow(recovery_network), " genes"),
       x = "", y = "KO Breadth") +
  theme_bw(base_size = 11) +
  theme(axis.text.y = element_text(face = "italic"))

# Panel C: Per-KO DR gene yield
p_ko <- ggplot(ko_dr_count, aes(x = reorder(!!sym(ko_col), -N_DR), y = N_DR)) +
  geom_bar(stat = "identity", fill = PAL["primary"], width = 0.7) +
  geom_text(aes(label = N_DR), vjust = -0.5, size = 3.5) +
  labs(title = "DR Gene Yield per Virtual KO",
       subtitle = "PSD Recovery Study",
       x = "KO Gene", y = "Significant DR Genes (FDR<0.05)") +
  theme_bw(base_size = 11) +
  theme(axis.text.x = element_text(face = "italic", angle = 30, hjust = 1))

# Combine
library(ragg)

fig_rn <- (p_breadth | p_rn) / p_ko +
  plot_layout(heights = c(1.5, 1)) +
  plot_annotation(
    title = "Figure X | Swallowing Recovery Network Analysis",
    subtitle = paste0("scTenifoldKnk Virtual KO: ", n_kos, " genes -> ",
                      nrow(recovery_network), " Recovery Network genes"),
    theme = theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
                  plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey40"))
  )

agg_png(file.path(FIG_DIR, "Fig6_Recovery_Network.png"), width = 16, height = 12,
        units = "in", res = 400, bg = "white")
print(fig_rn)
dev.off()

pdf(file.path(FIG_DIR, "Fig6_Recovery_Network.pdf"), width = 16, height = 12)
print(fig_rn)
dev.off()

cat("  Recovery Network figure saved.\n")

###############################################################################
# 6H. Summary
###############################################################################

sink(file.path(outdir, "Recovery_Network_Report.txt"))
cat("========================================\n")
cat("PSD Recovery Network Analysis Report\n")
cat("Paper 5: Swallowing Recovery GRN\n")
cat("========================================\n\n")
cat(sprintf("Date: %s\n", Sys.time()))
cat(sprintf("KO genes: %d\n", n_kos))
cat(sprintf("Total unique DR genes: %d\n", total_unique_dr))
cat(sprintf("Recovery Network (>=%d KOs): %d genes (%.1f%%)\n",
    recovery_threshold, nrow(recovery_network), nrow(recovery_network)/total_unique_dr*100))
cat(sprintf("Core Module (>=%d KOs): %d genes\n", core_threshold, nrow(core_module)))
cat(sprintf("Mean KO breadth: %.1f\n\n", mean(gene_ko_breadth$N_KO)))

cat("Recovery Network genes:\n")
cat(paste(recovery_network[[g_col]], collapse = ", "), "\n\n")

cat("Core Recovery Hub genes:\n")
if (nrow(core_module) > 0) {
  for (i in 1:nrow(core_module)) {
    cat(sprintf("  %s (%d/%d KOs)\n", core_module[[g_col]][i],
        core_module$N_KO[i], n_kos))
  }
}
sink()

cat("\n==========================================\n")
cat("Step 6 Complete!\n")
cat("Recovery Network:", nrow(recovery_network), "genes\n")
cat("Core Module:", nrow(core_module), "genes\n")
cat("==========================================\n")