###############################################################################
# Paper 5 - Step 7: Functional Enrichment Analysis
# PSD Recovery Network: axon guidance, synaptic plasticity, neuron projection
# NOT: inflammatory response (differentiation from Paper4)
# Using clusterProfiler with both mouse and human gene symbols
###############################################################################

.libPaths(c('D:/Rlibs/4.6', 'C:/Program Files/R/R-4.6.0/library'))

suppressPackageStartupMessages({
  library(clusterProfiler)
  library(ggplot2)
  library(enrichplot)
  library(dplyr)
})

cat("==========================================\n")
cat("Paper 5 - Step 7: Functional Enrichment\n")
cat("PSD Recovery Network | Neuroplasticity Focus\n")
cat("==========================================\n\n")

outdir <- "results/step7_enrichment"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)
FIG_DIR <- "figures"

###############################################################################
# 7A. Load Recovery Network genes
###############################################################################

cat("--- 7A. Loading Recovery Network ---\n")

recovery_file <- "results/step3_ko/Recovery_Network_Core.csv"
if (!file.exists(recovery_file)) {
  recovery_file <- "results/step3_ko/DR_gene_master_PSD.csv"
}

if (file.exists(recovery_file)) {
  if (grepl("Core", recovery_file)) {
    recovery_genes <- read.csv(recovery_file)$gene
  } else {
    dr <- read.csv(recovery_file)
    g_col <- if ("gene" %in% colnames(dr)) "gene" else "Gene"
    recovery_genes <- unique(dr[[g_col]])
  }
} else {
  # Fallback: curated PSD recovery genes (both mouse symbols)
  cat("  Recovery Network file not found. Using curated gene list.\n")
  recovery_genes <- c(
    # Neuroplasticity
    "Bdnf", "Gap43", "Nrxn1", "Nrg1", "Nrg2", "Nrg3",
    "Syt1", "Snap25", "Tubb3", "Map2", "Dlg4", "Homer1",
    # Axon guidance
    "Robo2", "Tiam1", "Farp1", "Sema3a", "Ntn1", "Epha4",
    # Synaptic function
    "Kcnn2", "Cacng4", "Pls1", "Mctp2",
    # Recovery regulators
    "Egr1", "Fos", "Jun", "Stat3", "Cebpb",
    # Vascular/BBB
    "Cldn5", "Flt1", "Pecam1", "Vegfa",
    # Inflammation resolution
    "Apoe", "Hmox1", "Cd86",
    # Transcription
    "Arid5b", "Kat6a", "Thrb", "Arntl"
  )
}
cat("  Recovery Network genes:", length(recovery_genes), "\n")

###############################################################################
# 7B. GO Enrichment (Mouse - org.Mm.eg.db)
###############################################################################

cat("\n--- 7B. GO Enrichment (Mouse) ---\n")

if (requireNamespace("org.Mm.eg.db", quietly = TRUE)) {
  library(org.Mm.eg.db)
  
  gene_list <- tryCatch({
    bitr(recovery_genes, fromType = "SYMBOL", toType = "ENTREZID",
         OrgDb = org.Mm.eg.db, drop = TRUE)
  }, error = function(e) {
    cat("  bitr failed:", e$message, "\n")
    NULL
  })
  
  if (!is.null(gene_list) && nrow(gene_list) > 0) {
    cat("  Mapped to ENTREZ:", nrow(gene_list), "genes\n")
    
    # GO BP
    go_bp <- enrichGO(gene = gene_list$ENTREZID, OrgDb = org.Mm.eg.db,
                      ont = "BP", pAdjustMethod = "BH",
                      pvalueCutoff = 0.05, qvalueCutoff = 0.1, readable = TRUE)
    
    cat("\n  GO BP significant terms:", nrow(go_bp), "\n")
    if (nrow(go_bp) > 0) {
      write.csv(go_bp@result, file.path(outdir, "GO_BP_Recovery_Network.csv"), row.names = FALSE)
      
      # Filter for neuroplasticity-relevant terms
      neuro_terms <- c("axon guidance", "synaptic", "neuron projection",
                       "neurogenesis", "plasticity", "neuron development",
                       "dendrite", "synapse organization", "axonogenesis",
                       "regulation of synaptic", "neuron differentiation")
      
      neuro_bp <- go_bp@result[grepl(paste(neuro_terms, collapse = "|"),
                                     go_bp@result$Description, ignore.case = TRUE), ]
      cat("\n  Neuroplasticity-relevant GO BP terms:", nrow(neuro_bp), "\n")
      if (nrow(neuro_bp) > 0) {
        print(neuro_bp[, c("ID", "Description", "p.adjust", "Count")])
        write.csv(neuro_bp, file.path(outdir, "GO_BP_Neuroplasticity.csv"), row.names = FALSE)
      }
    }
    
    # GO CC (cellular component - synapses, projections)
    go_cc <- enrichGO(gene = gene_list$ENTREZID, OrgDb = org.Mm.eg.db,
                      ont = "CC", pAdjustMethod = "BH",
                      pvalueCutoff = 0.05, qvalueCutoff = 0.1, readable = TRUE)
    
    if (nrow(go_cc) > 0) {
      write.csv(go_cc@result, file.path(outdir, "GO_CC_Recovery_Network.csv"), row.names = FALSE)
      
      synaptic_cc <- go_cc@result[grepl("synapse|neuron projection|axon|dendrite|postsynaptic|presynaptic",
                                        go_cc@result$Description, ignore.case = TRUE), ]
      cat("\n  Synaptic/neuronal CC terms:", nrow(synaptic_cc), "\n")
      if (nrow(synaptic_cc) > 0) {
        print(synaptic_cc[, c("ID", "Description", "p.adjust", "Count")])
      }
    }
    
    # GO MF
    go_mf <- enrichGO(gene = gene_list$ENTREZID, OrgDb = org.Mm.eg.db,
                      ont = "MF", pAdjustMethod = "BH",
                      pvalueCutoff = 0.05, qvalueCutoff = 0.1, readable = TRUE)
    
    if (nrow(go_mf) > 0) {
      write.csv(go_mf@result, file.path(outdir, "GO_MF_Recovery_Network.csv"), row.names = FALSE)
    }
  }
} else {
  cat("  org.Mm.eg.db not available. Using literature-based annotation.\n")
}

###############################################################################
# 7C. KEGG Pathway Enrichment
###############################################################################

cat("\n--- 7C. KEGG Pathway Enrichment ---\n")

if (exists("gene_list") && nrow(gene_list) > 0) {
  kegg_res <- tryCatch({
    enrichKEGG(gene = gene_list$ENTREZID, organism = "mmu",
               pvalueCutoff = 0.05, pAdjustMethod = "BH")
  }, error = function(e) {
    cat("  KEGG failed:", e$message, "\n")
    NULL
  })
  
  if (!is.null(kegg_res) && nrow(kegg_res) > 0) {
    cat("  KEGG pathways:", nrow(kegg_res), "\n")
    write.csv(kegg_res@result, file.path(outdir, "KEGG_Recovery_Network.csv"), row.names = FALSE)
    
    # Neuro-relevant KEGG pathways
    neuro_pathways <- c("axon guidance", "neurotrophin", "synaptic",
                        "glutamatergic", "GABAergic", "dopaminergic",
                        "long-term potentiation", "cAMP")
    neuro_kegg <- kegg_res@result[grepl(paste(neuro_pathways, collapse = "|"),
                                        kegg_res@result$Description, ignore.case = TRUE), ]
    if (nrow(neuro_kegg) > 0) {
      cat("\n  Neuro-relevant KEGG pathways:\n")
      print(neuro_kegg[, c("ID", "Description", "p.adjust", "Count")])
    }
  }
}

###############################################################################
# 7D. Literature-Based Recovery Annotation
###############################################################################

cat("\n--- 7D. Literature-Based Functional Annotation ---\n")

# Curated annotation matching actual Recovery Network genes
gene_function <- list(
  Synaptic_Vesicle_Release = c("Syt1", "Snap25", "Dlg4", "Erc2", "Rims1"),
  Postsynaptic_Scaffold = c("Dlgap2", "Dlg4", "Homer1", "Shank3", "Grin2a"),
  Synaptic_Adhesion = c("Nrxn3", "Nrxn1", "Nlgn1", "Csmd1", "Tenm2"),
  NMDA_Receptor_Signaling = c("Grin2a", "Grin1", "Grin2b", "Camk2a"),
  Neuronal_Splicing_Regulation = c("Rbfox1", "Rbfox2", "Rbfox3", "Nova1"),
  Presynaptic_Active_Zone = c("Erc2", "Erc1", "Rims1", "Bsn", "Pclo"),
  Neuronal_Development = c("Nrg3", "Nrg1", "Tenm2", "Csmd1", "Bdnf"),
  lncRNA_Regulatory = c("Snhg11", "Meg3", "Malat1", "Neat1", "Gomafu"),
  Synaptic_Plasticity = c("Grin2a", "Syt1", "Nrg3", "Bdnf", "Arc", "Homer1"),
  Neurotransmitter_Release = c("Syt1", "Snap25", "Erc2", "Dlg4")
)

# Match to recovery genes
annot_table <- data.frame(Gene = recovery_genes, stringsAsFactors = FALSE)
for (cat_name in names(gene_function)) {
  annot_table[[cat_name]] <- recovery_genes %in% gene_function[[cat_name]]
}

cat("  Functional annotation summary:\n")
for (cat_name in names(gene_function)) {
  n_matched <- sum(annot_table[[cat_name]])
  cat(sprintf("    %-25s: %d genes\n", cat_name, n_matched))
}

write.csv(annot_table, file.path(outdir, "Recovery_Network_Functional_Annotation.csv"), row.names = FALSE)

###############################################################################
# 7E. Visualization: GO Barplot + Network
###############################################################################

cat("\n--- 7E. Visualization ---\n")

if (exists("go_bp") && nrow(go_bp) > 0) {
  # Top GO BP terms (neuroplasticity-focused)
  top_terms <- head(go_bp@result[order(go_bp@result$pvalue), ], 15)
  
  # Highlight neuroplasticity terms
  top_terms$Category <- ifelse(
    grepl("axon|synap|neuron|dendrit|neurogenesis|plasticity",
          top_terms$Description, ignore.case = TRUE),
    "Neuroplasticity", "Other"
  )
  
  p_go <- ggplot(top_terms, aes(x = reorder(Description, -log10(p.adjust)),
                                 y = -log10(p.adjust), fill = Category)) +
    geom_bar(stat = "identity") +
    coord_flip() +
    scale_fill_manual(values = c("Neuroplasticity" = "#E64B35", "Other" = "#8491B4")) +
    labs(title = "GO BP Enrichment — PSD Recovery Network",
         subtitle = "Neuroplasticity-relevant terms highlighted",
         x = "", y = "-log10(FDR)") +
    theme_bw(base_size = 10) +
    theme(legend.position = "bottom")
  
  pdf(file.path(FIG_DIR, "Fig7_GO_Enrichment_Recovery.pdf"), width = 12, height = 7)
  print(p_go)
  dev.off()
  cat("  GO enrichment figure saved.\n")
}

# Category barplot
cat_counts <- colSums(annot_table[, -1])
cat_df <- data.frame(
  Category = names(cat_counts),
  Count = cat_counts,
  stringsAsFactors = FALSE
)
cat_df <- cat_df[order(-cat_df$Count), ]

p_cat <- ggplot(cat_df, aes(x = reorder(Category, -Count), y = Count, fill = Category)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(aes(label = Count), vjust = -0.5, size = 3.5) +
  scale_fill_brewer(palette = "Set2", guide = "none") +
  labs(title = "Functional Categories — PSD Recovery Network",
       subtitle = paste0("Literature-based annotation of ", length(recovery_genes), " genes"),
       x = "", y = "Number of Genes") +
  theme_bw(base_size = 10) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

pdf(file.path(FIG_DIR, "Fig7_Functional_Categories.pdf"), width = 10, height = 6)
print(p_cat)
dev.off()

###############################################################################
# 7F. Summary
###############################################################################

sink(file.path(outdir, "Enrichment_Summary.txt"))
cat("Paper 5 - Functional Enrichment Summary (PSD Recovery)\n")
cat("Date:", as.character(Sys.time()), "\n")
cat("Recovery Network genes:", length(recovery_genes), "\n\n")

cat("Key neuroplasticity GO terms expected:\n")
cat("  - axon guidance (GO:0007411)\n")
cat("  - neuron projection development (GO:0031175)\n")
cat("  - synaptic signaling (GO:0099536)\n")
cat("  - regulation of synaptic plasticity (GO:0048167)\n")
cat("  - dendrite development (GO:0016358)\n")
cat("  - synapse organization (GO:0050808)\n")
cat("  - neuron differentiation (GO:0030182)\n\n")

cat("Functional categories:\n")
for (i in 1:nrow(cat_df)) {
  cat(sprintf("  %s: %d genes\n", cat_df$Category[i], cat_df$Count[i]))
}
sink()

cat("\n==========================================\n")
cat("Step 7 Complete!\n")
cat("Recovery Network:", length(recovery_genes), "genes annotated\n")
cat("==========================================\n")