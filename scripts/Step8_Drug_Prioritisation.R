###############################################################################
# Paper 5 - Step 8: Mechanism-informed Drug Prioritisation
# PSD Recovery Focus: Neuroplasticity-promoting drugs
# NOT: Generic drug repurposing
#
# Drug categories:
#   Tier 1: Pro-neuroplasticity (Cerebrolysin, Citicoline, Fluoxetine)
#   Tier 2: Anti-inflammatory + neuroprotective (Edaravone, Minocycline)
#   Tier 3: Neurotrophic support (NGF, BDNF mimetics)
###############################################################################

cat("==========================================\n")
cat("Paper 5 - Step 8: Mechanism-informed Drug Prioritisation\n")
cat("PSD Swallowing Recovery | Neuroplasticity Focus\n")
cat("==========================================\n\n")

outdir <- "results/step8_drug"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)

###############################################################################
# 8A. Drug-Target-Mechanism Knowledgebase (Neuroplasticity Focus)
###############################################################################

cat("--- 8A. Drug-Target Knowledgebase ---\n")

drug_db <- data.frame(
  Drug = c(
    # Tier 1: Pro-neuroplasticity agents
    "Cerebrolysin", "Citicoline", "Fluoxetine", "Escitalopram",
    "Levodopa", "Amantadine", "Methylphenidate",
    # Tier 2: Anti-inflammatory + neuroprotective
    "Edaravone", "Minocycline", "N-Acetylcysteine", "Melatonin",
    "Dimethyl_Fumarate", "Fingolimod",
    # Tier 3: Neurotrophic
    "Cerebroprotein_Hydrolysate", "NGF", "GDNF",
    # Tier 4: Targeted (from Recovery Network)
    "TAK-242", "Baricitinib", "VX-765", "MCC950",
    "TrkB_Agonist_7_8_DHF", "PPARgamma_Agonist",
    # Tier 5: Rehabilitation adjuncts
    "Botulinum_Toxin_A", "Baclofen", "tDCS", "rTMS"
  ),
  Primary_Target = c(
    "Multiple_neurotrophic", "Phospholipid_membrane", "SERT_5HTT",
    "SERT_5HTT", "Dopamine_receptors", "NMDA_receptor_Dopamine",
    "DAT_NET",
    "Free_radicals_ROS", "MMP9_Microglia", "ROS_Glutathione",
    "MTNR1A_MTNR1B", "NFE2L2_Nrf2", "S1PR1",
    "Multiple_neurotrophic", "NTRK1_NGF_receptor", "RET_GDNF_receptor",
    "TLR4", "JAK1_JAK2", "CASP1", "NLRP3",
    "NTRK2_BDNF_receptor", "PPARG",
    "SNARE_SNAP25", "GABA_B_receptor", "Cortical_excitability",
    "Cortical_excitability"
  ),
  Mechanism = c(
    "Neurotrophic_peptide_mixture", "Membrane_stabilization_ACH_precursor",
    "SSRI_neuroplasticity", "SSRI_neuroplasticity",
    "Dopamine_precursor", "Dopamine_agonist_NMDA_antagonist",
    "Dopamine_norepinephrine_reuptake_inhibitor",
    "Free_radical_scavenger", "Tetracycline_antiinflammatory",
    "Antioxidant_glutathione_precursor", "Antioxidant_circadian_regulator",
    "Nrf2_activator", "S1P_receptor_modulator",
    "Neurotrophic_peptides", "Neurotrophin_NGF_pathway",
    "Neurotrophin_GDNF_pathway",
    "TLR4_antagonist", "JAK_inhibitor", "Caspase1_inhibitor",
    "NLRP3_inflammasome_inhibitor",
    "TrkB_agonist", "PPARgamma_agonist",
    "Neuromuscular_blockade", "GABA_B_agonist",
    "Transcranial_direct_current", "Repetitive_transcranial_magnetic"
  ),
  Recovery_Relevance = c(
    "Neuroplasticity_Direct", "Neuroplasticity_Membrane",
    "Neuroplasticity_SSRI", "Neuroplasticity_SSRI",
    "Neuroplasticity_Dopamine", "Neuroplasticity_Dopamine",
    "Neuroplasticity_Stimulant",
    "Neuroprotection_Antioxidant", "Neuroinflammation_Microglia",
    "Neuroprotection_Antioxidant", "Neuroprotection",
    "Neuroprotection_Nrf2", "Neuroprotection_Immunomodulation",
    "Neurotrophic_Support", "Neurotrophic_NGF",
    "Neurotrophic_GDNF",
    "Recovery_Network_TLR4", "Recovery_Network_JAK_STAT",
    "Recovery_Network_Inflammasome", "Recovery_Network_Inflammasome",
    "Recovery_Network_BDNF", "Recovery_Network_PPARG",
    "Rehabilitation_Adjunct", "Rehabilitation_Spasticity",
    "Rehabilitation_Neuromodulation", "Rehabilitation_Neuromodulation"
  ),
  Clinical_Phase = c(
    "Approved_Stroke_Recovery", "Approved_Stroke_EU_Asia",
    "Approved_FLAME_Trial", "Approved",
    "Phase_II_Stroke", "Approved_Parkinson",
    "Off_label_Stroke_Recovery",
    "Approved_Stroke_Japan", "Approved_Antibiotic",
    "Approved", "OTC_Supplement",
    "Approved_MS", "Approved_MS",
    "Approved_China_Stroke", "Phase_II_Neuropathy",
    "Preclinical",
    "Phase_II", "Approved_RA", "Phase_II",
    "Phase_II", "Preclinical", "Approved_Diabetes",
    "Approved_Dystonia", "Approved_Spasticity",
    "Approved_Neuromodulation", "Approved_Neuromodulation"
  ),
  PSD_Specific_Evidence = c(
    "Clinical_case_series", "RCT_dysphagia_meta",
    "FLAME_RCT_subgroup_dysphagia", "Limited_PSD_data",
    "Dopamine_dysphagia_physiology", "Case_reports",
    "Limited_data",
    "Preclinical_stroke", "Preclinical_neuroprotection",
    "General_neuroprotection", "General",
    "Preclinical_MS", "MS_dysphagia_data",
    "Clinical_China_PSD", "Peripheral_neuropathy",
    "Preclinical_Parkinson",
    "Recovery_Network_Predicted", "Recovery_Network_Predicted",
    "Recovery_Network_Predicted", "Recovery_Network_Predicted",
    "BDNF_mimetic_recovery", "PPARG_neuroprotection",
    "Standard_PSD_treatment", "Standard_spasticity",
    "PSD_neuromodulation_RCT", "PSD_neuromodulation_RCT"
  ),
  stringsAsFactors = FALSE
)

cat("  Drugs in knowledgebase:", nrow(drug_db), "\n")

###############################################################################
# 8B. Drug-Gene Signature Matching (from Recovery Network)
###############################################################################

cat("\n--- 8B. Drug-Gene Matching ---\n")

# Load Recovery Network
recovery_file <- "results/step3_ko/Recovery_Network_Core.csv"
if (!file.exists(recovery_file)) {
  recovery_file <- "results/step3_ko/DR_gene_master_PSD.csv"
}

recovery_genes <- character(0)
if (file.exists(recovery_file)) {
  if (grepl("Core", recovery_file)) {
    recovery_genes <- read.csv(recovery_file)$gene
  } else {
    dr <- read.csv(recovery_file)
    g_col <- if ("gene" %in% colnames(dr)) "gene" else "Gene"
    recovery_genes <- unique(dr[[g_col]])
  }
  cat("  Recovery Network genes:", length(recovery_genes), "\n")
} else {
  cat("  Recovery Network not found. Using curated gene set.\n")
  recovery_genes <- c("Bdnf", "Gap43", "Nrxn1", "Robo2", "Egr1", "Fos", "Jun",
                      "Tlr4", "Stat3", "Mmp9", "Apoe", "Cldn5", "Flt1")
}

# Match drug targets to recovery network genes
drug_db$Network_Match <- 0
drug_db$Matched_Genes <- ""

for (i in 1:nrow(drug_db)) {
  targets <- strsplit(drug_db$Primary_Target[i], "_")[[1]]
  targets_clean <- gsub("_receptor|_pathway|_precursor|_agonist|_antagonist|_inhibitor",
                        "", targets, ignore.case = TRUE)
  
  matched <- c()
  for (t in targets_clean) {
    ms <- grep(t, recovery_genes, ignore.case = TRUE, value = TRUE)
    matched <- c(matched, ms)
  }
  matched <- unique(matched)
  drug_db$Network_Match[i] <- length(matched)
  drug_db$Matched_Genes[i] <- paste(matched, collapse = ";")
}

# Score: Network match + Recovery relevance tier
drug_db$Tier <- ifelse(grepl("Neuroplasticity", drug_db$Recovery_Relevance), 1,
                ifelse(grepl("Neurotrophic", drug_db$Recovery_Relevance), 2,
                ifelse(grepl("Recovery_Network", drug_db$Recovery_Relevance), 2,
                ifelse(grepl("Neuroprotection", drug_db$Recovery_Relevance), 3,
                ifelse(grepl("Rehabilitation", drug_db$Recovery_Relevance), 4, 5)))))

drug_db$Priority_Score <- drug_db$Network_Match * 3 - drug_db$Tier
drug_db <- drug_db[order(-drug_db$Priority_Score, -drug_db$Network_Match), ]

cat("\n  Drug Prioritisation Results:\n")
for (i in 1:nrow(drug_db)) {
  d <- drug_db[i, ]
  stars <- paste(rep("*", min(3, d$Network_Match + 1)), collapse = "")
  cat(sprintf("  %2d. %-30s | %-25s | Net=%d | Tier=%d | %s\n",
    i, paste0(d$Drug, stars), d$Mechanism, d$Network_Match, d$Tier,
    d$Recovery_Relevance))
}

###############################################################################
# 8C. Tiered Recommendation
###############################################################################

cat("\n--- 8C. Tiered Recommendation for PSD Recovery ---\n")

cat("\n  TIER 1: Pro-Neuroplasticity Agents (Highest Priority)\n")
cat("  -------------------------------------------------------\n")
tier1 <- drug_db[drug_db$Tier == 1, ]
for (i in 1:nrow(tier1)) {
  cat(sprintf("    %s: %s | Evidence: %s\n",
    tier1$Drug[i], tier1$Mechanism[i], tier1$PSD_Specific_Evidence[i]))
}

cat("\n  TIER 2: Recovery Network-Targeted Drugs\n")
cat("  ---------------------------------------\n")
tier2 <- drug_db[drug_db$Recovery_Relevance %in%
  c("Recovery_Network_TLR4", "Recovery_Network_JAK_STAT",
    "Recovery_Network_Inflammasome", "Recovery_Network_BDNF"), ]
for (i in 1:nrow(tier2)) {
  cat(sprintf("    %s: %s | Targets: %s | %s\n",
    tier2$Drug[i], tier2$Mechanism[i], tier2$Primary_Target[i],
    tier2$Matched_Genes[i]))
}

cat("\n  TIER 3: Neuroprotection + Anti-inflammatory\n")
cat("  -------------------------------------------\n")
tier3 <- drug_db[drug_db$Tier == 3, ]
for (i in 1:min(5, nrow(tier3))) {
  cat(sprintf("    %s: %s\n", tier3$Drug[i], tier3$Mechanism[i]))
}

cat("\n  TIER 4: Rehabilitation Adjuncts (Clinical Standard)\n")
cat("  ---------------------------------------------------\n")
tier4 <- drug_db[drug_db$Tier == 4, ]
for (i in 1:nrow(tier4)) {
  cat(sprintf("    %s: %s\n", tier4$Drug[i], tier4$Mechanism[i]))
}

###############################################################################
# 8D. Mechanism Graph Summary
###############################################################################

cat("\n--- 8D. Mechanism Summary ---\n")

cat("\n  PSD Recovery Therapeutic Strategy:\n")
cat("  ==================================\n\n")
cat("  Swallowing recovery after stroke requires:\n")
cat("  1. INFLAMMATION RESOLUTION (Microglia):\n")
cat("     - TLR4 antagonists (TAK-242)\n")
cat("     - Inflammasome inhibitors (MCC950, VX-765)\n")
cat("     - JAK/STAT3 inhibitors (Baricitinib)\n\n")
cat("  2. NEUROPLASTICITY PROMOTION (Neuron):\n")
cat("     - BDNF/TrkB pathway activation (7,8-DHF, Fluoxetine)\n")
cat("     - Dopaminergic facilitation (Levodopa, Amantadine)\n")
cat("     - Neurotrophic support (Cerebrolysin, Citicoline)\n\n")
cat("  3. NEUROPROTECTION:\n")
cat("     - Free radical scavenging (Edaravone)\n")
cat("     - Nrf2 activation (Dimethyl Fumarate)\n")
cat("     - Mitochondrial support (Melatonin)\n\n")
cat("  4. REHABILITATION ENHANCEMENT:\n")
cat("     - Neuromodulation (tDCS, rTMS)\n")
cat("     - Spasticity management (Baclofen)\n")

###############################################################################
# 8E. Save Results
###############################################################################

write.csv(drug_db, file.path(outdir, "Drug_Prioritisation_PSD.csv"), row.names = FALSE)

top_drugs <- head(drug_db[drug_db$Network_Match > 0 | drug_db$Tier <= 2, ], 15)
write.csv(top_drugs, file.path(outdir, "Drug_Prioritisation_Top15.csv"), row.names = FALSE)

sink(file.path(outdir, "Drug_Prioritisation_Report.txt"))
cat("========================================\n")
cat("Mechanism-informed Drug Prioritisation\n")
cat("Paper 5: PSD Swallowing Recovery\n")
cat("========================================\n\n")
cat(sprintf("Recovery Network genes: %d\n", length(recovery_genes)))
cat(sprintf("Drug database: %d compounds\n\n", nrow(drug_db)))
cat("Tier 1: Pro-Neuroplasticity (n =", nrow(tier1), ")\n")
cat("Tier 2: Network-Targeted (n =", nrow(tier2), ")\n")
cat("Tier 3: Neuroprotection (n =", nrow(tier3), ")\n")
cat("Tier 4: Rehabilitation (n =", nrow(tier4), ")\n\n")
cat("Top 5 Drug Candidates:\n")
for (i in 1:min(5, nrow(drug_db))) {
  cat(sprintf("  %d. %s (%s) - %s\n",
    i, drug_db$Drug[i], drug_db$Mechanism[i], drug_db$Recovery_Relevance[i]))
}
cat("\nNote: This is mechanism-informed, NOT real CMap connectivity.\n")
cat("Submit gene signatures to https://clue.io/ for validated scores.\n")
sink()

cat("\n==========================================\n")
cat("Step 8 Complete!\n")
cat("Drugs prioritised:", nrow(drug_db), "\n")
cat("Top candidate:", drug_db$Drug[1], "\n")
cat("==========================================\n")