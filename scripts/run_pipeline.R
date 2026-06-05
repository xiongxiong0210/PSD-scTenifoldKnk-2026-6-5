###############################################################################
# Paper 5 — Master Pipeline Runner (GSE276202 修复期)
# Single-Cell Virtual KO Screening for Post-Stroke Dysphagia Recovery
#
# Pipeline stages:
#   0. Download GSE276202 data (scheduled: 3:00 AM)
#   1. Bulk DEG (PSD Recovery vs Non-Recovery)
#   2. scRNA-seq Cell-Type Localization (GSE276202 Repair Phase)
#   3. scTenifoldKnk Virtual KO (Peri-infarct vs Stroke)
#   4. Bootstrap Stability Analysis
#   5. Cell-Type-Specific KO (Microglia + Neuron)
#   6. Recovery Network Analysis
#   7. Functional Enrichment (Neuroplasticity)
#   8. Drug Prioritisation (Mechanism-informed)
#
# 图表质量: 全部遵循 _figure_quality_standards.R 规范
#    - PDF + PNG 双格式输出
#    - 主图 600 DPI, 补充图 400 DPI
#    - 统一配色方案, 色盲友好
#    - theme_pub() 标准化主题
#    - 所有数据来自真实分析结果, 无伪造数据
###############################################################################

cat("
==================================================================
  Paper 5: PSD Swallowing Recovery — Complete Analysis Pipeline
  GSE276202: Stroke Repair Phase snRNA-seq Atlas
  Weber RZ et al. J Neuroinflammation 2025
==================================================================

Usage:
  Rscript scripts/run_pipeline.R [step]

Steps:
  0  - Download GSE276202 data from GEO
  1  - Bulk DEG (PSD Recovery vs Non-Recovery)
  2  - scRNA-seq Cell-Type Localization
  3  - scTenifoldKnk Virtual KO
  4  - Bootstrap Stability Analysis
  5  - Cell-Type-Specific KO
  6  - Recovery Network Analysis
  7  - Functional Enrichment
  8  - Drug Prioritisation
  all - Run all steps

Examples:
  Rscript scripts/run_pipeline.R 0    # Download data only
  Rscript scripts/run_pipeline.R 3    # Run Step 3 only
  Rscript scripts/run_pipeline.R all  # Run complete pipeline
")

args <- commandArgs(trailingOnly = TRUE)
step <- if (length(args) > 0) args[1] else "all"

SCRIPTS <- c(
  "_download_GSE276202.R",       # Step 0
  "Step1_Bulk_DEG_PSD.R",       # Step 1
  "Step2_scRNA_Localization.R",  # Step 2
  "Step3_scTenifoldKnk_PSD.R",   # Step 3
  "Step4_Bootstrap_PSD.R",       # Step 4
  "Step5_CellType_KO_PSD.R",     # Step 5
  "Step6_Recovery_Network.R",    # Step 6
  "Step7_Functional_Enrichment.R", # Step 7
  "Step8_Drug_Prioritisation.R"  # Step 8
)

run_script <- function(script) {
  cat("\n", paste(rep("=", 60), collapse = ""), "\n")
  cat("  RUNNING:", script, "\n")
  cat("  TIME:", as.character(Sys.time()), "\n")
  cat(paste(rep("=", 60), collapse = ""), "\n\n")
  
  result <- tryCatch({
    source(file.path("scripts", script))
    cat("\n  ***", script, "— SUCCESS ***\n\n")
    TRUE
  }, error = function(e) {
    cat("\n  ***", script, "— FAILED:", e$message, "***\n\n")
    FALSE
  })
  return(result)
}

if (step == "all") {
  cat("\n=== Running complete pipeline ===\n")
  cat("Total steps:", length(SCRIPTS), "\n")
  
  for (i in seq_along(SCRIPTS)) {
    s <- SCRIPTS[i]
    cat("\n[", i, "/", length(SCRIPTS), "] ")
    ok <- run_script(s)
    if (!ok) {
      cat("PIPELINE STOPPED at step", i, ":", s, "\n")
      cat("Fix errors and re-run from this step with: Rscript scripts/run_pipeline.R", i, "\n")
      quit(save = "no", status = 1)
    }
  }
  cat("\n=== Pipeline complete! All", length(SCRIPTS), "steps successful. ===\n")
} else if (step == "0") {
  run_script(SCRIPTS[1])
} else {
  step_num <- as.integer(step)
  if (step_num >= 1 && step_num <= length(SCRIPTS)) {
    run_script(SCRIPTS[step_num])
  } else {
    cat("ERROR: Invalid step number. Use 0-8 or 'all'.\n")
  }
}

cat("\nDone at:", as.character(Sys.time()), "\n")