# Single-Cell Virtual Knockout Reveals Synergistic Gene Networks in Post-Stroke Swallowing Recovery

This repository contains the analysis scripts for the manuscript:  
**"Single-Cell Virtual Knockout Reveals Synergistic Gene Networks in Post-Stroke Swallowing Recovery"**

## Overview

This study uses scTenifoldKnk (single-cell virtual knockout) to identify a Swallowing Recovery Network in post-stroke dysphagia (PSD). The pipeline integrates cross-species DEG analysis, snRNA-seq localization, virtual KO screening, and pairwise sequential double KO to characterize synergistic gene regulatory interactions.

## Pipeline Steps

| Step | Script | Description |
|------|--------|-------------|
| 1 | `Step1_Bulk_DEG_PSD.R` | Cross-species DEG analysis (GSE45006, GSE58294) |
| 2 | `Step2_scRNA_Localization.R` | Single-cell localization of recovery genes in GSE276202 |
| 3 | `Step3_scTenifoldKnk_PSD.R` | Virtual KO screening of 26 recovery-associated DEGs |
| 4 | `Step4_Bootstrap_PSD.R` | Bootstrap robustness analysis (100 iterations) |
| 5 | `Step5_CellType_KO_PSD.R` | Cell-type-specific virtual KO |
| 6 | `Step6_Recovery_Network.R` | Recovery Network definition and characterization |
| 7 | `Step7_Functional_Enrichment.R` | Functional annotation of network genes |
| 8 | `Step8_Drug_Prioritisation.R` | Mechanism-informed drug prioritisation |
| 9 | `Step9_Pairwise_KO_PSD.R` | Pairwise sequential double KO (55 gene pairs) |
| — | `run_pipeline.R` | Master script to run all steps sequentially |
| — | `_Remaster_Figures.R` | Generate publication-quality figures |
| — | `_Generate_Word_Submission.R` | Generate Word submission documents |

## Data Sources

All datasets are publicly available from GEO:
- **GSE276202** - Mouse stroke repair phase snRNA-seq atlas
- **GSE45006** - Mouse bulk RNA-seq (sham vs IS)
- **GSE58294** - Human peripheral blood transcriptomics
- **GSE167991** - Rat NTS/AP snRNA-seq

## Requirements

- R >= 4.5.3
- Key packages: Seurat (v5.0.3), scTenifoldKnk, scTenifoldNet, limma, igraph, tidyverse, ggplot2, pheatmap, officer

## Citation

Xiong Y, et al. Single-Cell Virtual Knockout Reveals Synergistic Gene Networks in Post-Stroke Swallowing Recovery. *Brain Sciences*. (2025).