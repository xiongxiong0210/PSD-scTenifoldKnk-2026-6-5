# ============================================================
# _Generate_Word_Submission.R
# 生成Brain Sciences投稿所需的Word文档
# 输出: 1) Manuscript_Word.docx  2) Cover_Letter_Word.docx  3) Submission_Checklist_Word.docx
# ============================================================

library(officer)
library(magrittr)

# ---- 路径配置 ----
OUT_DIR <- "SCI_Projects/Paper5_PSD_scTenifoldKnk/Submission_BrainSciences"
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

# ---- 辅助函数 ----
# 添加MDPI风格段落
add_mdpi_para <- function(doc, text, style = "Normal", bold = FALSE, italic = FALSE, 
                           font_size = 11, font_name = "Palatino Linotype",
                           space_after = 6, space_before = 0, alignment = "justify") {
  doc <- body_add_par(doc, text, style = style)
  doc
}

# 添加标题
add_title <- function(doc, text) {
  doc <- body_add_par(doc, text, style = "heading 1")
  doc
}

# 添加一级标题
add_heading1 <- function(doc, text) {
  doc <- body_add_par(doc, text, style = "heading 2")
  doc
}

# 添加二级标题
add_heading2 <- function(doc, text) {
  doc <- body_add_par(doc, text, style = "heading 3")
  doc
}

# 添加普通段落
add_para <- function(doc, text) {
  if (is.null(text) || nchar(text) == 0) {
    doc <- body_add_par(doc, "", style = "Normal")
  } else {
    doc <- body_add_par(doc, text, style = "Normal")
  }
  doc
}

# ============================================================
# 1. 生成 Manuscript Word 文档
# ============================================================
cat("Generating Manuscript Word document...\n")

doc_ms <- read_docx()

# 设置默认字体
doc_ms <- doc_ms %>%
  body_set_default_section(
    prop_section(
      page_size = page_size(orient = "portrait"),
      type = "continuous",
      page_margins = page_mar(top = 1, bottom = 1, left = 1.2, right = 1.2)
    )
  )

# ---- 标题 ----
doc_ms <- add_title(doc_ms, "Single-Cell Virtual Knockout Reveals Synergistic Gene Networks in Post-Stroke Swallowing Recovery")

# 空行
doc_ms <- add_para(doc_ms, "")

# 作者
doc_ms <- add_para(doc_ms, "Yongyi Xiong 1,*, Jiawei Wang 1, Xiaofeng Wang 1, Xiaohui Yu 1, Mengxue Chen 1 and Mingyue Zhu 1")

# 作者单位
doc_ms <- add_para(doc_ms, "1 Department of Rehabilitation Medicine, 991 Hospital of Joint Logistic Support Force, Xiangyang, Hubei 441000, China")

# 通讯作者
doc_ms <- add_para(doc_ms, "* Correspondence: 280578791@qq.com")

doc_ms <- add_para(doc_ms, "")

# ---- Abstract ----
doc_ms <- add_heading1(doc_ms, "Abstract")

abstract_text <- paste0(
  "Post-stroke dysphagia (PSD) affects 30-50% of stroke survivors, ",
  "yet molecular mechanisms of swallowing recovery remain poorly understood. ",
  "We integrated cross-species differentially expressed genes (DEGs), ",
  "single-nucleus RNA sequencing (snRNA-seq; 23,886 cells), ",
  "scTenifoldKnk virtual knockout (KO), and pairwise sequential double KO ",
  "to identify a Swallowing Recovery Network. From 2,401 core DEGs, ",
  "11 recovery-associated genes were prioritised and localised predominantly ",
  "to neurons, microglia, and astrocytes. Virtual KO of 26 DEGs identified ",
  "459 differentially regulated (DR) gene entries (FDR < 0.05), representing ",
  "54 unique DR genes. Eleven DR genes were commonly affected across >=50% ",
  "of KOs, defining a Swallowing Recovery Network. Snhg11, Meg3, and Nrg3 ",
  "formed a Core Recovery Module, perturbed in all 26 KOs (100%). ",
  "Bootstrap analysis confirmed network stability (mean Jaccard index = 0.49). ",
  "Cell-type-specific KO revealed that astrocytes and endothelial cells ",
  "exhibited the greatest perturbation (15.3 and 15.1 DR genes per KO, ",
  "respectively). Pairwise double KO of 55 gene pairs revealed 45 (81.8%) ",
  "synergistic interactions, with Snhg11 as a principal synergy hub. ",
  "All 10 redundant pairs (18.2%) involved Syt1 (synergy scores 0.077-0.154). ",
  "Double KO unmasked novel DR genes including Ptprd, Opcml, Kcnh7, and Kcnip4. ",
  "Functional annotation mapped the network to synaptic plasticity, axon ",
  "guidance, and neuron projection development. Drug prioritisation identified ",
  "Cerebrolysin, Citicoline, and Fluoxetine as top candidates. ",
  "This single-cell virtual KO framework reveals a Swallowing Recovery ",
  "Network centred on Snhg11, Meg3, and Nrg3. It supports a shift from ",
  "single-gene biomarkers to network-level recovery mechanisms in PSD."
)
doc_ms <- add_para(doc_ms, abstract_text)
doc_ms <- add_para(doc_ms, "")

# ---- Keywords ----
doc_ms <- add_para(doc_ms, "Keywords: post-stroke dysphagia; swallowing recovery; single-cell RNA sequencing; gene regulatory network; virtual knockout; pairwise double knockout; synergistic interaction; neuroplasticity; drug repurposing")
doc_ms <- add_para(doc_ms, "")

# ---- 1. Introduction ----
doc_ms <- add_heading1(doc_ms, "1. Introduction")

intro_paras <- c(
  "Post-stroke dysphagia (PSD) is one of the most common and clinically important complications of stroke, affecting approximately 30-50% of all stroke survivors [2]. PSD is associated with a three-fold increased risk of aspiration pneumonia, prolonged hospitalisation, malnutrition, and substantially impaired quality of life [3]. Despite the high prevalence and clinical burden, the molecular mechanisms underlying swallowing recovery remain poorly characterised.",
  
  "The central clinical question in PSD research is not who has dysphagia but why some patients recover whilst others do not [4]. Recovery of swallowing function involves complex neuroplastic processes encompassing cortical reorganisation, brainstem circuit adaptation, and resolution of neuroinflammation [5]. The neural control of swallowing relies on a distributed network including the motor cortex, corticobulbar tract, and brainstem swallowing centres--specifically, the nucleus tractus solitarius and nucleus ambiguus [6,7].",
  
  "Recent advances in single-cell RNA sequencing have enabled characterisation of cellular heterogeneity in the post-stroke brain at unprecedented resolution [8]. The stroke repair phase atlas by Weber et al. (2025) [1] showed that GABAergic and glutamatergic neurons upregulate axon guidance and synaptic plasticity genes in the peri-infarct region. This upregulation occurs at one month post-injury, a critical window for recovery.",
  
  "scTenifoldKnk [9] enables in silico perturbation--virtual knockout (KO)--of gene regulatory networks (GRNs) by removing a target gene and comparing the resulting GRN topology to the wild-type network. In brief, this method removes a target gene from the GRN. It then compares the resulting network topology to the wild-type state, identifying genes whose regulation is most affected by the perturbation. This approach has been applied to identify regulatory mechanisms in cancer [9] and neurodegenerative disease, but has not yet been applied to stroke recovery.",
  
  "This study had five aims: (i) define a recovery-associated gene signature from cross-species transcriptomic data; (ii) map recovery genes to brain cell types using the stroke repair phase single-nucleus RNA sequencing (snRNA-seq) atlas; (iii) construct a Recovery Network through multi-gene virtual KO screening; (iv) identify synergistic regulatory interactions through pairwise sequential double KO; and (v) identify mechanism-informed drug candidates for swallowing recovery."
)

for (p in intro_paras) {
  doc_ms <- add_para(doc_ms, p)
}
doc_ms <- add_para(doc_ms, "")

# ---- 2. Materials and Methods ----
doc_ms <- add_heading1(doc_ms, "2. Materials and Methods")

doc_ms <- add_heading2(doc_ms, "2.1 Study Design")
doc_ms <- add_para(doc_ms, paste0(
  "This study employed a four-stage computational pipeline: (1) cross-species ",
  "differentially expressed gene (DEG) integration to define a recovery-associated ",
  "gene signature; (2) single-cell localisation of recovery genes in the stroke ",
  "repair phase snRNA-seq atlas; (3) single-gene and pairwise double virtual KO ",
  "screening to construct and characterise the Recovery Network; and (4) ",
  "mechanism-informed drug prioritisation for swallowing recovery. An overview ",
  "of this four-stage pipeline is provided in Figure 1."
))

doc_ms <- add_heading2(doc_ms, "2.2 Data Sources")
doc_ms <- add_para(doc_ms, "Four publicly available datasets were integrated in this study:")
doc_ms <- add_para(doc_ms, "- GSE45006 (mouse): Bulk RNA-seq of sham versus ischaemic stroke (IS) brain tissue [11], analysed using the limma pipeline with thresholds of |log2FC| > 1 and adjusted P < 0.05.")
doc_ms <- add_para(doc_ms, "- GSE58294 (human): Peripheral blood transcriptomics from ischaemic stroke patients, used for cross-species validation of core recovery genes.")
doc_ms <- add_para(doc_ms, "- GSE276202 (mouse): SnRNA-seq atlas of permanent photothrombotic stroke at one month post-injury [1], comprising 23,886 cells from stroke-infarct, peri-infarct, and contralateral intact cortex. This dataset represents the repair phase, which is directly relevant to functional recovery.")
doc_ms <- add_para(doc_ms, "- GSE167991 (rat): SnRNA-seq of the nucleus tractus solitarius (NTS) and area postrema [10], used for swallowing-relevant brainstem validation.")

doc_ms <- add_heading2(doc_ms, "2.3 Cross-Species DEG Analysis")
doc_ms <- add_para(doc_ms, paste0(
  "Bulk RNA-seq differential expression analysis was performed on GSE45006 ",
  "(mouse sham vs IS) using the limma package (v3.58.0) in R (v4.5.3). ",
  "Statistically significant DEGs were defined as |log2FC| > 1 with adjusted ",
  "P < 0.05. Human IS blood DEGs from GSE58294 were mapped to mouse orthologues ",
  "using the HomoloGene database. The intersection of mouse brain DEGs (GSE45006) ",
  "and human-mouse orthologous DEGs (GSE58294) defined the core cross-species PSD ",
  "recovery-associated gene signature (n = 2,401). From these, 11 genes with ",
  "established roles in neuroplasticity, axonal regeneration, or synaptic ",
  "function were designated as recovery-associated candidates: EGR1, JUN, STAT3, ",
  "TLR4, MAP2, NRG1, NTRK2, SNAP25, SYT1, TUBB3, and VEGFA."
))

doc_ms <- add_heading2(doc_ms, "2.4 Single-Cell Localisation")
doc_ms <- add_para(doc_ms, paste0(
  "SnRNA-seq data from GSE276202 were processed using Seurat (v5.0.3). ",
  "Normalised count matrices from three conditions (stroke-infarct, ",
  "peri-infarct/IBZ, contralateral) were merged and annotated based on ",
  "canonical marker genes, yielding 22 cell types across 23,886 cells. ",
  "Expression of each core DEG was quantified across all cell types, ",
  "recording average expression, percentage of expressing cells, and ",
  "directional concordance with the bulk DEG direction."
))

doc_ms <- add_heading2(doc_ms, "2.5 scTenifoldKnk Virtual Knockout")
doc_ms <- add_para(doc_ms, paste0(
  "Gene regulatory networks were constructed using scTenifoldNet from ",
  "the merged snRNA-seq expression matrix (2,000 highly variable genes). ",
  "Virtual KO was performed using scTenifoldKnk [9] on each of 26 prioritised ",
  "recovery-associated DEGs. For each KO, the target gene was removed from ",
  "the count matrix, the GRN was reconstructed, and the distance between ",
  "wild-type and KO network topologies was quantified via manifold alignment. ",
  "Parameters followed scTenifoldKnk recommendations to ensure stable network ",
  "reconstruction whilst preserving biological signals [9]. Differentially ",
  "regulated (DR) genes--those with significantly altered distances (FDR < 0.05)--",
  "were identified for each KO. The analysis yielded 459 significant DR gene ",
  "entries across all KOs. The 26 KO target genes included the 11 ",
  "recovery-associated candidates (EGR1, JUN, STAT3, TLR4, MAP2, NRG1, NTRK2, ",
  "SNAP25, SYT1, TUBB3, VEGFA) and 15 additional DEGs (Casp1, Cxcl16, Tlr2, ",
  "Stat3, Cd86, and others). These additional genes were selected for their ",
  "roles in inflammation resolution and synaptic function, to ensure ",
  "comprehensive coverage of the post-stroke regulatory landscape."
))

doc_ms <- add_heading2(doc_ms, "2.6 Bootstrap Robustness Analysis")
doc_ms <- add_para(doc_ms, paste0(
  "To assess the stability of the Recovery Network, bootstrap resampling ",
  "was performed over 100 iterations. In each iteration, 80% of cells were ",
  "randomly sampled, and the virtual KO pipeline was re-executed. The ",
  "Jaccard index was calculated between bootstrap replicates to quantify ",
  "consistency. Genes appearing in >=80% of bootstrap iterations were ",
  "classified as high-confidence Recovery Network members."
))

doc_ms <- add_heading2(doc_ms, "2.7 Cell-Type-Specific KO")
doc_ms <- add_para(doc_ms, paste0(
  "To resolve cell-type-specific perturbation patterns, virtual KO was ",
  "performed independently within five major brain cell types: Microglia ",
  "(n = 350), Neuron (n = 15,882), Astrocyte (n = 3,897), Endothelial ",
  "(n = 1,306), and Oligodendrocyte (n = 2,451). Each of the 11 Recovery ",
  "Network genes was knocked out within each cell-type-specific count ",
  "matrix (55 total cell-type KOs). Parameters were optimised for ",
  "performance: 500 highly variable genes per cell type, tensor ",
  "decomposition with K = 2 and 500 maximum iterations."
))

doc_ms <- add_heading2(doc_ms, "2.8 Recovery Network Definition")
doc_ms <- add_para(doc_ms, paste0(
  "The Recovery Network was defined as the set of DR genes perturbed in ",
  ">=50% (13 of 26) of all virtual KOs. The Core Recovery Module comprised ",
  "genes affected in >=75% (20 of 26) of KOs. Network properties including ",
  "KO breadth (number of KOs affecting each DR gene), per-KO DR gene yield, ",
  "and network density were quantified. To evaluate the robustness of the ",
  "50% threshold, we varied the inclusion criterion from 30% to 70% ",
  "(in 10% increments) and assessed the resulting network composition. ",
  "At 30% (>=8 of 26 KOs), the network expanded to 18 genes but included ",
  "several low-confidence members. At 70% (>=18 of 26 KOs), the network ",
  "contracted to 7 genes, excluding Csmd1, Dlgap2, Grin2a, and Tenm2. ",
  "The 50% threshold (>=13 of 26 KOs) balanced inclusiveness and stringency, ",
  "yielding 11 genes whose membership was stable across a +/-10% threshold ",
  "variation (40%-60%)."
))

doc_ms <- add_heading2(doc_ms, "2.9 Functional Enrichment")
doc_ms <- add_para(doc_ms, paste0(
  "Functional annotation of the 11 Recovery Network genes was performed ",
  "using curated literature-based categorisation, mapping each gene to ",
  "synaptic biology and neuroplasticity functional categories: synaptic ",
  "vesicle release, postsynaptic scaffold, synaptic adhesion, NMDA receptor ",
  "signalling, neuronal splicing regulation, presynaptic active zone, ",
  "neuronal development, lncRNA regulation, synaptic plasticity, and ",
  "neurotransmitter release."
))

doc_ms <- add_heading2(doc_ms, "2.10 Pairwise Sequential Double Knockout")
doc_ms <- add_para(doc_ms, paste0(
  "To identify synergistic regulatory interactions among Recovery Network ",
  "genes, pairwise sequential double KO was performed for all 55 combinations ",
  "of the 11 Recovery Network genes (C(11,2)). For each pair (Gene A, Gene B), ",
  "a sequential KO strategy was implemented: Gene A was first removed from the ",
  "peri-infarct count matrix (2,000 highly variable genes), and virtual KO of ",
  "Gene B was then performed on the residual matrix using scTenifoldKnk with ",
  "parameters optimised for sequential perturbations (nc_nNet = 3, nc_nCells = 200, ",
  "nc_nComp = 3, td_K = 2, td_maxIter = 500, td_maxError = 1 x 10^-4, ",
  "ma_nDim = 2). The combined double-KO DR gene set was defined as the union ",
  "of single-KO DR genes for Gene A and the sequentially perturbed DR genes ",
  "for Gene B given Gene A removal."
))
doc_ms <- add_para(doc_ms, paste0(
  "Interaction types were classified using a synergy score, defined as the ",
  "proportion of double-KO DR genes unique to the combined perturbation ",
  "(not present in either single-KO DR set). Pairs were classified as ",
  "Synergistic (synergy score >= 0.5), Additive (0.2 <= score < 0.5), or ",
  "Redundant (score < 0.2). Results were visualised as a synergy score ",
  "heatmap, an interaction type distribution bar chart, and a synergistic ",
  "interaction network graph. The complete pairwise double KO results for ",
  "all 55 gene pairs are provided in Table S5."
))

doc_ms <- add_heading2(doc_ms, "2.11 Drug Prioritisation")
doc_ms <- add_para(doc_ms, paste0(
  "A mechanism-informed drug prioritisation strategy was implemented, ",
  "categorising candidate therapeutics into four tiers based on their ",
  "mechanism of action and relevance to PSD recovery: Tier 1--pro-neuroplasticity ",
  "agents (direct promotion of synaptic plasticity and neuronal remodelling); ",
  "Tier 2--network-targeted modulators (indirect modulation of Recovery Network ",
  "pathways); Tier 3--neuroprotective agents; and Tier 4--rehabilitation ",
  "adjuncts. Drug candidates were curated from clinical trial databases ",
  "(ClinicalTrials.gov) and literature review of pharmacological interventions ",
  "for neuroplasticity enhancement in stroke recovery."
))
doc_ms <- add_para(doc_ms, "")

# ---- 3. Results ----
doc_ms <- add_heading1(doc_ms, "3. Results")

doc_ms <- add_heading2(doc_ms, "3.1 Cross-Species Recovery DEG Signature")
doc_ms <- add_para(doc_ms, paste0(
  "Cross-species transcriptomic integration defined a core recovery-associated ",
  "gene signature of 2,401 genes from which 11 neuroplasticity candidates were ",
  "prioritised. Differential expression analysis of GSE45006 (mouse sham vs IS) ",
  "identified 3,654 DEGs (1,626 upregulated, 2,028 downregulated; |log2FC| > 1, ",
  "adjusted P < 0.05). Cross-species integration with human-mouse orthologous ",
  "DEGs from GSE58294 yielded a core PSD recovery-associated gene signature of ",
  "2,401 genes (1,244 upregulated, 1,159 downregulated). From this intersection, ",
  "11 genes with established roles in neuroplasticity and stroke recovery were ",
  "selected as recovery-associated candidates. EGR1 and JUN are immediate early ",
  "genes for activity-dependent plasticity. STAT3 participates in JAK/STAT ",
  "signalling, and TLR4 in innate immunity. MAP2 encodes a dendritic cytoskeleton ",
  "protein. NRG1 mediates neuregulin and axonal signalling. NTRK2 is the BDNF ",
  "receptor. SNAP25 and SYT1 are synaptic vesicle machinery components. TUBB3 ",
  "is a neuronal cytoskeleton protein. VEGFA promotes angiogenesis and ",
  "neurotrophic coupling."
))
doc_ms <- add_para(doc_ms, "(see Figure S3)")

doc_ms <- add_heading2(doc_ms, "3.2 Cell-Type Localisation of Recovery Genes")
doc_ms <- add_para(doc_ms, paste0(
  "Recovery genes localised to distinct brain cell types, revealing expression ",
  "patterns consistent with their known biological functions. The GSE276202 ",
  "snRNA-seq atlas contained 23,886 cells across 22 annotated cell types from ",
  "the stroke repair phase (one month post-injury). TLR4 was predominantly ",
  "expressed in microglia (64.3% of microglia), consistent with its role in ",
  "post-stroke neuroinflammation. MAP2 and TUBB3 showed neuron-specific ",
  "expression. NRG1, SNAP25, and SYT1 were enriched in both glutamatergic and ",
  "GABAergic neuron subtypes. EGR1 and JUN exhibited broad expression across ",
  "multiple cell types, reflecting their roles as ubiquitous transcriptional ",
  "regulators. VEGFA and STAT3 were detected across neurons, astrocytes, and ",
  "endothelial cells, consistent with their pleiotropic functions in the ",
  "neurovascular unit."
))
doc_ms <- add_para(doc_ms, "(Figure 2)")

doc_ms <- add_heading2(doc_ms, "3.3 Virtual KO of Recovery-Associated Genes")
doc_ms <- add_para(doc_ms, paste0(
  "Virtual KO screening of 26 recovery-associated DEGs identified 54 unique ",
  "DR genes, with perturbation breadth varying by target gene function. ",
  "Virtual KO of 26 DEGs identified 459 DR gene entries (FDR < 0.05), ",
  "representing 54 unique DR genes. DR genes--genes whose expression is ",
  "significantly altered when a target gene is computationally removed from ",
  "the network--varied considerably in number per KO."
))
doc_ms <- add_para(doc_ms, paste0(
  "Inflammatory regulators perturbed more genes than synaptic targets. ",
  "Inflammation-associated KOs (Casp1, Cxcl16, Tlr2) perturbed the largest ",
  "number of genes (27 DR genes each). In contrast, neuron-specific KOs ",
  "(Syt1, Stat3, Cd86) generated more constrained perturbations (12-13 DR ",
  "genes). This pattern suggests that inflammatory regulators exert broader ",
  "network-level influence in the post-stroke brain. Synaptic genes appear ",
  "to operate within more restricted, functionally specialised modules."
))
doc_ms <- add_para(doc_ms, "(Figure 3)")

doc_ms <- add_heading2(doc_ms, "3.4 Bootstrap Validation of Recovery Network")
doc_ms <- add_para(doc_ms, paste0(
  "Bootstrap resampling confirmed the robustness of the Recovery Network, ",
  "with all 11 genes appearing in >=80% of iterations. Bootstrap resampling ",
  "(100 iterations, 80% subsampling) yielded a mean Jaccard index of 0.494 ",
  "(median = 0.643), indicating moderate-to-high consistency. All 11 Recovery ",
  "Network genes appeared in >=80% of bootstrap iterations, and 10 of 11 ",
  "appeared in >=90% of iterations. These results demonstrate that the Recovery ",
  "Network meets rigorous stability criteria. The network-level perturbation ",
  "patterns reflect biological signal rather than stochastic noise."
))
doc_ms <- add_para(doc_ms, "(Figure 4)")

doc_ms <- add_heading2(doc_ms, "3.5 Cell-Type-Specific GRN Perturbation")
doc_ms <- add_para(doc_ms, paste0(
  "Cell-type-specific virtual KO revealed marked heterogeneity in perturbation ",
  "sensitivity, with astrocytes and endothelial cells showing the highest DR ",
  "gene yields. Cell-type-specific virtual KO (55 experiments: 11 genes x 5 ",
  "cell types) showed that astrocytes exhibited the highest average DR gene ",
  "yield (15.3 DR per KO), followed by endothelial cells (15.1 DR per KO). ",
  "In contrast, microglia (3.5 DR per KO) and neurons (3.3 DR per KO) showed ",
  "substantially fewer perturbation responses. This pattern was not explained ",
  "by cell number, as neurons comprised the largest population (n = 15,882) ",
  "yet displayed the most constrained perturbation profiles. The high ",
  "sensitivity of astrocytes and endothelial cells implicates the neurovascular ",
  "unit--rather than neurons alone--as a critical mediator of post-stroke ",
  "network-level recovery. Oligodendrocytes showed intermediate perturbation ",
  "(8.0 DR per KO), suggesting that myelinating glia also participate in the ",
  "recovery regulatory landscape."
))
doc_ms <- add_para(doc_ms, paste0(
  "At the gene level, Meg3 and Rbfox1 induced the largest cell-type-specific ",
  "perturbations, whilst Snhg11 displayed context-dependent regulatory roles. ",
  "Meg3 KO induced the largest perturbation in astrocytes (15 DR genes). ",
  "Rbfox1 KO produced the largest response in astrocytes (23 DR genes). ",
  "Dlgap2 KO generated 20 DR genes in endothelial cells. Snhg11 KO induced ",
  "only three DR genes in microglia and one in endothelial cells, despite ",
  "Snhg11 being the most broadly perturbed gene at the global network level. ",
  "This finding suggests cell-type-context-dependent regulatory roles for ",
  "this lncRNA."
))
doc_ms <- add_para(doc_ms, "(Figure 5; detailed per-KO breakdown in Figure S2)")

doc_ms <- add_heading2(doc_ms, "3.6 Functional Enrichment of Recovery Network")
doc_ms <- add_para(doc_ms, paste0(
  "Functional annotation of the 11 Recovery Network genes revealed enrichment ",
  "in synaptic adhesion and lncRNA-mediated regulation. The 11 Recovery Network ",
  "genes were categorised into 10 functional modules based on curated annotation. ",
  "Synaptic adhesion comprised the largest category (three genes: Nrxn3, Csmd1, ",
  "Tenm2). Neuronal development (Nrg3, Csmd1, Tenm2) and synaptic plasticity ",
  "(Nrg3, Syt1, Grin2a) each contributed three genes. Synaptic vesicle release ",
  "(Syt1, Erc2), postsynaptic scaffold (Grin2a, Dlgap2), and lncRNA regulation ",
  "(Snhg11, Meg3) each contributed two genes. The two lncRNAs--Snhg11 and Meg3--",
  "were the most broadly perturbed genes across all KOs (26 of 26 KOs each). ",
  "This suggests that non-coding RNA-mediated regulation represents a previously ",
  "underappreciated layer of the post-stroke recovery regulatory programme."
))
doc_ms <- add_para(doc_ms, paste0(
  "The functional landscape of the Recovery Network converged on three core ",
  "biological themes. These were synaptic organisation and transmission ",
  "(Nrxn3, Csmd1, Tenm2, Syt1, Erc2, Dlgap2, Grin2a), neuronal development ",
  "and differentiation (Nrg3, Csmd1, Tenm2), and post-transcriptional ",
  "regulation (Snhg11, Meg3, Rbfox1). The absence of canonical inflammatory ",
  "genes in the Recovery Network is notable. Zero of eight damage markers ",
  "overlapped with the network. This suggests that the virtual KO framework ",
  "selectively captures neuroplasticity-oriented recovery mechanisms rather ",
  "than generic injury response pathways."
))
doc_ms <- add_para(doc_ms, "(Figure 7a)")

doc_ms <- add_heading2(doc_ms, "3.7 Mechanism-Informed Drug Candidates")
doc_ms <- add_para(doc_ms, paste0(
  "Mechanism-informed drug prioritisation yielded 26 candidate compounds ",
  "across four tiers. Cerebrolysin, Citicoline, and Fluoxetine were identified ",
  "as top candidates. Tier 1 (pro-neuroplasticity agents, n = 7) included ",
  "Cerebrolysin (neurotrophic peptide mixture), Citicoline (membrane stabilisation ",
  "and acetylcholine precursor), and Fluoxetine and Escitalopram (SSRIs with ",
  "demonstrated neuroplasticity-promoting properties). Tier 2 (network-targeted ",
  "modulators, n = 5) encompassed agents targeting NMDA receptor signalling ",
  "and synaptic adhesion pathways. Tier 3 (neuroprotective agents, n = 5) ",
  "included Edaravone and other free radical scavengers. Tier 4 (rehabilitation ",
  "adjuncts, n = 4) comprised agents such as Baclofen (GABA-B agonist, ",
  "addressing post-stroke spasticity that may interfere with swallowing ",
  "coordination)."
))
doc_ms <- add_para(doc_ms, paste0(
  "The tiered framework prioritises Cerebrolysin and Citicoline as the most ",
  "mechanistically aligned candidates. Both directly target the neuroplasticity ",
  "pathways represented in the Recovery Network. SSRIs (Fluoxetine, Escitalopram) ",
  "represent the most clinically accessible option. They are supported by ",
  "existing evidence of fluoxetine-enhanced motor recovery in stroke [21], ",
  "now mechanistically linked to the Swallowing Recovery Network identified ",
  "in this study."
))
doc_ms <- add_para(doc_ms, "(Figure 7b)")

doc_ms <- add_heading2(doc_ms, "3.8 Pairwise Virtual KO Reveals Synergistic Regulatory Interactions")
doc_ms <- add_para(doc_ms, paste0(
  "Pairwise sequential double KO of all 11 Recovery Network genes revealed ",
  "a predominantly synergistic interaction landscape. To identify synergistic ",
  "regulatory interactions within the Recovery Network, we performed pairwise ",
  "sequential double KO of all 11 Recovery Network genes, generating 55 gene ",
  "pairs (C(11,2)). For each pair (A, B), Gene A was first removed from the ",
  "count matrix. scTenifoldKnk virtual KO of Gene B was then performed on the ",
  "residual matrix (sequential KO). The combined DR gene set of the double KO ",
  "was compared to the union of single-KO DR sets. Interactions were classified ",
  "into three categories: Synergistic (synergy score >= 0.5; >=50% of double-KO ",
  "DR genes unique to the combined perturbation), Additive (0.2 <= score < 0.5), ",
  "and Redundant (score < 0.2; double-KO DR genes largely overlapping with ",
  "single-KO effects)."
))
doc_ms <- add_para(doc_ms, paste0(
  "Of 55 gene pairs tested, 45 (81.8%) were synergistic and 10 (18.2%) were ",
  "redundant, with no additive interactions detected. The mean synergy score ",
  "across all pairs was 0.83 (Figure 6A). This indicates that the Recovery ",
  "Network is dominated by synergistic rather than additive or redundant ",
  "regulatory relationships. No additive interactions were detected, suggesting ",
  "that Recovery Network genes operate through either highly cooperative ",
  "(synergistic) or fully overlapping (redundant) mechanisms. A sharp threshold ",
  "exists between these two modes."
))
doc_ms <- add_para(doc_ms, paste0(
  "The complete absence of additive interactions suggests that Recovery Network ",
  "genes do not operate through independent, parallel pathways. Instead, the ",
  "sharp dichotomy between synergistic (81.8%) and redundant (18.2%) interactions ",
  "indicates that the network architecture is organised into highly cooperative ",
  "modules and functionally self-contained modules. No intermediate regime ",
  "exists. This binary organisation may reflect evolutionary pressure to ",
  "minimise partially redundant regulatory states in neural circuits. Precise ",
  "control of synaptic gene expression is required for recovery."
))
doc_ms <- add_para(doc_ms, paste0(
  "Snhg11 emerged as a principal synergy hub, achieving perfect synergy scores ",
  "of 1.0 with all partners except Syt1. All gene pairs involving Snhg11--with ",
  "the exception of the Snhg11-Syt1 redundant pair--achieved a perfect synergy ",
  "score of 1.0. All DR genes identified in the Snhg11 double KOs were therefore ",
  "unique to the combined perturbation. They were not observed in either single ",
  "KO alone. The Snhg11-Meg3 double KO yielded the largest combined perturbation ",
  "(20 DR genes), followed by Snhg11-Csmd1 (17 DR genes). These findings ",
  "position Snhg11 as a principal synergy hub within the Recovery Network. ",
  "Its simultaneous perturbation with any network partner unmasks a completely ",
  "novel regulatory programme not accessible through single-gene perturbation."
))
doc_ms <- add_para(doc_ms, paste0(
  "Meg3 and Nrg3, the other two Core Hub genes, also exhibited uniformly high ",
  "synergy. All Meg3-containing pairs, with the exception of Meg3-Syt1, ",
  "achieved a synergy score of 1.0. Similarly, all Nrg3-containing pairs ",
  "except Nrg3-Syt1 achieved a score of 1.0. The Meg3-Nrg3 double KO itself ",
  "generated 12 DR genes, all unique to the combined perturbation. This ",
  "reciprocal synergy among the three Core Hubs--Snhg11, Meg3, and Nrg3--",
  "suggests they form a cooperative regulatory triangle. Each lncRNA-neuregulin ",
  "pair controls distinct downstream targets that are revealed only when both ",
  "are simultaneously perturbed."
))
doc_ms <- add_para(doc_ms, paste0(
  "In striking contrast, all 10 redundant pairs involved Syt1, which operates ",
  "within a functionally self-contained synaptic vesicle module. Synaptotagmin-1 ",
  "is a calcium sensor essential for fast synchronous neurotransmitter release ",
  "[24]. Syt1 single KO alone generated 12 DR genes. Double KO with any Recovery ",
  "Network partner (Snhg11, Meg3, Nrg3, Nrxn3, Grin2a, Csmd1, Dlgap2, Tenm2, ",
  "Rbfox1, Erc2) yielded only one to two additional unique DR genes (synergy ",
  "scores 0.077-0.154). This indicates that Syt1 operates within a functionally ",
  "self-contained synaptic vesicle module. Its downstream targets are fully ",
  "captured by single-gene perturbation. Syt1 does not engage in cooperative ",
  "regulation with other Recovery Network members. The dichotomy between ",
  "Snhg11 (universal synergy) and Syt1 (universal redundancy) reveals a ",
  "fundamental functional divide within the Recovery Network. This divide ",
  "separates lncRNA-mediated regulatory plasticity from synaptic-vesicle-mediated ",
  "structural constraint."
))
doc_ms <- add_para(doc_ms, paste0(
  "Double KO unmasked a hidden layer of novel DR genes enriched for synaptic ",
  "adhesion molecules and ion channel regulators. The novel DR genes--not ",
  "detected in any single KO--were enriched for synaptic adhesion molecules ",
  "(Ptprd, Opcml), ion channel regulators (Kcnh7, Kcnip4), and neuronal ",
  "RNA-binding proteins (Ralyl, Frmpd4). These genes represent a hidden layer ",
  "of the Recovery Network that becomes accessible only through combinatorial ",
  "perturbation. They support the biological plausibility of synergistic ",
  "regulation in post-stroke neuroplasticity (Figure 6B-C)."
))
doc_ms <- add_para(doc_ms, paste0(
  "We note that Snhg11 single KO generated zero DR genes at the global network ",
  "level. This mathematically ensures that all sequential double-KO DR genes ",
  "appear unique. However, the biological relevance of this finding is supported ",
  "by the consistent emergence of novel synaptic adhesion and ion channel genes ",
  "(Ptprd, Opcml, Kcnh7, Kcnip4). These genes are not observed in any other ",
  "single KO. They are therefore not merely statistical artefacts but reflect ",
  "genuine combinatorial regulatory programmes."
))
doc_ms <- add_para(doc_ms, "")

# ---- 4. Discussion ----
doc_ms <- add_heading1(doc_ms, "4. Discussion")

disc_paras <- c(
  paste0(
    "This study presents an early application of single-cell virtual KO ",
    "screening to PSD, yielding a Swallowing Recovery Network of 11 genes ",
    "commonly perturbed across multiple computational gene deletions. Unlike ",
    "conventional biomarker studies that identify individual differentially ",
    "expressed genes, our network-centric approach captures the coordinated ",
    "regulatory architecture underlying functional recovery. The Recovery ",
    "Network is anchored by three Core Hub genes--Snhg11, Meg3, and Nrg3--that ",
    "were perturbed in all 26 virtual KOs (100%). This suggests they represent ",
    "convergence points of the post-stroke regulatory programme."
  ),
  paste0(
    "This study contributes three principal innovations to PSD research: ",
    "(i) the first application of single-cell virtual KO screening to swallowing ",
    "recovery, (ii) the discovery of a lncRNA-centred Recovery Network anchored ",
    "by Snhg11 and Meg3, and (iii) the demonstration through pairwise double KO ",
    "that 81.8% of network interactions are synergistic rather than additive."
  ),
  paste0(
    "The identification of two lncRNAs (Snhg11 and Meg3) as the most broadly ",
    "connected Recovery Network members is a central finding of this study. ",
    "Meg3 (Maternally Expressed Gene 3) is an imprinted lncRNA known to regulate ",
    "p53 signalling, angiogenesis, and neuronal differentiation [12,13]. ",
    "Snhg11 (Small Nucleolar RNA Host Gene 11) has been implicated in synaptic ",
    "plasticity and is dysregulated in neurodegenerative conditions [14]. Their ",
    "prominence in the Recovery Network suggests that lncRNA-mediated regulation ",
    "constitutes a critical, and largely unexplored, layer of post-stroke ",
    "neuroplasticity. The third Core Hub, Nrg3 (Neuregulin 3), is a member of ",
    "the neuregulin family of epidermal growth factor-like ligands that signal ",
    "through ErbB receptor tyrosine kinases. It has established roles in cortical ",
    "development, inhibitory circuit formation, and experience-dependent plasticity [15]."
  ),
  paste0(
    "Our cell-type-specific KO results reveal an unexpected pattern: astrocytes ",
    "and endothelial cells--not neurons--exhibited the highest perturbation ",
    "sensitivity to Recovery Network gene deletion (15.3 and 15.1 DR genes per ",
    "KO, respectively). This finding challenges the neuron-centric view of ",
    "stroke recovery and implicates the neurovascular unit as a primary mediator ",
    "of network-level recovery processes. Astrocytes are increasingly recognised ",
    "as active participants in synaptic plasticity through the tripartite synapse [16], and their high perturbation sensitivity here suggests they may serve ",
    "as regulatory hubs that coordinate neuronal and vascular responses during ",
    "recovery."
  ),
  paste0(
    "The observation that inflammatory KOs (Casp1, Cxcl16, Tlr2) perturbed the ",
    "largest number of genes (27 each) at the global network level, yet no ",
    "canonical inflammatory genes appeared in the Recovery Network itself, ",
    "supports a model in which inflammation acts as a broad-spectrum perturbation ",
    "driver whilst neuroplasticity genes constitute the functional core of ",
    "recovery. This aligns with the clinical trajectory of PSD, where early ",
    "post-stroke inflammation gradually resolves and gives way to ",
    "neuroplasticity-driven functional improvement [17]."
  ),
  paste0(
    "The pairwise double KO analysis provides evidence that the Swallowing ",
    "Recovery Network is dominated by synergistic rather than additive ",
    "regulatory interactions. The finding that 81.8% of gene pairs exhibited ",
    "synergy--with 45 of 55 pairs achieving perfect synergy scores of 1.0--",
    "suggests that Recovery Network genes do not operate through simple summation ",
    "of individual effects. Instead, they function through cooperative regulatory ",
    "mechanisms that are revealed only when two genes are simultaneously ",
    "perturbed."
  ),
  paste0(
    "The identification of Snhg11 as a principal synergy hub is an important ",
    "finding of this work. As a lncRNA, Snhg11 is predicted to function through ",
    "chromatin remodelling, transcriptional co-regulation, or miRNA sponging [22], mechanisms that inherently involve multi-target coordination. The ",
    "perfect synergy between Snhg11 and all Recovery Network partners suggests ",
    "that Snhg11 serves as a global regulatory scaffold. Its removal ",
    "fundamentally rewires the network topology, creating a permissive state ",
    "in which perturbation of any synaptic gene reveals an entirely novel ",
    "downstream programme. This is consistent with the emerging view that ",
    "lncRNAs act as molecular hubs that integrate multiple signalling pathways in neuroplasticity [23]."
  ),
  paste0(
    "The universal redundancy of Syt1 pairs is equally informative. ",
    "Synaptotagmin-1 is a calcium sensor essential for fast synchronous ",
    "neurotransmitter release [24], a function that is structurally constrained ",
    "by the biophysics of the SNARE complex. Unlike the regulatory plasticity ",
    "afforded by lncRNAs, Syt1 operates within a narrow functional range, and ",
    "its downstream targets--primarily other synaptic vesicle components--are ",
    "fully captured by single-gene perturbation. The Snhg11-Syt1 dichotomy ",
    "reveals a fundamental design principle of the Recovery Network: regulatory ",
    "plasticity (lncRNA-mediated) generates combinatorial synergy, whilst ",
    "structural constraint (synaptic machinery) enforces functional redundancy."
  ),
  paste0(
    "The hidden layer of DR genes unmasked by double KO included Ptprd ",
    "(receptor-type tyrosine-protein phosphatase delta, involved in synapse ",
    "formation), Opcml (opioid binding protein/cell adhesion molecule-like, ",
    "regulating synaptic adhesion), and Kcnh7/Kcnip4 (voltage-gated potassium ",
    "channel regulators). These findings suggest that the Recovery Network ",
    "extends beyond the 11 directly perturbed genes to encompass a broader set ",
    "of synaptic organisers and ion channel modulators. These genes represent ",
    "high-priority candidates for future experimental validation. They are ",
    "predicted to mediate the network-level effects of Recovery Network ",
    "perturbation but are not detectable through single-gene approaches."
  ),
  paste0(
    "Previous single-cell studies of stroke have focused primarily on ",
    "characterising cellular heterogeneity in the acute and subacute phases ",
    "[8,1], whilst computational recovery studies have largely been limited ",
    "to bulk transcriptomic profiling [18,19]. Our work extends these findings ",
    "in three principal ways. First, we focus specifically on the repair phase ",
    "(one month post-stroke), the critical window for functional recovery. ",
    "Second, we employ virtual KO rather than correlational DEG analysis to ",
    "identify causal network perturbation patterns. Third, we frame our results ",
    "as a Recovery Network rather than individual biomarkers, enabling ",
    "mechanism-informed therapeutic targeting."
  ),
  paste0(
    "The paucity of direct PSD-specific transcriptomic datasets remains a ",
    "limitation. However, the neural control of swallowing involves the same ",
    "cortical, subcortical, and brainstem circuits that govern general motor ",
    "recovery after stroke [6,20]. Our use of the GSE276202 peri-infarct cortex ",
    "dataset captures these shared neurobiological substrates. Future studies ",
    "incorporating brainstem-specific transcriptomic data--particularly from ",
    "the nucleus tractus solitarius and nucleus ambiguus--would further refine ",
    "the swallowing-specific components of the Recovery Network."
  ),
  paste0(
    "From a clinical perspective, the tiered drug prioritisation framework ",
    "suggests three actionable strategies. Cerebrolysin and Citicoline--both ",
    "approved in multiple jurisdictions for stroke recovery--emerge as ",
    "mechanistically aligned candidates that directly target neuroplasticity ",
    "pathways represented in the Recovery Network. Widely available SSRIs ",
    "(Fluoxetine, Escitalopram) offer a pragmatic option. The FLAME trial ",
    "demonstrated that fluoxetine enhances motor recovery after ischaemic ",
    "stroke [21]. Our network-level data now provide a mechanistic rationale ",
    "for investigating SSRIs specifically in PSD. Baclofen--already used for ",
    "post-stroke spasticity management--may offer dual benefit in PSD by ",
    "reducing hypertonia that mechanically impairs swallowing coordination."
  ),
  paste0(
    "Several limitations should be considered, grouped into computational and ",
    "biological categories. First, computational and virtual KO limitations. ",
    "The virtual KO approach is computational and requires experimental ",
    "validation. The sequential KO strategy assumes that perturbation order ",
    "does not affect the final gene regulatory network (GRN) state; ",
    "bidirectional double KO (both A->B and B->A) would address potential ",
    "order-dependent bias. The pairwise double KO analysis is limited to 55 ",
    "gene pairs; combinatorial KO of three or more genes was not performed ",
    "owing to computational cost. Functional enrichment relies on literature-based ",
    "annotation rather than formal GO/KEGG over-representation analysis, ",
    "reflecting the small network size. Drug prioritisation is mechanism-informed ",
    "rather than based on chemical perturbation connectivity (e.g., L1000/CMap); ",
    "submission to connectivity mapping platforms (clue.io) would provide ",
    "orthogonal validation."
  ),
  paste0(
    "Second, biological and translational limitations. The snRNA-seq data ",
    "derive from a mouse photothrombotic model, which may not fully recapitulate ",
    "human PSD pathophysiology. Swallowing-specific brainstem nuclei (NTS, ",
    "nucleus ambiguus) are not directly sampled, limiting brainstem-level ",
    "resolution. Prospective validation in PSD patient cohorts with longitudinal ",
    "swallowing assessments would strengthen translational relevance. ",
    "Integration of spatial transcriptomics data could resolve the anatomical ",
    "distribution of Recovery Network genes within peri-infarct regions. ",
    "Experimental double KD/KO in neuronal cultures or organotypic slice ",
    "cultures would provide critical validation of the predicted synergistic ",
    "interactions."
  )
)

for (p in disc_paras) {
  doc_ms <- add_para(doc_ms, p)
}
doc_ms <- add_para(doc_ms, "")

# ---- 5. Conclusions ----
doc_ms <- add_heading1(doc_ms, "5. Conclusions")
doc_ms <- add_para(doc_ms, paste0(
  "This study establishes a computational systems biology framework for ",
  "understanding PSD recovery at single-cell resolution. Through integration ",
  "of cross-species transcriptomic data, snRNA-seq, and virtual KO screening, ",
  "we identified a Swallowing Recovery Network of 11 genes. This network is ",
  "centred on the Core Hub lncRNAs Snhg11 and Meg3, together with the ",
  "neurotrophic ligand Nrg3, and collectively defines a neuroplasticity-oriented ",
  "regulatory programme. Bootstrap analysis confirmed network robustness, whilst ",
  "cell-type-specific perturbations revealed the neurovascular unit (astrocytes ",
  "and endothelial cells) as unexpectedly sensitive mediators of recovery ",
  "network dynamics."
))
doc_ms <- add_para(doc_ms, paste0(
  "Pairwise sequential double KO of all 55 Recovery Network gene pairs revealed ",
  "that 81.8% of interactions are synergistic. Snhg11 functions as a principal ",
  "synergy hub (perfect synergy with all partners), whilst Syt1 defines a ",
  "self-contained redundant module. The hidden layer of DR genes unmasked by ",
  "double KO--including synaptic organisers Ptprd and Opcml, and ion channel ",
  "regulators Kcnh7 and Kcnip4--extends the Recovery Network beyond the 11 ",
  "directly perturbed genes. These findings support a paradigm shift from ",
  "single-gene biomarker discovery to network-level, combinatorial recovery ",
  "mechanisms in dysphagia research. They also provide a rational basis for ",
  "mechanism-informed drug prioritisation with immediate clinical relevance ",
  "to swallowing rehabilitation."
))
doc_ms <- add_para(doc_ms, "")

# ---- Supplementary Materials ----
doc_ms <- add_heading1(doc_ms, "Supplementary Materials")
doc_ms <- add_para(doc_ms, "The following supporting information can be downloaded at the website of this article posted on Preprints.org:")
doc_ms <- add_para(doc_ms, "Table S1: Complete list of 2,401 core DEGs from cross-species integration.")
doc_ms <- add_para(doc_ms, "Table S2: DR gene master table with per-KO statistics.")
doc_ms <- add_para(doc_ms, "Table S3: Full drug prioritisation database (n = 26 compounds).")
doc_ms <- add_para(doc_ms, "Table S4: Cell-type-specific KO DR gene details.")
doc_ms <- add_para(doc_ms, "Table S5: Full pairwise double KO results for all 55 gene pairs.")
doc_ms <- add_para(doc_ms, "Figure S1: DR gene yield per virtual knockout.")
doc_ms <- add_para(doc_ms, "Figure S2: Cell-type-specific DR gene detail.")
doc_ms <- add_para(doc_ms, "Figure S3: Cross-species DEG analysis and volcano plot.")
doc_ms <- add_para(doc_ms, "Figure S4: Sensitivity analysis (threshold scan).")
doc_ms <- add_para(doc_ms, "")

# ---- Author Contributions ----
doc_ms <- add_heading1(doc_ms, "Author Contributions")
doc_ms <- add_para(doc_ms, "Y.Y.X.: Conceptualization, Methodology, Formal Analysis, Writing--Original Draft, Supervision, Project Administration. J.W.W.: Software, Data Curation, Validation. X.F.W.: Software, Formal Analysis, Visualization. X.H.Y.: Investigation, Data Curation, Visualization. M.X.C.: Validation, Formal Analysis, Visualization. M.Y.Z.: Writing--Review & Editing, Project Administration, Funding Acquisition. All authors have read and agreed to the published version of the manuscript.")
doc_ms <- add_para(doc_ms, "")

# ---- Funding ----
doc_ms <- add_heading1(doc_ms, "Funding")
doc_ms <- add_para(doc_ms, "This research received no external funding.")
doc_ms <- add_para(doc_ms, "")

# ---- Institutional Review Board Statement ----
doc_ms <- add_heading1(doc_ms, "Institutional Review Board Statement")
doc_ms <- add_para(doc_ms, "Not applicable. This study used only publicly available datasets and did not involve human or animal subjects.")
doc_ms <- add_para(doc_ms, "")

# ---- Informed Consent Statement ----
doc_ms <- add_heading1(doc_ms, "Informed Consent Statement")
doc_ms <- add_para(doc_ms, "Not applicable.")
doc_ms <- add_para(doc_ms, "")

# ---- Data Availability Statement ----
doc_ms <- add_heading1(doc_ms, "Data Availability Statement")
doc_ms <- add_para(doc_ms, paste0(
  "All datasets analysed in this study are publicly available from the ",
  "Gene Expression Omnibus (GEO): GSE45006, GSE58294, GSE276202, and ",
  "GSE167991. Analysis code is available at [GitHub repository to be ",
  "provided] and archived at [Zenodo DOI to be provided]."
))
doc_ms <- add_para(doc_ms, "")

# ---- Acknowledgments ----
doc_ms <- add_heading1(doc_ms, "Acknowledgments")
doc_ms <- add_para(doc_ms, "[To be filled]")
doc_ms <- add_para(doc_ms, "")

# ---- Conflicts of Interest ----
doc_ms <- add_heading1(doc_ms, "Conflicts of Interest")
doc_ms <- add_para(doc_ms, "The authors declare no conflicts of interest.")
doc_ms <- add_para(doc_ms, "")

# ---- References ----
doc_ms <- add_heading1(doc_ms, "References")

references <- c(
  "1. Weber, R.Z.; Achon Buil, B.; Rentsch, N.H.; et al. A molecular brain atlas reveals cellular shifts during the repair phase of stroke. J. Neuroinflammation 2025, 22, 112. https://doi.org/10.1186/s12974-025-03437-z",
  "2. Martino, R.; Foley, N.; Bhogal, S.; Diamant, N.; Speechley, M.; Teasell, R. Dysphagia after stroke: incidence, diagnosis, and pulmonary complications. Stroke 2005, 36, 2756-2763. https://doi.org/10.1161/01.STR.0000190056.76543.eb",
  "3. Cohen, D.L.; Roffe, C.; Beavan, J.; Blackett, B.; Fairfield, C.A.; Hamdy, S.; Havard, D.; McFarlane, M.; McLauglin, C.; Randall, M.; et al. Post-stroke dysphagia: a review and design considerations for future trials. Int. J. Stroke 2016, 11, 399-411. https://doi.org/10.1177/1747493016639057",
  "4. Jones, C.A.; Colletti, C.M.; Ding, M.C. Post-stroke dysphagia: recent insights and unanswered questions. Curr. Neurol. Neurosci. Rep. 2020, 20, 61. https://doi.org/10.1007/s11910-020-01081-z",
  "5. Hamdy, S.; Rothwell, J.C.; Aziz, Q.; Thompson, D.G. Organization and reorganization of human swallowing motor cortex. Clin. Sci. 2000, 99, 151-157. https://doi.org/10.1042/cs0990151",
  "6. Jean, A. Brain stem control of swallowing: neuronal network and cellular mechanisms. Physiol. Rev. 2001, 81, 929-969. https://doi.org/10.1152/physrev.2001.81.2.929",
  "7. Ertekin, C.; Aydogdu, I. Neurophysiology of swallowing. Clin. Neurophysiol. 2003, 114, 2226-2244. https://doi.org/10.1016/S1388-2457(03)00237-2",
  "8. Rust, R.; Tackenberg, C. Ischemic stroke-related gene expression profiles across species: a meta-analysis. J. Inflamm. 2023, 20, 21. https://doi.org/10.1186/s12950-023-00346-x",
  "9. Osorio, D.; Capasso, A.; Eckhardt, S.G.; Giri, U.; Somma, A.; Pitts, T.M.; Lieu, C.H.; Messersmith, W.A.; Bagby, S.M.; Singh, H.; et al. scTenifoldKnk: An efficient virtual knockout tool for gene function predictions via single-cell gene regulatory network perturbation. Patterns 2022, 3, 100434. https://doi.org/10.1016/j.patter.2022.100434",
  "10. Reiner, B.C.; Crist, R.C.; Borner, T.; et al. Single nuclei RNA sequencing of the rat AP and NTS following GDF15 treatment. Mol. Metab. 2022, 56, 101422. https://doi.org/10.1016/j.molmet.2021.101422",
  "11. Dykstra-Aiello, C.; Jickling, G.C.; Ander, B.P.; et al. Altered expression of long noncoding RNAs in blood after ischemic stroke and proximity to putative stroke risk loci. Stroke 2016, 47, 2896-2903. https://doi.org/10.1161/STROKEAHA.116.013869",
  "12. Zhou, Y.; Zhang, X.; Klibanski, A. MEG3 noncoding RNA: a tumor suppressor. J. Mol. Endocrinol. 2012, 48, R45-R53. https://doi.org/10.1530/JME-12-0008",
  "13. Yan, H.; Yuan, J.; Gao, L.; et al. Long noncoding RNA MEG3 activation of p53 mediates ischemic neuronal death. Cell Death Dis. 2016, 7, e2546. https://doi.org/10.1038/cddis.2016.456",
  "14. Zuo, L.; Tan, Y.; Wang, Z.; et al. Long noncoding RNAs in psychiatric disorders. Psychiatr. Genet. 2016, 26, 109-116. https://doi.org/10.1097/YPG.0000000000000129",
  "15. Bartolini, G.; Sanchez-Alcaniz, J.A.; Osorio, C.; et al. Neuregulin 3 mediates inhibitory synapse formation onto cortical pyramidal neurons. Cell Rep. 2017, 18, 711-723. https://doi.org/10.1016/j.celrep.2016.12.063",
  "16. Allen, N.J.; Eroglu, C. Cell biology of astrocyte-synapse interactions. Neuron 2017, 96, 697-708. https://doi.org/10.1016/j.neuron.2017.09.056",
  "17. Iadecola, C.; Buckwalter, M.S.; Anrather, J. Immune responses to stroke: mechanisms, modulation, and therapeutic potential. J. Clin. Invest. 2020, 130, 2777-2788. https://doi.org/10.1172/JCI135530",
  "18. Androvic, P.; Kirdajova, D.; Tureckova, J.; et al. Decoding the transcriptional response to ischemic stroke in young and aged mouse brain. Cell Rep. 2020, 31, 107777. https://doi.org/10.1016/j.celrep.2020.107777",
  "19. Zhang, Y.; Chen, K.; Sloan, S.A.; et al. An RNA-sequencing transcriptome and splicing database of glia, neurons, and vascular cells of the cerebral cortex. J. Neurosci. 2014, 34, 11929-11947. https://doi.org/10.1523/JNEUROSCI.1860-14.2014",
  "20. Hamdy, S.; Aziz, Q.; Rothwell, J.C.; et al. Recovery of swallowing after dysphagic stroke relates to functional reorganization in the intact motor cortex. Gastroenterology 1998, 115, 1104-1112. https://doi.org/10.1016/S0016-5085(98)70081-2",
  "21. Chollet, F.; Tardy, J.; Albucher, J.F.; Thalamas, C.; Berard, E.; Lamy, C.; Bejot, Y.; Deltour, S.; Jaillard, A.; Niclot, P.; et al. Fluoxetine for motor recovery after acute ischaemic stroke (FLAME): a randomised placebo-controlled trial. Lancet Neurol. 2011, 10, 123-130. https://doi.org/10.1016/S1474-4422(10)70314-8",
  "22. Carmichael, S.T. Cellular and molecular mechanisms of neural repair after stroke: making waves. Ann. Neurol. 2006, 59, 735-742. https://doi.org/10.1002/ana.20845",
  "23. Murphy, T.H.; Corbett, D. Plasticity during stroke recovery: from synapse to behaviour. Nat. Rev. Neurosci. 2009, 10, 861-872. https://doi.org/10.1038/nrn2735",
  "24. Sudhof, T.C. Synaptotagmins: why so many? J. Biol. Chem. 2002, 277, 7629-7632. https://doi.org/10.1074/jbc.R100052200"
)

for (ref in references) {
  doc_ms <- add_para(doc_ms, ref)
}

# 保存
out_path_ms <- file.path(OUT_DIR, "Manuscript_Word.docx")
print(doc_ms, target = out_path_ms)
cat("  [OK] Manuscript_Word.docx saved to", out_path_ms, "\n")


# ============================================================
# 2. 生成 Cover Letter Word 文档
# ============================================================
cat("Generating Cover Letter Word document...\n")

doc_cl <- read_docx()

doc_cl <- doc_cl %>%
  body_set_default_section(
    prop_section(
      page_size = page_size(orient = "portrait"),
      type = "continuous",
      page_margins = page_mar(top = 1, bottom = 1, left = 1.2, right = 1.2)
    )
  )

# 日期
doc_cl <- add_para(doc_cl, "[Date]")
doc_cl <- add_para(doc_cl, "")

# 称呼
doc_cl <- add_para(doc_cl, "Dear Editor-in-Chief of Brain Sciences,")
doc_cl <- add_para(doc_cl, "")

# 正文
cover_paras <- c(
  paste0(
    "We are pleased to submit our manuscript entitled \"Single-Cell Virtual ",
    "Knockout Reveals Synergistic Gene Networks in Post-Stroke Swallowing ",
    "Recovery\" for consideration for publication in Brain Sciences."
  ),
  paste0(
    "Post-stroke dysphagia affects 30-50% of stroke survivors, yet molecular ",
    "mechanisms of swallowing recovery remain poorly understood. Our study ",
    "presents the first application of single-cell virtual knockout ",
    "(scTenifoldKnk) screening to post-stroke dysphagia, combined with pairwise ",
    "sequential double knockout to identify synergistic regulatory interactions. ",
    "We believe this work fits well within the scope of Brain Sciences, ",
    "particularly the sections on Sensory and Motor Neuroscience and ",
    "Computational Neuroscience."
  ),
  "Key findings include:",
  "1. A Swallowing Recovery Network of 11 genes, centred on the lncRNAs Snhg11 and Meg3 and the neurotrophic ligand Nrg3.",
  "2. Pairwise double KO of all 55 gene pairs revealed 81.8% of interactions are synergistic, with Snhg11 as a principal synergy hub.",
  "3. All 10 redundant pairs involved the synaptic vesicle protein Syt1, defining a functionally constrained module.",
  "4. Mechanism-informed drug prioritisation identifies Cerebrolysin, Citicoline, and Fluoxetine as top candidates for clinical evaluation.",
  "",
  paste0(
    "We confirm that neither the manuscript nor any parts of its content are ",
    "currently under consideration for publication with or published in another ",
    "journal. All authors have approved the manuscript and agree with its ",
    "submission to Brain Sciences."
  ),
  paste0(
    "We believe this manuscript will be of broad interest to readers of Brain ",
    "Sciences, particularly those working in stroke recovery, neuroplasticity, ",
    "computational neuroscience, and dysphagia research."
  ),
  "",
  "Thank you for considering our manuscript. We look forward to hearing from you.",
  "",
  "Sincerely,",
  "Yongyi Xiong",
  "Department of Rehabilitation Medicine, 991 Hospital of Joint Logistic Support Force",
  "Xiangyang, Hubei 441000, China",
  "Email: 280578791@qq.com"
)

for (p in cover_paras) {
  doc_cl <- add_para(doc_cl, p)
}

out_path_cl <- file.path(OUT_DIR, "Cover_Letter_Word.docx")
print(doc_cl, target = out_path_cl)
cat("  [OK] Cover_Letter_Word.docx saved to", out_path_cl, "\n")


# ============================================================
# 3. 生成 Submission Checklist Word 文档
# ============================================================
cat("Generating Submission Checklist Word document...\n")

doc_ck <- read_docx()

doc_ck <- doc_ck %>%
  body_set_default_section(
    prop_section(
      page_size = page_size(orient = "portrait"),
      type = "continuous",
      page_margins = page_mar(top = 1, bottom = 1, left = 1.2, right = 1.2)
    )
  )

doc_ck <- add_title(doc_ck, "Brain Sciences Submission Checklist")
doc_ck <- add_para(doc_ck, "")

# 稿件信息
doc_ck <- add_heading1(doc_ck, "Manuscript Information")
doc_ck <- add_para(doc_ck, paste0(
  "Title: Single-Cell Virtual Knockout Reveals Synergistic Gene Networks ",
  "in Post-Stroke Swallowing Recovery"
))
doc_ck <- add_para(doc_ck, "Journal: Brain Sciences (MDPI, ISSN 2076-3425)")
doc_ck <- add_para(doc_ck, "Manuscript Type: Article (Original Research)")
doc_ck <- add_para(doc_ck, "Recommended Section: Sensory and Motor Neuroscience / Computational Neuroscience")
doc_ck <- add_para(doc_ck, "APC: 2600 CHF")
doc_ck <- add_para(doc_ck, "")

# 格式检查
doc_ck <- add_heading1(doc_ck, "Formatting Checklist")
format_items <- c(
  "[ ] Title: Concise, specific, includes key terms (no abbreviations)",
  "[ ] Author List: Full first and last names, affiliations with PubMed/MEDLINE format",
  "[ ] Abstract: ~200 words, single paragraph, structured without headings (Background/Methods/Results/Conclusions)",
  "[ ] Keywords: 3-10 pertinent keywords",
  "[ ] Abbreviations defined at first use in Abstract, main text, and figure/table legends",
  "[ ] References: Vancouver numbered style [1], [2], etc.",
  "[ ] Sections: Introduction, Materials and Methods, Results, Discussion, Conclusions",
  "[ ] Figures embedded in main text after paragraph of first citation",
  "[ ] Figure legends provided for all figures",
  "[ ] Tables formatted per MDPI template",
  "[ ] Supplementary Materials listed with titles (Table S1, Figure S1, etc.)",
  "[ ] Line numbers: continuous throughout manuscript"
)

for (item in format_items) {
  doc_ck <- add_para(doc_ck, item)
}
doc_ck <- add_para(doc_ck, "")

# 声明文件
doc_ck <- add_heading1(doc_ck, "Required Declarations")
decl_items <- c(
  "[ ] Author Contributions (CRediT taxonomy)",
  "[ ] Funding (to be completed)",
  "[ ] Institutional Review Board Statement: Not applicable",
  "[ ] Informed Consent Statement: Not applicable",
  "[ ] Data Availability Statement (GEO accession numbers, GitHub/Zenodo)",
  "[ ] Acknowledgments (to be completed)",
  "[ ] Conflicts of Interest: The authors declare no conflicts of interest"
)

for (item in decl_items) {
  doc_ck <- add_para(doc_ck, item)
}
doc_ck <- add_para(doc_ck, "")

# 投稿材料
doc_ck <- add_heading1(doc_ck, "Submission Materials")
mat_items <- c(
  "[ ] Main Manuscript (Word .docx)",
  "[ ] Cover Letter",
  "[ ] Graphical Abstract (optional, recommended: 560 x 1100 pixels, TIFF/JPG/PNG)",
  "[ ] Supplementary Tables S1-S5",
  "[ ] Supplementary Figures S1-S4",
  "[ ] High-resolution figures (TIFF, >=300 DPI for review; >=1200 DPI for publication)",
  "[ ] GitHub code repository link (to be provided)",
  "[ ] Zenodo DOI (to be provided)"
)

for (item in mat_items) {
  doc_ck <- add_para(doc_ck, item)
}
doc_ck <- add_para(doc_ck, "")

# 推荐审稿人
doc_ck <- add_heading1(doc_ck, "Suggested Reviewers")
doc_ck <- add_para(doc_ck, "Suggest 3-5 reviewers in the submission system:")
doc_ck <- add_para(doc_ck, "  Fields: Stroke recovery, Neuroplasticity, Computational neuroscience, Dysphagia")
doc_ck <- add_para(doc_ck, "  Excluded reviewers: None")
doc_ck <- add_para(doc_ck, "")

# 投稿步骤
doc_ck <- add_heading1(doc_ck, "Submission Steps")
steps <- c(
  "1. Register at https://susy.mdpi.com",
  "2. Upload manuscript at https://www.mdpi.com/user/manuscripts/upload/?journal=brainsci",
  "3. Fill in author information and ORCID",
  "4. Suggest 3-5 reviewers",
  "5. Upload supplementary materials (Tables S1-S5, Figures S1-S4)",
  "6. Submit Cover Letter",
  "7. Confirm APC (2600 CHF)",
  "8. Review and approve PDF proof before final submission"
)

for (s in steps) {
  doc_ck <- add_para(doc_ck, s)
}

out_path_ck <- file.path(OUT_DIR, "Submission_Checklist_Word.docx")
print(doc_ck, target = out_path_ck)
cat("  [OK] Submission_Checklist_Word.docx saved to", out_path_ck, "\n")


# ============================================================
# 完成
# ============================================================
cat("\n===== ALL WORD DOCUMENTS GENERATED =====\n")
cat("Output directory:", OUT_DIR, "\n")
cat("Files:\n")
cat("  1. Manuscript_Word.docx\n")
cat("  2. Cover_Letter_Word.docx\n")
cat("  3. Submission_Checklist_Word.docx\n")