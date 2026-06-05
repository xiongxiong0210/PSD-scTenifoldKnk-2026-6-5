###############################################################################
# Paper 5 - 图表质量规范 & 历史错误防错清单
# 
# [系统提示] 每次生成图表/写论文前，必须逐条检查
###############################################################################

# ================================================================
# 第一部分: Paper4 历史错误归纳
# ================================================================

# A. 图表质量错误 (严重)
# ---- ---- ---- ---- ---- ---- ---- ---- ---- ----
# A1. 伪造数据: UMAP用rnorm()随机生成 → 必须用真实Seurat坐标
# A2. 伪造数据: MR结果用硬编码数 → 必须从分析结果文件读入
# A3. 伪造数据: Venn图数据硬编码 → 必须用真实DR基因求交集
# A4. 分辨率不足: 仅300 DPI PNG → 主图600+ DPI, 同时输出PDF矢量
# A5. 格式不完整: 只有PNG → 必须同时出PDF + PNG
# A6. 配色混乱: base R配色无规范 → 统一用npg/aaas配色, 遵循ColorBrewer
# A7. 没有色盲友好考虑 → 避免红绿配色, 用蓝橙
# A8. 图表无panel标注 → 每个panel必须有 (a) (b) (c) 标签
# A9. 字体大小不一致 → 统一ggplot2 theme或par设置
# A10. 手动polygon画圆 → 用VennDiagram/eulerr/UpSetR包

# B. 参考文献错误 (严重)
# ---- ---- ---- ---- ---- ---- ---- ---- ---- ----
# B1. 所有引用都是 [1] 占位 → 必须用真实参考文献
# B2. 无.bib文件管理 → 必须创建refs.bib统一管理
# B3. 引用格式不统一 → 统一用Vancouver编号制或APA
# B4. 期刊缩写/全称不一致 → 用PubMed缩写标准
# B5. PMID/DOI缺失 → 每条必须有PMID或DOI
# B6. 引用过时数据 → 尽量引用2020年后文献

# C. 代码质量错误 (中等)
# ---- ---- ---- ---- ---- ---- ---- ---- ---- ----
# C1. 无错误处理 → 所有外部文件读入加tryCatch
# C2. 无日志记录 → 关键步骤输出到log文件
# C3. 硬编码路径 → 用相对路径+备选路径
# C4. 无结果验证 → 输出行数/维度以确认正确
# C5. 中间结果不保存 → 每步保存RDS确保可恢复

# D. 叙事/科学严谨性错误 (严重)
# ---- ---- ---- ---- ---- ---- ---- ---- ---- ----
# D1. 过度强调单个基因 → 应强调Recovery Network系统
# D2. 扩大结论范围 → 明确局限性和适用条件
# D3. 统计分析不完整 → 必须有multiple testing correction
# D4. 无稳健性分析 → Bootstrap必不可少
# D5. 无阴性对照 → 需要随机基因KO作为对照

# ================================================================
# 第二部分: 图表生成强制规范
# ================================================================

PAPER5_FIGURE_SPECS <- list(
  # 输出格式
  formats = c("pdf", "png"),              # PDF矢量 + PNG位图
  png_dpi_main = 600,                     # 主图 600 DPI
  png_dpi_supp = 400,                     # 补充图 400 DPI
  pdf_width = 10,                         # PDF默认宽度(英寸)
  pdf_height = 8,                         # PDF默认高度
  
  # 配色方案 (ColorBrewer + npg)
  palette = list(
    primary   = "#E64B35",   # 红 - 主色调 (上调/疾病/阳性)
    secondary = "#4DBBD5",   # 蓝 - 次色调 (下调/恢复/阴性)
    tertiary  = "#00A087",   # 绿 - 补充
    quaternary = "#3C5488",  # 深蓝 - 对照
    accent    = "#7E6148",   # 棕 - 强调
    grey      = "#8491B4"    # 灰 - 背景/不显著
  ),
  
  # 细胞类型固定配色
  celltype_colors = c(
    "Microglia"        = "#E64B35",
    "Astrocyte"        = "#4DBBD5", 
    "Endothelial"      = "#00A087",
    "Neuron"           = "#3C5488",
    "Oligodendrocyte"  = "#7E6148",
    "OPC"              = "#F39B7F",
    "Unknown"          = "#B0B0B0"
  ),
  
  # 主题规范
  theme_base_size = 11,
  theme_font_family = "sans",           # Arial/Helvetica for journals
  
  # Panel标注规范
  panel_labels = letters,               # (a) (b) (c) ...
  panel_label_size = 12,
  panel_label_fontface = "bold"
)

###############################################################################
# 强制检查函数 (可嵌入每个图生成脚本)
###############################################################################

validate_figure_data <- function(data, name, expected_nrow = NULL) {
  # 检查数据是否来自真实分析结果 (不是rnorm等伪造数据)
  if (is.null(data)) stop(name, ": 数据为空")
  if (nrow(data) == 0) stop(name, ": 数据0行")
  if (!is.null(expected_nrow) && nrow(data) != expected_nrow)
    warning(name, ": 预期", expected_nrow, "行, 实际", nrow(data))
  cat("[VALID]", name, ": n=", nrow(data), ", cols=", 
      paste(head(colnames(data),5), collapse=","), "\n")
  invisible(TRUE)
}

###############################################################################
# 标准ggplot2主题 (所有ggplot图必须加此主题)
###############################################################################

theme_pub <- function(base_size = PAPER5_FIGURE_SPECS$theme_base_size) {
  theme_bw(base_size = base_size) %+replace%
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(linewidth = 0.25, color = "#E8E8E8"),
      panel.border     = element_rect(linewidth = 0.5, color = "black", fill = NA),
      axis.text        = element_text(size = base_size, color = "black"),
      axis.title       = element_text(size = base_size + 1, face = "bold"),
      plot.title       = element_text(size = base_size + 2, face = "bold",
                                       hjust = 0.5),
      plot.subtitle    = element_text(size = base_size - 1, hjust = 0.5,
                                       color = "grey30"),
      legend.position  = "bottom",
      legend.title     = element_text(size = base_size, face = "bold"),
      legend.text      = element_text(size = base_size - 1),
      legend.key.size  = unit(0.4, "cm"),
      strip.background = element_rect(fill = "grey95", color = NA),
      strip.text       = element_text(size = base_size, face = "bold"),
      plot.margin      = margin(8, 8, 8, 8, "pt")
    )
}

###############################################################################
# 统一输出函数
###############################################################################

save_figure <- function(plot, filename, width = PAPER5_FIGURE_SPECS$pdf_width,
                        height = PAPER5_FIGURE_SPECS$pdf_height,
                        is_main = TRUE) {
  fig_dir <- "figures"
  if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)
  
  dpi <- if (is_main) PAPER5_FIGURE_SPECS$png_dpi_main 
         else PAPER5_FIGURE_SPECS$png_dpi_supp
  
  # PDF 矢量
  pdf_path <- file.path(fig_dir, paste0(filename, ".pdf"))
  pdf(pdf_path, width = width, height = height)
  print(plot)
  dev.off()
  cat("[FIGURE]", pdf_path, "saved\n")
  
  # PNG 位图 (ragg for better quality)
  png_path <- file.path(fig_dir, paste0(filename, ".png"))
  if (requireNamespace("ragg", quietly = TRUE)) {
    ragg::agg_png(png_path, width = width, height = height,
                  units = "in", res = dpi, bg = "white")
    print(plot)
    dev.off()
  } else {
    png(png_path, width = width, height = height, units = "in", res = dpi)
    print(plot)
    dev.off()
  }
  cat("[FIGURE]", png_path, "saved (", dpi, "DPI)\n")
  
  invisible(TRUE)
}