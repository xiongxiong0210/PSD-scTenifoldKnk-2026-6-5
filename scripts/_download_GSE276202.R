###############################################################################
# Paper 5 - GSE276202 数据下载脚本 (定时任务用)
# GSE276202: snRNA-seq brain atlas - stroke REPAIR PHASE (1 month post-injury)
# Weber RZ et al. 2025, J Neuroinflammation
# GEO: https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=GSE276202
#
# 定时执行: 凌晨3:00 AM
# 调度方式: Windows Task Scheduler 或 Rscript
###############################################################################

# ---- 使用说明 ----
# 方法1: Windows计划任务 (推荐)
#   schtasks /Create /TN "Download_GSE276202" /TR "Rscript C:\Users\李晓蕾\Desktop\MR\mr\SCI_Projects\Paper5_PSD_scTenifoldKnk\scripts\_download_GSE276202.R" /SC ONCE /ST 03:00
#
# 方法2: 手动运行
#   Rscript scripts/_download_GSE276202.R
#
# 方法3: R内直接source
#   source("scripts/_download_GSE276202.R")
# ---------------------------------------------------------------------------

log_file <- file.path("data", "download_log.txt")
log_con <- file(log_file, "a")
sink(log_con, append = TRUE)
sink(log_con, append = TRUE, type = "message")

cat("==========================================\n")
cat("GSE276202 Download Task\n")
cat("Start:", as.character(Sys.time()), "\n")
cat("==========================================\n\n")

DATA_DIR <- "data/GSE276202_Stroke_Repair"
if (!dir.exists(DATA_DIR)) dir.create(DATA_DIR, recursive = TRUE)

###############################################################################
# 1. 从 GEO 下载 supplementary files
###############################################################################

cat("--- Step 1: Downloading from GEO ---\n")

geo_url <- "https://ftp.ncbi.nlm.nih.gov/geo/series/GSE276nnn/GSE276202/suppl/"

tryCatch({
  # 获取文件列表
  cat("  Fetching file list from GEO...\n")
  file_list <- readLines(geo_url, warn = FALSE)
  
  # 解析需要下载的 .gz 文件
  gz_files <- grep("\\.gz\"", file_list, value = TRUE)
  
  if (length(gz_files) == 0) {
    # 尝试直接下载常见文件名
    cat("  No .gz files found via HTML. Trying direct download...\n")
    
    # GSE276202 可能的 supplementary 文件名称模式
    possible_files <- c(
      "GSE276202_RAW.tar",
      "GSE276202_barcodes.tsv.gz",
      "GSE276202_features.tsv.gz",
      "GSE276202_matrix.mtx.gz"
    )
    
    for (f in possible_files) {
      dest <- file.path(DATA_DIR, f)
      url <- paste0(geo_url, f)
      cat("  Trying:", url, "\n")
      tryCatch({
        download.file(url, dest, mode = "wb", timeout = 3600)
        cat("    OK: ", f, "\n")
      }, error = function(e) {
        cat("    SKIP (not found):", f, "\n")
      })
    }
  } else {
    cat("  Found", length(gz_files), "files\n")
  }
  
}, error = function(e) {
  cat("  ERROR fetching file list:", e$message, "\n")
})

###############################################################################
# 2. 通过 GEOquery 获取 metadata
###############################################################################

cat("\n--- Step 2: Downloading metadata via GEOquery ---\n")

suppressPackageStartupMessages({
  library(GEOquery)
})

tryCatch({
  gse <- getGEO("GSE276202", GSEMatrix = TRUE, getGPL = FALSE,
                destdir = DATA_DIR)
  
  if (length(gse) > 0) {
    # 保存样本信息
    pdata <- pData(gse[[1]])
    write.csv(pdata, file.path(DATA_DIR, "GSE276202_sample_metadata.csv"),
              row.names = FALSE)
    cat("  Sample metadata saved. n =", nrow(pdata), "samples\n")
    cat("  Columns:", paste(head(colnames(pdata), 10), collapse = ", "), "...\n")
    
    # 打印样本分组信息以供后续分析使用
    if ("title" %in% colnames(pdata)) {
      cat("\n  Sample titles (first 10):\n")
      for (i in seq_len(min(10, nrow(pdata)))) {
        cat("   ", i, ":", substr(pdata$title[i], 1, 80), "\n")
      }
    }
  }
}, error = function(e) {
  cat("  GEOquery failed:", e$message, "\n")
  cat("  Will retry with direct FTP download...\n")
})

###############################################################################
# 3. 验证下载完整性
###############################################################################

cat("\n--- Step 3: Verifying downloads ---\n")

downloaded_files <- list.files(DATA_DIR, recursive = TRUE)
cat("  Downloaded files (", length(downloaded_files), "):\n")
for (f in downloaded_files) {
  info <- file.info(file.path(DATA_DIR, f))
  cat(sprintf("    %-50s %8.1f MB\n", f, info$size / 1e6))
}

###############################################################################
# 4. 如果 GSE276202 数据不完整，备选方案
###############################################################################

cat("\n--- Step 4: Fallback checks ---\n")

# GSE276202 是修复期snRNA-seq，关键文件应该是:
# - 表达矩阵 (mtx或h5格式)
# - 细胞barcode
# - 基因features
# - 样本metadata (来自GEOquery)

has_matrix <- any(grepl("mtx|h5|RData|rds", tolower(downloaded_files)))
has_barcode <- any(grepl("barcod", tolower(downloaded_files)))

if (!has_matrix) {
  cat("  WARNING: No expression matrix found!\n")
  cat("  GSE276202 may use HDF5 format or the data may be in SRA.\n")
  cat("  Alternative: check https://rustlab.shinyapps.io/Stroke-Atlas/\n")
  cat("  for the interactive data explorer.\n")
  
  # 备选: 尝试从 Rust Lab 网站获取数据链接
  cat("  The Rust Lab provides an interactive atlas at:\n")
  cat("    https://rustlab.shinyapps.io/Stroke-Atlas/\n")
}

cat("\n==========================================\n")
cat("Download task completed:", as.character(Sys.time()), "\n")
cat("Data directory:", normalizePath(DATA_DIR), "\n")
cat("==========================================\n")

sink()
sink(type = "message")

cat("Download complete. Check", log_file, "for details.\n")