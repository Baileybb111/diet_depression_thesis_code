# =============================================================================
# 数据加载脚本
# 项目: LHB-Diet-BMI-Brain-2025
# 创建日期: 2025-11-30
# =============================================================================

# 清理环境
rm(list = ls())
gc()

# 加载包
library(tidyverse)
library(here)
library(readxl)
library(janitor)

cat("=== 开始数据加载流程 ===\n")
cat("时间:", as.character(Sys.time()), "\n\n")

# 定义数据路径
data_path <- here("01_data", "raw", "data_dietary_2.csv")

# 检查文件是否存在
if (!file.exists(data_path)) {
  stop("错误: 找不到数据文件 ", data_path)
}

cat("【数据加载】\n")
cat("----------------------------------------\n")
cat("文件路径:", data_path, "\n")

# 读取数据
data_raw <- read_csv(data_path)

cat("✓ 数据加载成功\n\n")

# 数据维度检查
cat("【数据维度】\n")
cat("----------------------------------------\n")
cat("样本数:", nrow(data_raw), "\n")
cat("变量数:", ncol(data_raw), "\n\n")

# 标准化列名
cat("【列名标准化】\n")
cat("----------------------------------------\n")
data_raw <- clean_names(data_raw)
cat("✓ 列名已标准化为snake_case格式\n\n")

# ID唯一性检查
cat("【ID唯一性检查】\n")
cat("----------------------------------------\n")
if ("id" %in% colnames(data_raw)) {
  n_unique_ids <- length(unique(data_raw$id))
  cat("唯一ID数:", n_unique_ids, "\n")
  if (n_unique_ids != nrow(data_raw)) {
    warning("警告: ID不唯一!")
  } else {
    cat("✓ ID唯一性检查通过\n")
  }
} else {
  warning("警告: 未找到ID列")
}

cat("\n")

# 保存原始数据
cat("【保存数据】\n")
cat("----------------------------------------\n")
output_path <- here("01_data", "processed", "data_raw.rds")
dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(data_raw, output_path)
cat("✓ 数据已保存:", output_path, "\n\n")

# 生成加载报告
loading_report <- list(
  load_time = Sys.time(),
  source_file = data_path,
  n_rows = nrow(data_raw),
  n_cols = ncol(data_raw),
  column_names = colnames(data_raw)
)

report_path <- here("03_results", "tables", "data_loading_report.rds")
dir.create(dirname(report_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(loading_report, report_path)

cat("=== 数据加载完成! ===\n")
cat("下一步: 运行 02_data_cleaning.R 进行数据清洗\n")
