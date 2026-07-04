# =============================================================================
# 包安装脚本
# 项目: LHB-Diet-BMI-Brain-2025
# 创建日期: 2025-11-30
# =============================================================================

cat("=== 开始安装和加载R包 ===\n\n")

# 定义需要的包
packages <- c(
  # 数据处理
  "tidyverse",
  "here",
  "janitor",
  "readxl",
  "writexl",
  "data.table",
  "dplyr",

  # 统计分析
  "broom",
  "car",
  "gtsummary",
  "quantreg",
  "lmtest",

  # 中介分析
  "mediation",
  "lavaan",
  "semPlot",

  # 机器学习
  "caret",
  "randomForest",
  "glmnet",
  "xgboost",
  "cluster",
  "factoextra",

  # 可视化
  "ggplot2",
  "patchwork",
  "ggpubr",
  "corrplot",
  "pheatmap",

  # 其他
  "psych",
  "Hmisc",
  "pROC"
  
)

# 检查未安装的包
new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]

# 安装未安装的包
if (length(new_packages) > 0) {
  cat("正在安装", length(new_packages), "个新包...\n")
  install.packages(new_packages, dependencies = TRUE)
  cat("✓ 包安装完成\n\n")
} else {
  cat("✓ 所有包都已安装\n\n")
}

# 加载包
cat("正在加载包...\n")
invisible(lapply(packages, library, character.only = TRUE))
cat("✓ 所有包加载完成\n\n")

# 显示会话信息
cat("=== R会话信息 ===\n")
sessionInfo()
