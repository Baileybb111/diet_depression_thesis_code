# =============================================================================
# 数据清洗脚本
# 项目: LHB-Diet-BMI-Brain-2025
# 创建日期: 2025-11-30
# 修复日期: 2026-04-03（修复分类变量兜底 NA、数据源统一、类型转换逻辑）
# =============================================================================

rm(list = ls())
gc()

library(tidyverse)
library(here)
library(janitor)
library(mice)

set.seed(123)

cat("=== 开始数据清洗流程 ===\n\n")

# =============================================================================
# 第一阶段: 数据加载
# =============================================================================

# 读取原始 RDS
data_raw <- readRDS("/Users/apple/Desktop/lhb_dietary_depression/01_data/processed/data_raw.rds")

# 读取已加好 f.54.0.0 的 CSV，对齐 ID 后写入
data_csv <- read.csv(
  "/Users/apple/Desktop/lhb_dietary_depression/01_data/raw/data_dietary_2.csv",
  stringsAsFactors = FALSE
)
data_raw$f.54.0.0 <- data_csv$f.54.0.0[match(data_raw$id, data_csv$ID)]
rm(data_csv)

# 永久写回
saveRDS(data_raw, "/Users/apple/Desktop/lhb_dietary_depression/01_data/processed/data_raw.rds")
cat("✅ f.54.0.0 已写入 data_raw.rds\n\n")

# 检查加载后类型
cat("=== 数据加载后的类型检查 ===\n")
print(sapply(data_raw, class))

n_original <- nrow(data_raw)

# =============================================================================
# 第二阶段: 定义变量组
# =============================================================================

demographic_vars <- c("id", "xing_bie", "nian_ling")

anthropometric_vars <- c("bmi", "yao_wei", "tun_wei", "shen_gao", "ti_zhong")

diet_vars <- c(
  "sheng_shu_cai",
  "xin_xian_shui_guo",
  "gan_guo",
  "mian_bao",
  "gu_wu",
  "cha",
  "shui",
  "you_xing_yu_lei",
  "fei_you_xing_yu_lei",
  "jia_gong_rou_lei",
  "jia_qin",
  "niu_rou",
  "yang_rou",
  "zhu_rou"
)

covariate_vars <- c(
  "yin_shi_bian_hua",
  "yan",
  "x20116chou_yan",
  "x738shou_ru",
  "x6138jiao_yu",
  "x1160shui_mian"
)

brain_idp_vars <- grep("^f_25", colnames(data_raw), value = TRUE)
cat("识别到", length(brain_idp_vars), "个脑IDP变量\n\n")

# =============================================================================
# 第三阶段: 删除第四列起全为 NA 的行
# =============================================================================

data_cleaned <- data_raw %>%
  filter(!apply(.[, 4:(ncol(.) - 1)], 1, function(x) all(is.na(x))))

n_after_na_rm <- nrow(data_cleaned)
cat("删除全NA行后剩余样本量:", n_after_na_rm, "\n\n")

# =============================================================================
# 第四阶段: 核心变量缺失过滤
# =============================================================================

# ── 修复：后续所有步骤均在 data_cleaned 基础上进行，不再回退到 data_raw ──
data_step1 <- data_cleaned %>%
  filter(!is.na(bmi), !is.na(nian_ling), !is.na(xing_bie))

n_after_step1 <- nrow(data_step1)
cat("排除BMI/年龄/性别缺失:", n_after_na_rm - n_after_step1, "个样本\n")

data_step2 <- data_step1 %>%
  filter(rowSums(!is.na(across(all_of(diet_vars)))) >= 5)

n_after_step2 <- nrow(data_step2)
cat("排除饮食数据不足:", n_after_step1 - n_after_step2, "个样本\n\n")

# =============================================================================
# 第五阶段: 异常值处理
# =============================================================================

data_step3 <- data_step2 %>%
  mutate(across(
    .cols = where(is.numeric),
    .fns  = ~ ifelse(. < 0, NA, .)   # 负值 → NA
  )) %>%
  filter(
    bmi >= 12, bmi <= 60,
    nian_ling >= 40, nian_ling <= 80,
    is.na(shen_gao) | (shen_gao >= 140 & shen_gao <= 210),
    is.na(ti_zhong) | (ti_zhong >= 40  & ti_zhong <= 200)
  )

n_after_step3 <- nrow(data_step3)
cat("排除异常值:", n_after_step2 - n_after_step3, "个样本\n\n")

# =============================================================================
# 第六阶段: 数据类型转换
# =============================================================================

# 性别因子（必须在此步骤建立，后续分类变量依赖它）
data_step3 <- data_step3 %>%
  mutate(
    id            = as.character(id),
    xing_bie      = factor(xing_bie,      levels = c(0, 1), labels = c("Female", "Male")),
    x20116chou_yan = factor(x20116chou_yan, levels = c(0, 1), labels = c("No",     "Yes"))
  )

cat("=== 类型转换后检查 ===\n")
print(sapply(data_step3, class))

# =============================================================================
# 第七阶段: 缺失值插补
# =============================================================================

data_imputed <- mice(data_step3, method = "mean", m = 1, maxit = 1, seed = 500)
data_step4   <- complete(data_imputed, 1)

# 插补后对字符列（原本是因子但被 mice 转为字符的）还原
data_step4 <- data_step4 %>%
  mutate(
    xing_bie       = factor(xing_bie,       levels = c("Female", "Male")),
    x20116chou_yan = factor(x20116chou_yan, levels = c("No", "Yes"))
  )

cat("=== 插补后类型检查 ===\n")
print(sapply(data_step4, class))

# =============================================================================
# 第八阶段: 标准化
# =============================================================================

zscore_scale <- function(x) {
  x   <- as.numeric(x)
  if (all(is.na(x))) return(x)
  sdx <- sd(x, na.rm = TRUE)
  if (sdx == 0) return(rep(0, length(x)))
  (x - mean(x, na.rm = TRUE)) / sdx
}

data_step5 <- data_step4 %>%
  mutate(
    yao_tun_bi = yao_wei / tun_wei,
    across(all_of(diet_vars), ~ as.numeric(.),  .names = "{.col}_numeric"),
    across(all_of(diet_vars), zscore_scale,      .names = "{.col}_scaled")
  )

cat("=== 标准化后类型检查 ===\n")
print(sapply(data_step5, class))

# =============================================================================
# 第九阶段: 衍生变量
# ── 修复：所有分类变量兜底改为 NA_character_，避免因腰围/腰臀比/腰高比缺失
#          而把所有人归入同一类别，导致后续分组分析只有 1 个水平 ──
# =============================================================================

healthy_foods   <- paste0(c("sheng_shu_cai","xin_xian_shui_guo","gan_guo",
                             "gu_wu","you_xing_yu_lei","fei_you_xing_yu_lei"), "_scaled")
unhealthy_foods <- paste0(c("jia_gong_rou_lei","mian_bao","niu_rou","yang_rou","zhu_rou"), "_scaled")

data_clean <- data_step5 %>%
  mutate(

    # 饮食得分
    healthy_diet_score   = rowMeans(across(all_of(healthy_foods)),   na.rm = TRUE),
    unhealthy_diet_score = rowMeans(across(all_of(unhealthy_foods)), na.rm = TRUE),

    # BMI 分类
    bmi_category = cut(
      bmi,
      breaks         = c(0, 18.5, 25, 30, Inf),
      labels         = c("Underweight", "Normal", "Overweight", "Obese"),
      right          = FALSE,
      include.lowest = TRUE
    ),

    # 腰围分类（分性别）
    # ── 修复：TRUE ~ NA_character_ 而非 "Normal"，保留真实缺失 ──
    yao_wei_category = case_when(
      xing_bie == "Female" & !is.na(yao_wei) & yao_wei <  88  ~ "Normal",
      xing_bie == "Female" & !is.na(yao_wei) & yao_wei >= 88  ~ "Abdominal Obesity",
      xing_bie == "Male"   & !is.na(yao_wei) & yao_wei <  102 ~ "Normal",
      xing_bie == "Male"   & !is.na(yao_wei) & yao_wei >= 102 ~ "Abdominal Obesity",
      TRUE ~ NA_character_
    ),

    # 腰臀比 & 分类
    yao_tun_bi = yao_wei / tun_wei,

    # ── 修复：TRUE ~ NA_character_ ──
    yao_tun_bi_category = case_when(
      xing_bie == "Female" & !is.na(yao_tun_bi) & yao_tun_bi <  0.85 ~ "Normal",
      xing_bie == "Female" & !is.na(yao_tun_bi) & yao_tun_bi >= 0.85 ~ "Central Obesity",
      xing_bie == "Male"   & !is.na(yao_tun_bi) & yao_tun_bi <  0.90 ~ "Normal",
      xing_bie == "Male"   & !is.na(yao_tun_bi) & yao_tun_bi >= 0.90 ~ "Central Obesity",
      TRUE ~ NA_character_
    ),

    # 腰高比（WHtR）& 分类
    yao_gao_bi = yao_wei / shen_gao,

    # ── 修复：TRUE ~ NA_character_ ──
    yao_gao_bi_category = case_when(
      !is.na(yao_gao_bi) & yao_gao_bi <  0.5 ~ "Normal",
      !is.na(yao_gao_bi) & yao_gao_bi >= 0.5 ~ "Increased WHtR",
      TRUE ~ NA_character_
    ),

    # 肥胖标志
    obese            = as.integer(bmi >= 30),
    overweight_obese = as.integer(bmi >= 25),

    # 年龄分组
    nian_ling_group = cut(
      nian_ling,
      breaks         = c(0, 50, 60, 70, Inf),
      labels         = c("40-49", "50-59", "60-69", "70+"),
      right          = FALSE,
      include.lowest = TRUE
    ),

    # 数据完整性
    diet_data_completeness  = rowSums(!is.na(across(all_of(diet_vars)))) / length(diet_vars) * 100,
    brain_data_completeness = if (length(brain_idp_vars) > 0) {
      rowSums(!is.na(across(all_of(brain_idp_vars)))) / length(brain_idp_vars) * 100
    } else {
      NA_real_
    }
  )

cat("✓ 衍生变量创建完成\n\n")

# 诊断：输出各分类变量的水平分布，确认两组都有样本
for (cv in c("bmi_category","yao_wei_category","yao_tun_bi_category","yao_gao_bi_category")) {
  cat("【诊断】", cv, "分布：\n")
  print(table(data_clean[[cv]], useNA = "ifany"))
  cat("\n")
}

# =============================================================================
# 第十阶段: 保存数据
# =============================================================================

saveRDS(data_clean, here("01_data", "processed", "data_clean.rds"))
write_csv(data_clean, here("01_data", "processed", "data_clean.csv"))

# 样本流程表
sample_flowchart <- tibble(
  step = c(
    "原始数据",
    "删除第四列后全NA的行",
    "排除BMI/年龄/性别缺失",
    "排除饮食数据不足",
    "排除异常值",
    "最终数据（插补+标准化后）"
  ),
  n_samples = c(
    n_original,
    n_after_na_rm,
    n_after_step1,
    n_after_step2,
    n_after_step3,
    nrow(data_clean)
  ),
  n_excluded = c(
    0,
    n_original    - n_after_na_rm,
    n_after_na_rm - n_after_step1,
    n_after_step1 - n_after_step2,
    n_after_step2 - n_after_step3,
    0
  )
)

write_csv(
  sample_flowchart,
  here("03_results", "tables", "sample_selection_flowchart.csv")
)

# 变量列表
variable_lists <- list(
  demographic  = demographic_vars,
  anthropometric = anthropometric_vars,
  diet         = diet_vars,
  diet_scaled  = paste0(diet_vars, "_scaled"),
  covariates   = covariate_vars,
  brain_idp    = brain_idp_vars,
  derived      = c(
    "healthy_diet_score", "unhealthy_diet_score",
    "bmi_category", "obese", "overweight_obese", "nian_ling_group"
  )
)

saveRDS(variable_lists, here("03_results", "tables", "variable_lists.rds"))

cat("=== 数据清洗完成! ===\n")
cat("保留率:", sprintf("%.1f%%", nrow(data_clean) / n_original * 100), "\n")
cat("最终:", nrow(data_clean), "行 x", ncol(data_clean), "列\n\n")

rm(list = setdiff(ls(), "data_clean"))
gc()
