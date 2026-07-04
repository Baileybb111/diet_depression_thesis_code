# =============================================================================
# 描述性统计分析（全自动 4 指标版：BMI / 腰围 / 腰臀比 / 腰高比）
# 项目: LHB-Diet-BMI-Brain-2025
# 创建日期: 2025-11-30
# 修复日期: 2026-04-03（修复 aov 废弃警告 + 分组水平不足报错）
# =============================================================================

rm(list = ls())
gc()

library(tidyverse)
library(here)
library(gtsummary)
library(psych)
library(corrplot)
library(dplyr)

set.seed(123)

# =============================================================================
# 加载数据和变量列表
# =============================================================================
data_clean <- readRDS(here("01_data", "processed", "data_clean.rds"))
variable_lists <- readRDS(here("03_results", "tables", "variable_lists.rds"))

dim(data_clean)
colnames(data_clean)

# =============================================================================
# 自动循环 4 个指标
# =============================================================================
outcome_pairs <- list(
  c("bmi",        "bmi_category"),
  c("yao_wei",    "yao_wei_category"),
  c("yao_gao_bi", "yao_gao_bi_category"),
  c("yao_tun_bi", "yao_tun_bi_category")
)

for (pair in outcome_pairs) {

  CONT_VAR <- pair[1]
  CAT_VAR  <- pair[2]

  cat("\n\n===========================================================\n")
  cat(" 正在分析：", CONT_VAR, "（分组：", CAT_VAR, "）\n")
  cat("===========================================================\n\n")

  # ===================== 诊断分组变量 =====================
  # 若分组变量不足 2 个水平，先诊断输出，方便定位数据问题
  n_levels <- data_clean %>%
    pull(all_of(CAT_VAR)) %>%
    na.omit() %>%
    unique() %>%
    length()

  cat("【诊断】", CAT_VAR, "实际水平数：", n_levels, "\n")
  cat("【诊断】各水平频次：\n")
  print(data_clean %>% count(.data[[CAT_VAR]]))
  cat("\n")

  # ===================== Table 1 =====================
  table1_vars <- c(
    "nian_ling",
    "healthy_diet_score",
    "unhealthy_diet_score",
    variable_lists$covariates
  ) %>% intersect(colnames(data_clean))

  # 整体 Table 1（不分组，始终可以生成）
  table1_overall <- data_clean %>%
    select(all_of(table1_vars)) %>%
    tbl_summary(
      statistic = list(
        all_continuous()  ~ "{mean} ({sd})",
        all_categorical() ~ "{n} ({p}%)"
      ),
      digits = all_continuous() ~ 2
    ) %>%
    add_n() %>%
    bold_labels()

  write_csv(
    as_tibble(table1_overall),
    here("03_results", "tables", paste0("table1_overall_", CONT_VAR, ".csv"))
  )
  cat("✓ Table 1 整体版已保存\n\n")

  # 分组 Table 1（仅当分组变量有 ≥2 个水平时生成）
  if (n_levels >= 2) {

    # 检查哪些分类协变量在该分组下仍有 ≥2 个水平，不满足的用 fisher.test 兜底
    safe_test_list <- lapply(table1_vars, function(v) {
      col <- data_clean[[v]]
      if (is.factor(col) || is.character(col)) {
        # 检查跨各组的水平数
        lvls <- data_clean %>%
          group_by(.data[[CAT_VAR]]) %>%
          summarise(u = n_distinct(.data[[v]], na.rm = TRUE), .groups = "drop") %>%
          pull(u)
        if (any(lvls < 2)) "fisher.test" else "chisq.test"
      } else {
        "oneway.test"
      }
    })
    names(safe_test_list) <- table1_vars

    table1_by_group <- data_clean %>%
      select(all_of(table1_vars), all_of(CAT_VAR)) %>%
      tbl_summary(
        by = all_of(CAT_VAR),
        statistic = list(
          all_continuous()  ~ "{mean} ({sd})",
          all_categorical() ~ "{n} ({p}%)"
        ),
        digits = all_continuous() ~ 2
      ) %>%
      add_n() %>%
      add_p(
        test = safe_test_list,
        test.args = list(
          oneway.test = list(var.equal = TRUE),           # 替换废弃的 aov
          chisq.test  = list(simulate.p.value = TRUE, B = 10000),
          fisher.test = list(simulate.p.value = TRUE, B = 10000)
        )
      ) %>%
      bold_labels() %>%
      bold_p(t = 0.05)

    write_csv(
      as_tibble(table1_by_group),
      here("03_results", "tables", paste0("table1_by_", CAT_VAR, ".csv"))
    )
    cat("✓ Table 1 分组版已保存\n\n")

  } else {
    cat("⚠️  ", CAT_VAR, " 只有 ", n_levels,
        " 个水平，跳过分组 Table 1。\n",
        "   请检查数据清洗脚本中该分类变量的生成逻辑。\n\n", sep = "")
  }

  # ===================== 连续变量描述统计 =====================
  continuous_vars <- c(
    "nian_ling", CONT_VAR, variable_lists$anthropometric,
    "healthy_diet_score", "unhealthy_diet_score", variable_lists$diet
  ) %>% intersect(colnames(data_clean))

  desc_stats <- psych::describe(data_clean[, continuous_vars]) %>%
    as.data.frame() %>%
    rownames_to_column("variable") %>%
    select(any_of(c("variable", "n", "mean", "sd", "median", "min", "max", "skew", "kurtosis")))

  write_csv(
    desc_stats,
    here("03_results", "tables", paste0("descriptive_statistics_", CONT_VAR, ".csv"))
  )
  cat("✓ 描述统计已保存\n\n")

  # ===================== 结局分布 =====================
  outcome_summary <- data_clean %>%
    summarise(
      n      = n(),
      mean   = mean(.data[[CONT_VAR]],                    na.rm = TRUE),
      sd     = sd(.data[[CONT_VAR]],                      na.rm = TRUE),
      median = median(.data[[CONT_VAR]],                  na.rm = TRUE),
      q25    = quantile(.data[[CONT_VAR]], 0.25,          na.rm = TRUE),
      q75    = quantile(.data[[CONT_VAR]], 0.75,          na.rm = TRUE),
      min    = min(.data[[CONT_VAR]],                     na.rm = TRUE),
      max    = max(.data[[CONT_VAR]],                     na.rm = TRUE)
    )
  print(outcome_summary)

  category_freq <- data_clean %>%
    count(.data[[CAT_VAR]]) %>%
    mutate(
      percent            = n / sum(n) * 100,
      cumulative_percent = cumsum(percent)
    )
  write_csv(
    category_freq,
    here("03_results", "tables", paste0(CAT_VAR, "_frequency.csv"))
  )
  cat("✓ 结局分布统计已保存\n\n")

  # ===================== 饮食相关矩阵 =====================
  diet_data <- data_clean %>%
    select(all_of(variable_lists$diet)) %>%
    select(where(is.numeric))

  cor_matrix <- cor(diet_data, use = "pairwise", method = "spearman")
  cor_df <- as.data.frame(cor_matrix) %>% rownames_to_column("variable")
  write_csv(
    cor_df,
    here("03_results", "tables", "diet_correlation_matrix.csv")
  )
  cat("✓ 饮食相关矩阵已保存\n\n")

  diet_outcome_cor <- tibble(
    diet_variable = colnames(diet_data),
    correlation   = map_dbl(
      diet_variable,
      ~ cor(data_clean[[CONT_VAR]], diet_data[[.x]], use = "pairwise", method = "spearman")
    )
  ) %>%
    arrange(desc(abs(correlation)))

  write_csv(
    diet_outcome_cor,
    here("03_results", "tables", paste0("diet_", CONT_VAR, "_correlations.csv"))
  )
  cat("✓ 饮食-", CONT_VAR, " 相关已保存\n\n")

  # ===================== 饮食得分相关 =====================
  score_outcome <- data_clean %>%
    select(all_of(CONT_VAR), healthy_diet_score, unhealthy_diet_score) %>%
    pivot_longer(cols = -all_of(CONT_VAR), names_to = "score_type", values_to = "score") %>%
    group_by(score_type) %>%
    summarise(
      correlation = cor(.data[[CONT_VAR]], score, use = "pairwise", method = "spearman"),
      n           = sum(!is.na(.data[[CONT_VAR]]) & !is.na(score)),
      .groups     = "drop"
    )
  write_csv(
    score_outcome,
    here("03_results", "tables", paste0("diet_scores_", CONT_VAR, ".csv"))
  )
  cat("✓ 饮食得分相关已保存\n\n")

  # ===================== 性别分层 =====================
  abn_col <- case_when(
    CONT_VAR == "bmi"        ~ "obese",
    CONT_VAR == "yao_wei"    ~ "yao_wei_category",
    CONT_VAR == "yao_tun_bi" ~ "yao_tun_bi_category",
    CONT_VAR == "yao_gao_bi" ~ "yao_gao_bi_category",
    TRUE                     ~ NA_character_
  )

  gender_summary <- data_clean %>%
    group_by(xing_bie) %>%
    summarise(
      n            = n(),
      nian_ling_mean = mean(nian_ling,               na.rm = TRUE),
      nian_ling_sd   = sd(nian_ling,                 na.rm = TRUE),
      outcome_mean   = mean(.data[[CONT_VAR]],        na.rm = TRUE),
      outcome_sd     = sd(.data[[CONT_VAR]],          na.rm = TRUE),
      hds_mean       = mean(healthy_diet_score,       na.rm = TRUE),
      hds_sd         = sd(healthy_diet_score,         na.rm = TRUE),
      uds_mean       = mean(unhealthy_diet_score,     na.rm = TRUE),
      uds_sd         = sd(unhealthy_diet_score,       na.rm = TRUE),
      abn_n = if (!is.na(abn_col)) {
        if (abn_col == "obese")
          sum(obese == 1, na.rm = TRUE)
        else
          sum(.data[[abn_col]] %in% c("Abdominal Obesity", "Central Obesity", "Increased WHtR"), na.rm = TRUE)
      } else NA_integer_,
      abn_pct = if (!is.na(abn_col)) {
        if (abn_col == "obese")
          mean(obese == 1, na.rm = TRUE) * 100
        else
          mean(.data[[abn_col]] %in% c("Abdominal Obesity", "Central Obesity", "Increased WHtR"), na.rm = TRUE) * 100
      } else NA_real_,
      .groups = "drop"
    ) %>%
    rename(
      !!paste0(CONT_VAR, "_mean") := outcome_mean,
      !!paste0(CONT_VAR, "_sd")   := outcome_sd
    )

  write_csv(
    gender_summary,
    here("03_results", "tables", paste0("summary_by_gender_", CONT_VAR, ".csv"))
  )
  cat("✓ 性别分层已保存\n\n")

  # ===================== 数据完整性（只跑一次） =====================
  if (CONT_VAR == "bmi") {
    covar_ok <- variable_lists$covariates %>% intersect(colnames(data_clean))
    completeness_summary <- tibble(
      variable_group   = c("人口学", "身体测量", "饮食变量", "协变量", "衍生变量", "脑IDP"),
      n_variables      = c(
        length(variable_lists$demographic),
        length(variable_lists$anthropometric),
        length(variable_lists$diet),
        length(covar_ok),
        length(variable_lists$derived),
        length(variable_lists$brain_idp)
      ),
      mean_completeness = c(
        mean(colMeans(!is.na(data_clean[, variable_lists$demographic]))),
        mean(colMeans(!is.na(data_clean[, variable_lists$anthropometric]))),
        mean(colMeans(!is.na(data_clean[, variable_lists$diet]))),
        mean(colMeans(!is.na(data_clean[, covar_ok]))),
        mean(colMeans(!is.na(data_clean[, variable_lists$derived]))),
        ifelse(
          length(variable_lists$brain_idp) > 0,
          mean(colMeans(!is.na(data_clean[, variable_lists$brain_idp]))),
          NA
        )
      )
    ) %>%
      mutate(mean_completeness = mean_completeness * 100)

    write_csv(
      completeness_summary,
      here("03_results", "tables", "data_completeness_summary.csv")
    )
    cat("✓ 数据完整性报告已保存\n\n")
  }

  cat("=== ", CONT_VAR, " 分析完成 ===\n\n", sep = "")
}

# =============================================================================
# 结束
# =============================================================================
cat("🎉 全部 4 个指标描述性分析已完成！\n")
cat("已生成：bmi / yao_wei / yao_tun_bi / yao_gao_bi 全套表格\n")

gc()
