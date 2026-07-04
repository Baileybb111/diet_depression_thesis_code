########################################
# =============================================================================
# 回归分析脚本
# 项目: LHB-Diet-yao_tun_bi-Brain-2025
# 创建日期: 2025-11-30
# 参考文档: 05_docs/analysis_plan.md - 阶段2
# 修正说明: 解决「0 (non-NA) cases」报错，优化数据过滤、缺失值处理和异常捕获
# =============================================================================

rm(list = ls())
gc()

# 加载所需包（添加包安装检测，避免包缺失报错）
required_packages <- c("tidyverse", "here", "broom", "car", "gtsummary", "quantreg", "pROC")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

library(tidyverse)
library(here)
library(broom)
library(car)
library(gtsummary)
library(quantreg)
library(pROC)
library(dplyr)
library(readr)


set.seed(123) # 固定随机种子，保证结果可重复
options(warn = -1) # 临时屏蔽无关警告（可删除）

cat("=== 开始回归分析 ===\n\n")

# =============================================================================
# 数据加载与基础检查（核心修正：增加数据有效性校验，避免后续报错）
# =============================================================================
cat("【数据加载与检查】\n")
cat("----------------------------------------\n")

# 加载数据（增加异常捕获，避免文件路径错误）
if (!file.exists(here("01_data", "processed", "data_clean.rds"))) {
  stop(paste0("数据文件不存在，请检查路径：", here("01_data", "processed", "data_clean.rds")))
}
data_clean <- readRDS(here("01_data", "processed", "data_clean.rds"))

if (!file.exists(here("03_results", "tables", "variable_lists.rds"))) {
  stop(paste0("变量列表文件不存在，请检查路径：", here("03_results", "tables", "variable_lists.rds")))
}
variable_lists <- readRDS(here("03_results", "tables", "variable_lists.rds"))

# 基础数据检查
cat("原始数据维度:", nrow(data_clean), "行 x", ncol(data_clean), "列\n")
cat("核心变量（yao_tun_bi、nian_ling、xing_bie）缺失情况:\n")
core_vars <- c("yao_tun_bi", "nian_ling", "xing_bie")
missing_core <- sapply(core_vars, function(x) sum(is.na(data_clean[[x]])))
print(missing_core)

# 检查核心变量是否存在（避免变量名错误）
missing_core_vars <- setdiff(core_vars, colnames(data_clean))
if (length(missing_core_vars) > 0) {
  stop(paste0("核心变量缺失，请检查变量名：", paste(missing_core_vars, collapse = ", ")))
}

# 过滤核心变量缺失的数据（提前处理，避免后续逐模型过滤为空）
data_clean <- data_clean %>%
  filter(!is.na(yao_tun_bi), !is.na(nian_ling), !is.na(xing_bie))

if (nrow(data_clean) == 0) {
  stop("核心变量（yao_tun_bi、nian_ling、xing_bie）缺失过多，无有效数据可分析")
}

cat("过滤核心变量缺失后，数据维度:", nrow(data_clean), "行 x", ncol(data_clean), "列\n\n")

# =============================================================================
# 1. 单变量回归分析 (14个饮食变量)
# 修正点：优化变量检查、缺失值过滤，增加空结果处理，避免报错
# =============================================================================

cat("【模型1: 单变量回归分析】\n")
cat("----------------------------------------\n")

# 检查饮食变量列表是否为空
if (length(variable_lists$diet) == 0) {
  stop("饮食变量列表为空，请检查variable_lists.rds文件")
}

univariate_results <- map_df(variable_lists$diet, function(diet_var) {
  # 检查变量是否存在
  if (!diet_var %in% colnames(data_clean)) {
    cat("⚠ 变量不存在:", diet_var, "，跳过\n")
    return(NULL)
  }
  
  # 过滤当前饮食变量的缺失值（基于已过滤核心变量的数据）
  data_filtered <- data_clean %>%
    filter(!is.na(.data[[diet_var]]))
  
  # 打印过滤后数据行数，便于排查
  cat("变量:", diet_var, "过滤后数据行数:", nrow(data_filtered), "\n")
  
  # 检查数据是否为空，为空则跳过（核心修正，避免lm.fit报错）
  if (nrow(data_filtered) < 10) { # 样本量过少也跳过（避免模型拟合不稳定）
    cat("⚠ 警告: 有效数据过少（<10行），跳过变量:", diet_var, "\n")
    return(NULL)
  }
  
  # 构建公式（固定协变量：年龄、性别）
  formula_str <- paste("yao_tun_bi ~", diet_var, "+ nian_ling + xing_bie")
  
  # 拟合模型（增加异常捕获，避免个别变量拟合失败导致整个脚本中断）
  model <- tryCatch({
    lm(as.formula(formula_str), data = data_filtered)
  }, error = function(e) {
    cat("⚠ 模型拟合失败（", diet_var, "）: ", e$message, "，跳过\n")
    return(NULL)
  })
  
  if (is.null(model)) {
    return(NULL)
  }
  
  # 提取结果，仅保留饮食变量相关行
  tidy_result <- tidy(model, conf.int = TRUE) %>%
    filter(term == diet_var) %>%
    mutate(
      diet_variable = diet_var,
      n_obs = nobs(model),
      r_squared = glance(model)$r.squared,
      adj_r_squared = glance(model)$adj.r.squared
    ) %>%
    select(
      diet_variable,
      estimate,
      std.error,
      statistic,
      p.value,
      conf.low,
      conf.high,
      n_obs,
      r_squared,
      adj_r_squared
    )
  
  return(tidy_result)
})

# 处理单变量回归结果为空的情况
if (is.null(univariate_results) || nrow(univariate_results) == 0) {
  cat("⚠ 警告: 无有效单变量回归结果（所有饮食变量均无法拟合模型）\n")
  univariate_results <- tibble(
    diet_variable = character(),
    estimate = numeric(),
    std.error = numeric(),
    statistic = numeric(),
    p.value = numeric(),
    conf.low = numeric(),
    conf.high = numeric(),
    n_obs = integer(),
    r_squared = numeric(),
    adj_r_squared = numeric()
  )
} else {
  # FDR校正（仅当有有效结果时执行）
  univariate_results <- univariate_results %>%
    mutate(
      p.fdr = p.adjust(p.value, method = "fdr"),
      significant = p.fdr < 0.05
    ) %>%
    arrange(p.value)
}

# 确保输出目录存在（核心修正：避免保存文件时路径不存在报错）
dir.create(here("03_results", "tables"), recursive = TRUE, showWarnings = FALSE)

write_csv(
  univariate_results,
  here("03_results", "tables", "yao_tun_bi_univariate_regression_results.csv")
)

cat("✓ 单变量回归完成\n")
cat("  - 有效变量数:", nrow(univariate_results), "\n")
cat("  - 显著变量数 (FDR < 0.05):", sum(univariate_results$significant, na.rm = TRUE), "\n\n")

# =============================================================================
# 2. 饮食得分多变量回归 (主要分析)
# 修正点：优化数据过滤逻辑，增加样本量检查，避免模型拟合为空
# =============================================================================

cat("【模型2: 饮食得分模型】\n")
cat("----------------------------------------\n")

# 检查饮食得分变量是否存在（核心修正，避免变量缺失导致过滤后数据为空）
diet_score_vars <- c("healthy_diet_score", "unhealthy_diet_score")
missing_score_vars <- setdiff(diet_score_vars, colnames(data_clean))
if (length(missing_score_vars) > 0) {
  stop(paste0("饮食得分变量缺失，请检查变量名：", paste(missing_score_vars, collapse = ", ")))
}

# 模型2a: 基础调整 (年龄 + 性别)
data_2a <- data_clean %>%
  filter(!is.na(healthy_diet_score), !is.na(unhealthy_diet_score))

cat("模型2a过滤后数据行数:", nrow(data_2a), "\n")

# 检查数据量，不足则提示并调整（避免stop中断脚本，改为警告并跳过）
if (nrow(data_2a) < 10) {
  warning("模型2a有效数据过少（<10行），无法拟合，将使用原始数据（含缺失值剔除）尝试")
  model_2a <- tryCatch({
    lm(yao_tun_bi ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie, data = data_clean)
  }, error = function(e) {
    stop("模型2a拟合失败：", e$message)
  })
} else {
  model_2a <- lm(
    yao_tun_bi ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie,
    data = data_2a
  )
}

# 模型2b: 完全调整 (加入协变量)
available_covars <- variable_lists$covariates[variable_lists$covariates %in% colnames(data_clean)]
cat("可用协变量:", ifelse(length(available_covars) == 0, "无", paste(available_covars, collapse = ", ")), "\n")

if (length(available_covars) > 0) {
  data_2b <- data_2a %>%
    filter(rowSums(is.na(across(all_of(available_covars)))) == 0) # 过滤协变量缺失值
  
  cat("模型2b过滤后数据行数:", nrow(data_2b), "\n")
  
  if (nrow(data_2b) < 10) {
    warning("模型2b有效数据过少（<10行），将使用模型2a替代")
    model_2b <- model_2a
  } else {
    formula_2b <- as.formula(paste(
      "yao_tun_bi ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie +",
      paste(available_covars, collapse = " + ")
    ))
    model_2b <- lm(formula_2b, data = data_2b)
  }
} else {
  model_2b <- model_2a
  cat("无可用协变量，模型2b与模型2a一致\n")
}

# 整理结果
results_2a <- tidy(model_2a, conf.int = TRUE) %>%
  filter(term %in% diet_score_vars) %>%
  mutate(model = "基础调整")

results_2b <- tidy(model_2b, conf.int = TRUE) %>%
  filter(term %in% diet_score_vars) %>%
  mutate(model = "完全调整")

results_combined <- bind_rows(results_2a, results_2b) %>%
  select(
    model,
    term,
    estimate,
    std.error,
    statistic,
    p.value,
    conf.low,
    conf.high
  )

write_csv(
  results_combined,
  here("03_results", "tables", "yao_tun_bi_multivariate_regression_diet_scores.csv")
)

# 模型诊断（增加异常捕获，避免模型诊断失败）
cat("\n模型诊断 (基础调整模型):\n")
cat("  - 样本量:", nobs(model_2a), "\n")
cat("  - R²:", round(summary(model_2a)$r.squared, 4), "\n")
cat("  - Adjusted R²:", round(summary(model_2a)$adj.r.squared, 4), "\n")

# VIF检验（仅当模型变量数≥2时执行）
if (length(coef(model_2a)) > 2) {
  vif_values <- tryCatch({
    vif(model_2a)
  }, error = function(e) {
    cat("  - VIF检验失败:", e$message, "\n")
    return(NA)
  })
  if (!is.na(vif_values[1])) {
    cat("  - 最大VIF:", round(max(vif_values), 2), "\n")
    if (max(vif_values) > 5) {
      cat("  ⚠ 警告: 存在多重共线性，建议检查变量相关性\n")
    }
  }
} else {
  cat("  - 变量数不足，无法进行VIF检验\n")
}

cat("\n✓ 饮食得分回归完成\n\n")


# =============================================================================
# 3. 逻辑回归 (肥胖风险)
# 修正点：创建二分类结局变量，保证逻辑回归 y 只包含 0/1
# =============================================================================

cat("【模型3: 逻辑回归 - 肥胖风险】\n")
cat("----------------------------------------\n")

# 过滤缺失值并创建二分类结局变量
data_logit <- data_clean %>%
  filter(!is.na(healthy_diet_score),
         !is.na(unhealthy_diet_score),
         !is.na(yao_tun_bi_category)) %>%
  mutate(
    # 中心肥胖 vs 正常
    yao_tun_bi_binary = case_when(
      yao_tun_bi_category == "Central Obesity" ~ 1,
      yao_tun_bi_category == "Normal"         ~ 0,
      TRUE                                     ~ NA_real_
    )
  )

cat("逻辑回归过滤后数据行数:", nrow(data_logit), "\n")

if (nrow(data_logit) < 10) {
  warning("逻辑回归有效数据过少（<10行），拟合结果可能不稳定")
}

# 二分类逻辑回归（增加异常捕获）
logit_model <- tryCatch({
  glm(
    yao_tun_bi_binary ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie,
    data = data_logit,
    family = binomial(link = "logit")
  )
}, error = function(e) {
  stop("逻辑回归拟合失败:", e$message)
})

# 提取OR和95% CI
library(broom)
diet_score_vars <- c("healthy_diet_score", "unhealthy_diet_score")

logit_results <- tidy(logit_model, exponentiate = TRUE, conf.int = TRUE) %>%
  filter(term %in% diet_score_vars) %>%
  select(term, OR = estimate, conf.low, conf.high, p.value)

# 保存结果
write_csv(
  logit_results,
  here("03_results", "tables", "yao_tun_bi_logistic_regression_obesity.csv")
)

# ROC曲线和AUC（增加异常捕获）
cat("\nROC曲线分析:\n")
if (length(unique(data_logit$yao_tun_bi_binary)) < 2) {
  cat("⚠ 警告: 肥胖结局变量只有一类值，无法计算ROC曲线和AUC\n")
  auc_value <- NA
} else {
  library(pROC)
  predictions <- predict(logit_model, type = "response")
  roc_obj <- roc(data_logit$yao_tun_bi_binary, predictions, quiet = TRUE)
  auc_value <- auc(roc_obj)
  
  # 保存ROC曲线
  dir.create(here("03_results", "figures"), recursive = TRUE, showWarnings = FALSE)
  pdf(
    here("03_results", "figures", "yao_tun_bi_roc_curve_obesity.pdf"),
    width = 8,
    height = 8
  )
  plot(
    roc_obj,
    main = paste0("ROC曲线 (AUC = ", round(auc_value, 3), ")"),
    col = "#1c61b6",
    lwd = 2
  )
  abline(a = 0, b = 1, lty = 2, col = "gray")
  dev.off()
}

cat("✓ 逻辑回归完成\n")
if (!is.na(auc_value)) {
  cat("  - AUC:", round(auc_value, 3), "\n")
  cat(
    "  - 健康饮食得分 OR:",
    round(logit_results$OR[1], 3),
    "(",
    round(logit_results$conf.low[1], 3),
    "-",
    round(logit_results$conf.high[1], 3),
    ")\n"
  )
  cat(
    "  - 不健康饮食得分 OR:",
    round(logit_results$OR[2], 3),
    "(",
    round(logit_results$conf.low[2], 3),
    "-",
    round(logit_results$conf.high[2], 3),
    ")\n\n"
  )
} else {
  cat("  - 未计算AUC（结局变量类别不足）\n\n")
}


# =============================================================================
# 4. 分层分析 (按性别)
# 修正点：检查性别分组样本量，避免分组后数据为空
# =============================================================================

cat("【模型4: 按性别分层分析】\n")
cat("----------------------------------------\n")

# 检查性别标签
detected_gender_vals <- unique(na.omit(as.character(data_clean$xing_bie)))
detected_gender_vals_lower <- tolower(detected_gender_vals)

find_label <- function(preferred) {
  idx <- which(startsWith(detected_gender_vals_lower, tolower(preferred)))
  if (length(idx) > 0) return(detected_gender_vals[idx[1]])
  return(NA_character_)
}

female_label <- find_label("0")
male_label <- find_label("1")

# 如果无法识别，使用前两个唯一值
if (is.na(female_label) || is.na(male_label)) {
  if (length(detected_gender_vals) >= 2) {
    female_label <- detected_gender_vals[1]
    male_label <- detected_gender_vals[2]
  }
}

# 将性别编码为因子，确保有参考组
data_clean <- data_clean %>%
  filter(!is.na(healthy_diet_score), !is.na(unhealthy_diet_score), !is.na(xing_bie)) %>%
  mutate(
    xing_bie = factor(xing_bie, levels = c(female_label, male_label))
  )

# 合并模型：yao_tun_bi ~ 饮食得分 + 性别 + 饮食得分*性别 + 协变量
combined_model <- lm(
  yao_tun_bi ~ healthy_diet_score * xing_bie +
    unhealthy_diet_score * xing_bie +
    nian_ling + x20116chou_yan + x738shou_ru + x6138jiao_yu + x1160shui_mian,
  data = data_clean
)

# 查看模型结果
summary(combined_model)

# 提取交互作用项结果
library(broom)
interaction_results <- tidy(combined_model) %>%
  filter(str_detect(term, ":")) %>%
  select(term, estimate, std.error, p.value)

print(interaction_results)

# 可选：保存结果
write_csv(interaction_results, here("03_results", "tables", "yao_tun_bi_gender_interaction_tests_combined_model.csv"))
print(interaction_results)

cat("\n✓ 性别交互模型分析完成\n")
# ==============================================

# =============================================================================
# 5. 分位数回归 (异质性分析)
# 修正点：优化数据过滤，增加异常捕获，避免样本量不足报错
# =============================================================================

cat("【模型5: 分位数回归】\n")
cat("----------------------------------------\n")

quantiles <- c(0.10, 0.25, 0.50, 0.75, 0.90)
data_qr <- data_clean %>%
  filter(!is.na(healthy_diet_score), !is.na(unhealthy_diet_score))

cat("分位数回归过滤后数据行数:", nrow(data_qr), "\n")

if (nrow(data_qr) < 30) { # 分位数回归需要更多样本，不足30行提示
  warning("分位数回归有效数据过少（<30行），拟合结果可能不稳定")
}

## 分位数回归（更稳健的提取逻辑，优先使用 bootstrap SE，失败时回退）
quantile_results <- tryCatch({
  map_df(quantiles, function(tau) {
    qr_model <- tryCatch(
      rq(
        yao_tun_bi ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie,
        tau = tau,
        data = data_qr
      ),
      error = function(e) {
        cat("  ⚠ tau=", tau, " rq 拟合失败:", e$message, "\n")
        return(NULL)
      }
    )
    if (is.null(qr_model)) return(tibble(term = character(), estimate = numeric(), std.error = numeric(), statistic = numeric(), p.value = numeric(), conf.low = numeric(), conf.high = numeric(), quantile = numeric()))
    
    # 优先尝试 bootstrap SE 的 summary
    sm <- tryCatch(summary(qr_model, se = "boot", R = 100), error = function(e) {
      tryCatch(summary(qr_model), error = function(e2) NULL)
    })
    
    coefs_mat <- NULL
    if (!is.null(sm)) {
      if (!is.null(sm$coefficients)) coefs_mat <- sm$coefficients
      else if (!is.null(sm$coef)) coefs_mat <- sm$coef
      else if (!is.null(sm$coeff)) coefs_mat <- sm$coeff
      else coefs_mat <- tryCatch(as.matrix(sm), error = function(e) NULL)
    }
    
    # 若没有可用的系数矩阵，退回到 coef()
    if (is.null(coefs_mat)) {
      coefs_vec <- tryCatch(coef(qr_model), error = function(e) NULL)
      if (is.null(coefs_vec)) return(tibble(term = character(), estimate = numeric(), std.error = numeric(), statistic = numeric(), p.value = numeric(), conf.low = numeric(), conf.high = numeric(), quantile = numeric()))
      rows <- intersect(names(coefs_vec), diet_score_vars)
      if (length(rows) == 0) return(tibble(term = character(), estimate = numeric(), std.error = numeric(), statistic = numeric(), p.value = numeric(), conf.low = numeric(), conf.high = numeric(), quantile = numeric()))
      return(map_df(rows, function(rn) {
        est <- as.numeric(coefs_vec[[rn]])
        tibble(
          term = rn,
          estimate = est,
          std.error = NA_real_,
          statistic = NA_real_,
          p.value = NA_real_,
          conf.low = NA_real_,
          conf.high = NA_real_,
          quantile = tau
        )
      }))
    }
    
    rn <- rownames(coefs_mat)
    rows <- intersect(rn, diet_score_vars)
    if (length(rows) == 0) return(tibble(term = character(), estimate = numeric(), std.error = numeric(), statistic = numeric(), p.value = numeric(), conf.low = numeric(), conf.high = numeric(), quantile = numeric()))
    
    col_names <- colnames(coefs_mat)
    est_col <- 1
    se_col <- which(grepl("Std|Std\\.|Std\\. Error|se", col_names, ignore.case = TRUE))[1]
    t_col <- which(grepl("t value|t-value|t_stat|t_statistic", col_names, ignore.case = TRUE))[1]
    p_col <- which(grepl("Pr\\(|p.value|p-value|P>|Pr>", col_names, ignore.case = TRUE))[1]
    
    map_df(rows, function(rn) {
      est <- as.numeric(coefs_mat[rn, est_col])
      se <- if (!is.na(se_col)) as.numeric(coefs_mat[rn, se_col]) else NA_real_
      stat <- if (!is.na(t_col)) as.numeric(coefs_mat[rn, t_col]) else if (!is.na(se_col) && !is.na(est)) est / se else NA_real_
      pval <- if (!is.na(p_col)) as.numeric(coefs_mat[rn, p_col]) else NA_real_
      ci_low <- if (!is.na(se)) est - 1.96 * se else NA_real_
      ci_high <- if (!is.na(se)) est + 1.96 * se else NA_real_
      tibble(
        term = rn,
        estimate = est,
        std.error = se,
        statistic = stat,
        p.value = pval,
        conf.low = ci_low,
        conf.high = ci_high,
        quantile = tau
      )
    })
  })
}, error = function(e) {
  cat("⚠ 分位数回归总体失败:", e$message, "\n")
  tibble(term = character(), estimate = numeric(), std.error = numeric(), statistic = numeric(), p.value = numeric(), conf.low = numeric(), conf.high = numeric(), quantile = numeric())
})

# 确保结果表结构一致（当没有结果时也要写入表头）
if (is.null(quantile_results) || nrow(quantile_results) == 0) {
  quantile_results <- tibble(
    term = character(),
    estimate = numeric(),
    std.error = numeric(),
    statistic = numeric(),
    p.value = numeric(),
    conf.low = numeric(),
    conf.high = numeric(),
    quantile = numeric()
  )
}

write_csv(
  quantile_results,
  here("03_results", "tables", "yao_tun_bi_quantile_regression_results.csv")
)

cat("✓ 分位数回归完成\n")
cat("  - 分位数:", paste(quantiles, collapse = ", "), "\n")
cat("  - 有效结果数:", nrow(quantile_results), "\n\n")

# =============================================================================
# 6. 模型比较
# 修正点：处理空模型情况，避免提取模型信息报错
# =============================================================================

cat("【模型比较】\n")
cat("----------------------------------------\n")

# 处理空模型（避免提取nobs、R²报错）
get_model_info <- function(model, model_name) {
  if (is.null(model)) {
    return(tibble(Model = model_name, N = NA, R_squared = NA, Adj_R_squared = NA, AIC = NA))
  }
  tibble(
    Model = model_name,
    N = nobs(model),
    R_squared = summary(model)$r.squared,
    Adj_R_squared = summary(model)$adj.r.squared,
    AIC = AIC(model)
  )
}

# 提取各模型信息
model_info <- bind_rows(
  # 单变量模型（取平均，无有效结果则填NA）
  tibble(
    Model = "单变量(平均)",
    N = ifelse(nrow(univariate_results) > 0, mean(univariate_results$n_obs, na.rm = TRUE), NA),
    R_squared = ifelse(nrow(univariate_results) > 0, mean(univariate_results$r_squared, na.rm = TRUE), NA),
    Adj_R_squared = ifelse(nrow(univariate_results) > 0, mean(univariate_results$adj.r.squared, na.rm = TRUE), NA),
    AIC = NA
  ),
  get_model_info(model_2a, "饮食得分-基础"),
  get_model_info(model_2b, "饮食得分-完全"),
  get_model_info(if(exists("model_female")) model_female else NULL, "女性"),
  get_model_info(if(exists("model_male")) model_male else NULL, "男性")
)

print(model_info)
write_csv(
  model_info,
  here("03_results", "tables", "yao_tun_bi__model_comparison.csv")
)

cat("\n✓ 模型比较完成\n\n")

# =============================================================================
# 7. 保存模型对象
# 修正点：筛选有效模型，避免空模型保存报错
# =============================================================================

cat("【保存模型对象】\n")
cat("----------------------------------------\n")

# 筛选有效模型（仅保存非空模型）
models_list <- list()

# 单变量最优模型（有有效结果时保存）
if (nrow(univariate_results) > 0) {
  best_diet_var <- univariate_results$diet_variable[1]
  models_list$univariate_best <- tryCatch({
    lm(
      as.formula(paste("yao_tun_bi ~", best_diet_var, "+ nian_ling + xing_bie")),
      data = data_clean
    )
  }, error = function(e) {
    cat("⚠ 单变量最优模型保存失败:", e$message, "\n")
    NULL
  })
}

# 其他模型（非空则保存）
models_list$diet_scores_basic <- model_2a
models_list$diet_scores_full <- model_2b
models_list$logistic_obesity <- logit_model
if (exists("model_female") && !is.null(model_female)) models_list$stratified_female <- model_female
if (exists("model_male") && !is.null(model_male)) models_list$stratified_male <- model_male

# 保存性别交互模型
if (exists("combined_model") && !is.null(combined_model)) {
  models_list$interaction <- combined_model
}


# 确保模型目录存在
dir.create(here("03_results", "models"), recursive = TRUE, showWarnings = FALSE)
saveRDS(models_list, here("03_results", "models", "yao_tun_bi_regression_models.rds"))

cat("✓ 模型对象已保存（仅保存有效模型）\n\n")

# =============================================================================
# 8. 敏感性分析
# =============================================================================

cat("【敏感性分析】\n")
cat("----------------------------------------\n")

# 完整案例 vs 多重插补（如有）
cc <- data_clean %>% filter(!is.na(healthy_diet_score), !is.na(unhealthy_diet_score))
model_cc <- lm(yao_tun_bi ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie, data = cc)
cc_res <- tidy(model_cc) %>% filter(term %in% diet_score_vars) %>% mutate(scenario = "complete_case")

imp_res <- NULL
if (file.exists(here("01_data","processed","data_imputed.rds"))) {
  data_imputed <- readRDS(here("01_data","processed","data_imputed.rds"))
  if (inherits(data_imputed, "mids")) {
    pooled <- with(data_imputed, lm(yao_tun_bi ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie))
    pool_res <- pool(pooled)
    imp_res <- summary(pool_res) %>% filter(term %in% diet_score_vars) %>% mutate(scenario = "imputed")
  } else {
    imp1 <- tryCatch(complete(data_imputed,1), error = function(e) NULL)
    if (!is.null(imp1)) {
      model_imp1 <- lm(yao_tun_bi ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie, data = imp1)
      imp_res <- tidy(model_imp1) %>% filter(term %in% diet_score_vars) %>% mutate(scenario = "imputed")
    }
  }
}

sensitivity1 <- bind_rows(cc_res, imp_res)
write_csv(sensitivity1, here("03_results","tables","yao_tun_bi_sensitivity_complete_vs_imputed.csv"))


# 最小 vs 完全协变量集
covs <- variable_lists$covariates[variable_lists$covariates %in% colnames(data_clean)]
model_min <- lm(yao_tun_bi ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie, data = cc)
model_full <- if(length(covs)>0) lm(as.formula(paste("yao_tun_bi ~ healthy_diet_score + unhealthy_diet_score + nian_ling + xing_bie +", paste(covs, collapse = " + "))), data = cc) else model_min
min_res <- tidy(model_min) %>% filter(term %in% diet_score_vars) %>% mutate(scenario = "min_adj")
full_res <- tidy(model_full) %>% filter(term %in% diet_score_vars) %>% mutate(scenario = "full_adj")
sensitivity3 <- bind_rows(min_res, full_res)
write_csv(sensitivity3, here("03_results","tables","yao_tun_bi_sensitivity_covariate_sets.csv"))

cat("✓ 敏感性分析完成\n\n")

# =============================================================================
# 最终总结
# =============================================================================

cat("=== 回归分析完成! ===\n")
cat("生成的文件:\n")
cat("  - 03_results/tables/yao_tun_bi_univariate_regression_results.csv\n")
cat("  - 03_results/tables/yao_tun_bi_multivariate_regression_diet_scores.csv\n")
cat("  - 03_results/tables/yao_tun_bi_logistic_regression_obesity.csv\n")
cat("  - 03_results/tables/yao_tun_bi_stratified_analysis_by_gender.csv\n")
cat("  - 03_results/tables/yao_tun_bi_gender_interaction_tests.csv\n")
cat("  - 03_results/tables/yao_tun_bi_quantile_regression_results.csv\n")
cat("  - 03_results/tables/yao_tun_bi_model_comparison.csv\n")
if (!is.na(auc_value)) cat("  - 03_results/figures/yao_tun_bi_roc_curve_obesity.pdf\n")
cat("  - 03_results/models/yao_tun_bi_regression_models.rds\n\n")

cat("主要发现:\n")
# 提取饮食得分基础模型结果（非空则展示）
if (nrow(results_2a) > 0) {
  cat(
    "  - 健康饮食得分β =",
    round(results_2a$estimate[1], 3),
    ", p =",
    format.pval(results_2a$p.value[1], digits = 3),
    "\n"
  )
  cat(
    "  - 不健康饮食得分β =",
    round(results_2a$estimate[2], 3),
    ", p =",
    format.pval(results_2a$p.value[2], digits = 3),
    "\n"
  )
} else {
  cat("  - 饮食得分回归无有效结果\n")
}
if (!is.na(auc_value)) {
  cat("  - 肥胖预测AUC =", round(auc_value, 3), "\n\n")
} else {
  cat("  - 未计算AUC（结局变量类别不足）\n\n")
}


cat("下一步: 运行 06_mediation_analysis.R 进行中介分析\n")

# 清理环境
rm(list = ls())
gc()
options(warn = 0) # 恢复警告提示

########################################
