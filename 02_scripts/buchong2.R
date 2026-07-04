
# =============================================================================
+ # 逻辑回归（肥胖 / 腹型肥胖风险）- 按性别分层
+ # 结局: BMI肥胖、腰围腹型肥胖、腰臀比中心型肥胖、腰高比
+ # =============================================================================
+ 
+ library(tidyverse)
+ library(broom)
+ library(pROC)
+ library(here)
+ 
+ # =============================================================================
+ # 0. 构建三个新的二分类结局变量
+ #    （obese 在清洗脚本中已生成，这里补齐腰围 / 腰臀比 / 腰高比）
+ # =============================================================================
+ 
+ data_clean <- data_clean %>%
+   mutate(
+     yao_wei_binary = case_when(
+       yao_wei_category == "Abdominal Obesity" ~ 1L,
+       yao_wei_category == "Normal"            ~ 0L,
+       TRUE ~ NA_integer_
+     ),
+     yao_tun_bi_binary = case_when(
+       yao_tun_bi_category == "Central Obesity" ~ 1L,
+       yao_tun_bi_category == "Normal"          ~ 0L,
+       TRUE ~ NA_integer_
+     ),
+     yao_gao_bi_binary = case_when(
+       yao_gao_bi_category == "Increased WHtR" ~ 1L,
+       yao_gao_bi_category == "Normal"         ~ 0L,
+       TRUE ~ NA_integer_
+     )
+   )
+ 
+ # 快速诊断：确认各二分类变量两组均有样本
+ for (v in c("obese", "yao_wei_binary", "yao_tun_bi_binary", "yao_gao_bi_binary")) {
+   cat("【诊断】", v, ":\n")
+   print(table(data_clean[[v]], useNA = "ifany"))
+   cat("\n")
+ }
+ 
+ # =============================================================================
+ # 1. 性别标签识别（兼容 factor 标签 Female/Male 及其他写法）
+ # =============================================================================
+ 
+ # 优先从 factor levels 取，防止 as.character 后顺序不稳定
+ gender_levels <- if (is.factor(data_clean$xing_bie)) {
+   levels(data_clean$xing_bie)
+ } else {
+   unique(na.omit(as.character(data_clean$xing_bie)))
+ }
+ 
+ find_gender <- function(keyword) {
+   idx <- which(grepl(keyword, gender_levels, ignore.case = TRUE))
+   if (length(idx) > 0) gender_levels[idx[1]] else NA_character_
+ }
+ 
+ female_label <- find_gender("female")
+ male_label   <- find_gender("male")
+ 
+ # 兜底：按顺序指定
+ if (is.na(female_label) || is.na(male_label)) {
+   if (length(gender_levels) >= 2) {
+     female_label <- gender_levels[1]
+     male_label   <- gender_levels[2]
+     warning(sprintf("关键词匹配失败，已按顺序指定: 女=%s 男=%s", female_label, male_label))
+   } else {
+     stop("xing_bie 取值不足两类，无法分层")
+   }
+ }
+ 
+ cat(sprintf("性别标签 — 女: %s | 男: %s\n\n", female_label, male_label))
+ 
+ # =============================================================================
+ # 2. 结局变量配置表
+ # =============================================================================
+ 
+ diet_score_vars <- c("healthy_diet_score", "unhealthy_diet_score")
+ 
+ outcome_cfg <- list(
+   list(var = "obese",             label = "BMI_Obesity",         desc = "BMI肥胖(≥30)"),
+   list(var = "yao_wei_binary",    label = "WC_AbdominalObesity", desc = "腰围腹型肥胖"),
+   list(var = "yao_tun_bi_binary", label = "WHR_CentralObesity",  desc = "腰臀比中心型肥胖"),
+   list(var = "yao_gao_bi_binary", label = "WHtR_Increased",      desc = "腰高比(≥0.5)")
+ )
+ 
+ # =============================================================================
+ # 3. 单模型拟合函数（单结局 × 单性别）
+ # =============================================================================
+ 
+ run_logit <- function(outcome_var, outcome_label, outcome_desc,
+                       gender_label, gender_name) {
+ 
+   dat <- data_clean %>%
+     filter(
+       as.character(xing_bie) == gender_label,
+       !is.na(healthy_diet_score),
+       !is.na(unhealthy_diet_score),
+       !is.na(.data[[outcome_var]])
+     )
+ 
+   n_evt <- sum(dat[[outcome_var]] == 1L, na.rm = TRUE)
+   cat(sprintf("  [%s | %s]  n = %d，事件数 = %d\n",
+               outcome_desc, gender_name, nrow(dat), n_evt))
+ 
+   # 样本量 / 结局单类检查
+   if (nrow(dat) < 10 || length(unique(dat[[outcome_var]])) < 2) {
+     cat("    ⚠ 跳过（数据不足或结局仅有一类）\n")
+     return(list(model = NULL, results = NULL, auc = NA_real_))
+   }
+ 
+   # 拟合逻辑回归（分层后不纳入 xing_bie）
+   fml   <- as.formula(paste0(outcome_var,
+                               " ~ healthy_diet_score + unhealthy_diet_score + nian_ling"))
+   model <- tryCatch(
+     glm(fml, data = dat, family = binomial(link = "logit")),
+     error = function(e) {
+       cat("    ⚠ 拟合失败:", e$message, "\n")
+       NULL
+     }
+   )
+   if (is.null(model)) return(list(model = NULL, results = NULL, auc = NA_real_))
+ 
+   # 提取 OR + 95% CI（仅保留饮食得分行）
+   res <- tidy(model, exponentiate = TRUE, conf.int = TRUE) %>%
+     filter(term %in% diet_score_vars) %>%
+     select(term, OR = estimate, conf.low, conf.high, p.value) %>%
+     mutate(outcome = outcome_label, outcome_desc = outcome_desc, gender = gender_name)
+ 
+   # ROC / AUC
+   auc_val <- NA_real_
+   preds   <- predict(model, type = "response")
+   roc_obj <- tryCatch(
+     roc(dat[[outcome_var]], preds, quiet = TRUE),
+     error = function(e) NULL
+   )
+ 
+   if (!is.null(roc_obj)) {
+     auc_val  <- as.numeric(auc(roc_obj))
+ 
+     fig_path <- here("03_results", "figures",
+                      paste0("roc_", outcome_label, "_", gender_name, ".pdf"))
+     pdf(fig_path, width = 7, height = 7)
+     plot(
+       roc_obj,
+       main = sprintf("ROC — %s | %s\nAUC = %.3f", outcome_desc, gender_name, auc_val),
+       col  = if (gender_name == "female") "#D4436B" else "#3B6FB6",
+       lwd  = 2
+     )
+     abline(a = 0, b = 1, lty = 2, col = "gray60")
+     dev.off()
+ 
+     cat(sprintf("    AUC = %.3f\n", auc_val))
+   }
+ 
+   list(model = model, results = res, auc = auc_val)
+ }
+ 
+ # =============================================================================
+ # 4. 批量执行（4 结局 × 2 性别 = 8 个模型）
+ # =============================================================================
+ 
+ dir.create(here("03_results", "figures"), recursive = TRUE, showWarnings = FALSE)
+ dir.create(here("03_results", "tables"),  recursive = TRUE, showWarnings = FALSE)
+ 
+ all_or_list  <- list()
+ auc_summary  <- tibble()
+ models_store <- list()
+ 
+ for (cfg in outcome_cfg) {
+ 
+   cat(sprintf("\n=== %s [%s] ===\n", cfg$desc, cfg$label))
+ 
+   res_f <- run_logit(cfg$var, cfg$label, cfg$desc, female_label, "female")
+   res_m <- run_logit(cfg$var, cfg$label, cfg$desc, male_label,   "male")
+ 
+   # 合并当前结局的男女结果
+   combined <- bind_rows(
+     if (!is.null(res_f$results)) res_f$results else tibble(),
+     if (!is.null(res_m$results)) res_m$results else tibble()
+   )
+   all_or_list[[cfg$label]] <- combined
+ 
+   # AUC 行
+   auc_summary <- bind_rows(auc_summary, tibble(
+     outcome      = cfg$label,
+     outcome_desc = cfg$desc,
+     gender       = c("female", "male"),
+     AUC          = c(res_f$auc, res_m$auc)
+   ))
+ 
+   # 模型对象
+   models_store[[paste0(cfg$label, "_female")]] <- res_f$model
+   models_store[[paste0(cfg$label, "_male")]]   <- res_m$model
+ 
+   # 分结局保存 CSV（合并版 + 分性别版）
+   write_csv(combined,
+             here("03_results", "tables",
+                  paste0("logistic_regression_", cfg$label, "_by_gender.csv")))
+   if (!is.null(res_f$results))
+     write_csv(res_f$results,
+               here("03_results", "tables",
+                    paste0("logistic_regression_", cfg$label, "_female.csv")))
+   if (!is.null(res_m$results))
+     write_csv(res_m$results,
+               here("03_results", "tables",
+                    paste0("logistic_regression_", cfg$label, "_male.csv")))
+ }
+ 
+ # =============================================================================
+ # 5. 全局汇总表
+ # =============================================================================
+ 
+ all_or_combined <- bind_rows(all_or_list)
+ 
+ write_csv(all_or_combined,
+           here("03_results", "tables",
+                "logistic_regression_all_outcomes_by_gender.csv"))
+ write_csv(auc_summary,
+           here("03_results", "tables",
+                "logistic_regression_AUC_summary.csv"))
+ 
+ cat("\n=== 全部逻辑回归完成 ===\n\n")
+ cat("── AUC 汇总 ──\n")
+ print(auc_summary)
+ cat("\n── OR 汇总（全部结局 × 全部性别）──\n")
+ print(all_or_combined)

