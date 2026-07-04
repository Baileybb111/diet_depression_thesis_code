# =============================================================================
# 逻辑回归（肥胖 / 腹型肥胖风险）- 按性别分层
# 结局: BMI肥胖、腰围腹型肥胖、腰臀比中心型肥胖、腰高比
# 【修复点】仅第 1 节：性别标签识别由“子串匹配”改为“整串精确匹配”，
#           避免关键词 "male" 命中 "Female" 导致男女取到同一子集。
# =============================================================================

library(tidyverse)
library(broom)
library(pROC)
library(here)

# =============================================================================
# 0. 构建三个新的二分类结局变量
# =============================================================================

data_clean <- data_clean %>%
  mutate(
    yao_wei_binary = case_when(
      yao_wei_category == "Abdominal Obesity" ~ 1L,
      yao_wei_category == "Normal"            ~ 0L,
      TRUE ~ NA_integer_
    ),
    yao_tun_bi_binary = case_when(
      yao_tun_bi_category == "Central Obesity" ~ 1L,
      yao_tun_bi_category == "Normal"          ~ 0L,
      TRUE ~ NA_integer_
    ),
    yao_gao_bi_binary = case_when(
      yao_gao_bi_category == "Increased WHtR" ~ 1L,
      yao_gao_bi_category == "Normal"         ~ 0L,
      TRUE ~ NA_integer_
    )
  )

# 快速诊断
for (v in c("obese", "yao_wei_binary", "yao_tun_bi_binary", "yao_gao_bi_binary")) {
  cat("【诊断】", v, ":\n")
  print(table(data_clean[[v]], useNA = "ifany"))
  cat("\n")
}

# =============================================================================
# 1. 性别标签识别【已修复：整串精确匹配 ^keyword$，避免 "male" 命中 "Female"】
# =============================================================================
gender_levels <- if (is.factor(data_clean$xing_bie)) {
  levels(data_clean$xing_bie)
} else {
  unique(na.omit(as.character(data_clean$xing_bie)))
}

# 关键修复：用 ^keyword$ 做整串匹配，而不是子串匹配
find_gender <- function(keyword) {
  idx <- which(grepl(paste0("^", keyword, "$"), gender_levels, ignore.case = TRUE))
  if (length(idx) > 0) gender_levels[idx[1]] else NA_character_
}

female_label <- find_gender("female")
male_label   <- find_gender("male")

# 双保险：若没匹配到、或两者相同，则“男 = 非女的那一类”
if (is.na(female_label) || is.na(male_label) || identical(female_label, male_label)) {
  female_label <- gender_levels[grepl("female", gender_levels, ignore.case = TRUE)][1]
  male_label   <- setdiff(gender_levels, female_label)[1]
}

cat(sprintf("性别 — 女: %s | 男: %s\n\n", female_label, male_label))

# =============================================================================
# 2. 结局配置
# =============================================================================
diet_score_vars <- c("healthy_diet_score", "unhealthy_diet_score")

outcome_cfg <- list(
  list(var = "obese",             label = "BMI_Obesity",         desc = "BMI肥胖(>=30)"),
  list(var = "yao_wei_binary",    label = "WC_AbdominalObesity", desc = "腰围腹型肥胖"),
  list(var = "yao_tun_bi_binary", label = "WHR_CentralObesity",  desc = "腰臀比中心型肥胖"),
  list(var = "yao_gao_bi_binary", label = "WHtR_Increased",      desc = "腰高比(>=0.5)")
)

# =============================================================================
# 3. 核心模型函数（数据已按性别分层，公式中不含 xing_bie —— 本来就正确）
# =============================================================================
run_logit <- function(outcome_var, outcome_label, outcome_desc,
                      gender_label, gender_name) {

  dat <- data_clean %>%
    filter(as.character(xing_bie) == gender_label) %>%
    filter(!is.na(healthy_diet_score), !is.na(unhealthy_diet_score), !is.na(.data[[outcome_var]]))

  n_evt <- sum(dat[[outcome_var]] == 1, na.rm = TRUE)
  cat(sprintf("  [%s | %s] n=%d 事件数=%d\n", outcome_desc, gender_name, nrow(dat), n_evt))

  if (nrow(dat) < 10 || length(unique(dat[[outcome_var]])) < 2) {
    cat("    跳过：数据不足\n")
    return(list(results = NULL))
  }

  # 已分层，公式只放饮食评分 + 年龄，不再放 xing_bie
  fml <- as.formula(paste0(outcome_var,
    " ~ healthy_diet_score + unhealthy_diet_score + nian_ling"
  ))

  model <- tryCatch(glm(fml, data = dat, family = binomial()), error = function(e) NULL)
  if (is.null(model)) return(list(results = NULL))

  res <- tidy(model, exponentiate = TRUE, conf.int = TRUE) %>%
    filter(term %in% diet_score_vars) %>%
    select(term, OR = estimate, conf.low, conf.high, p.value) %>%
    mutate(outcome = outcome_label, gender = gender_name)

  list(results = res)
}

# =============================================================================
# 4. 批量运行
# =============================================================================
all_res <- list()

for (cfg in outcome_cfg) {
  cat("\n=====", cfg$desc, "=====\n")
  f <- run_logit(cfg$var, cfg$label, cfg$desc, female_label, "female")
  m <- run_logit(cfg$var, cfg$label, cfg$desc, male_label,   "male")
  all_res[[cfg$label]] <- bind_rows(f$results, m$results)
}

# =============================================================================
# 5. 输出结果
# =============================================================================
final <- bind_rows(all_res)
write_csv(final, here("03_results/tables/logistic_by_gender_fixed.csv"))

cat("\n✅ 完成：性别标签已修正，男女现在是不同子集，结果应真正不同。\n")
print(final)
