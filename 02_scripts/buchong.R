# =========================================================
# 最终版 · 从RDS读取 · 四指标分组基线表
# =========================================================
rm(list = ls())
gc()

library(tidyverse)
library(here)
set.seed(123)

data_clean <- readRDS(here("01_data/processed/data_clean.rds"))

data_clean <- data_clean %>%
  mutate(across(c(
    nian_ling, x738shou_ru, x6138jiao_yu, x1160shui_mian,
    bmi, yao_wei, yao_gao_bi, yao_tun_bi,
    healthy_diet_score, unhealthy_diet_score
  ), as.numeric))

# ====================== 工具函数 ======================
mean_sd <- function(x) {
  x <- na.omit(as.numeric(x))
  if (length(x) == 0) return("NA")
  paste0(round(mean(x), 2), "±", round(sd(x), 2))
}

n_pct <- function(x, val) {
  total <- sum(!is.na(x))
  if (total == 0) return("NA")
  cnt <- sum(x == val, na.rm = TRUE)
  pct <- round(100 * cnt / total, 1)
  paste0(cnt, " (", pct, "%)")
}

# ====================== 核心建表函数 ======================
make_group_table <- function(data, group_var) {
  data_with_total <- data %>% mutate(.group = "Total")
  data_grouped    <- data %>% mutate(.group = as.character(.data[[group_var]]))
  combined        <- bind_rows(data_with_total, data_grouped) %>%
    filter(!is.na(.group))

  combined %>%
    group_by(.group) %>%
    summarise(
      n                      = n(),
      Age_mean_sd            = mean_sd(nian_ling),
      Female_n_pct           = n_pct(xing_bie, "Female"),
      Education_mean_sd      = mean_sd(x6138jiao_yu),
      Income_lt18k           = n_pct(as.character(x738shou_ru), "1"),
      Income_18k_30k         = n_pct(as.character(x738shou_ru), "2"),
      Income_31k_51k         = n_pct(as.character(x738shou_ru), "3"),
      Income_52k_100k        = n_pct(as.character(x738shou_ru), "4"),
      Income_gt100k          = n_pct(as.character(x738shou_ru), "5"),
      Sleep_mean_sd          = mean_sd(x1160shui_mian),
      BMI_mean_sd            = mean_sd(bmi),
      Waist_mean_sd          = mean_sd(yao_wei),
      WHtR_mean_sd           = mean_sd(yao_gao_bi),
      WHR_mean_sd            = mean_sd(yao_tun_bi),
      Healthy_diet_mean_sd   = mean_sd(healthy_diet_score),
      Unhealthy_diet_mean_sd = mean_sd(unhealthy_diet_score),
      Never_smoking          = n_pct(x20116chou_yan, "No"),
      CurrentPrev_smoking    = n_pct(x20116chou_yan, "Yes"),
      .groups = "drop"
    ) %>%
    rename(Group = .group)
}

# ====================== 生成四张表 ======================
dir.create(here("03_results/tables"), recursive = TRUE, showWarnings = FALSE)

table_bmi   <- make_group_table(data_clean, "bmi_category")
table_waist <- make_group_table(data_clean, "yao_wei_category")
table_whtr  <- make_group_table(data_clean, "yao_gao_bi_category")
table_whr   <- make_group_table(data_clean, "yao_tun_bi_category")

write.csv(table_bmi,   here("03_results/tables/Table_BMI_groups.csv"),   row.names = FALSE)
write.csv(table_waist, here("03_results/tables/Table_Waist_groups.csv"), row.names = FALSE)
write.csv(table_whtr,  here("03_results/tables/Table_WHtR_groups.csv"),  row.names = FALSE)
write.csv(table_whr,   here("03_results/tables/Table_WHR_groups.csv"),   row.names = FALSE)

cat("✅ 四张分组基线表已生成！\n")
cat("📁 Table_BMI_groups.csv\n")
cat("📁 Table_Waist_groups.csv\n")
cat("📁 Table_WHtR_groups.csv\n")
cat("📁 Table_WHR_groups.csv\n")