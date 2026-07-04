# =================================================================
# 2×2 敏感性分析 R 脚本 —— 完整可运行 · 已修复作用域BUG
# 框架：完整案例 (CC) vs MICE 多重插补 × 极简模型 vs 全调整模型
# 结局变量：bmi / yao_tun_bi / yao_wei / yao_gao_bi
# 输出：sensitivity_results/ 目录下 16 个 CSV（4 结局 × 4 对比组）
# =================================================================

# ──────────────────────────────────────────────────────────────────
# 0. 依赖包
# ──────────────────────────────────────────────────────────────────
library(mice)    # 多重插补 & Rubin's Rules pooling
library(broom)   # tidy() 整洁化 lm 输出

# ──────────────────────────────────────────────────────────────────
# 1. 用户参数
# ──────────────────────────────────────────────────────────────────
outcome_vars <- c("bmi", "yao_tun_bi", "yao_wei", "yao_gao_bi")
diet_vars    <- c("healthy_diet_score", "unhealthy_diet_score")

AGE_VAR <- "nian_ling"   
SEX_VAR <- "xing_bie"   

base_covs  <- c(AGE_VAR, SEX_VAR)        # 极简模型：仅年龄 + 性别

extra_covs <- c(
  "yin_shi_bian_hua",   # 饮食变化
  "yan",                # 饮酒
  "x20116chou_yan",     # 吸烟
  "x738shou_ru",        # 收入
  "x6138jiao_yu",        # 教育
  "x1160shui_mian"      # 睡眠
)
full_covs <- c(base_covs, extra_covs)     # 全调整模型：基础 + 额外协变量

MICE_M    <- 5L      # 想快就用 5，想稳就用 20
MICE_SEED <- 2024L  

# ──────────────────────────────────────────────────────────────────
# 2. 数据检查与子集提取
# ──────────────────────────────────────────────────────────────────
all_vars <- unique(c(outcome_vars, diet_vars, full_covs))

miss <- setdiff(all_vars, names(data_clean))
if (length(miss) > 0L)
  stop(
    "data_clean 中找不到以下变量：\n",
    paste(miss, collapse = ", ")
  )

data_sub <- data_clean[, all_vars, drop = FALSE]   
data_cc  <- na.omit(data_sub)                       

cat(sprintf(
  "原始 N = %d | 完整案例 N = %d | 整体缺失率 = %.1f%%\n",
  nrow(data_sub), nrow(data_cc),
  100 * (1 - nrow(data_cc) / nrow(data_sub))
))

# ──────────────────────────────────────────────────────────────────
# 3. MICE 多重插补
# ──────────────────────────────────────────────────────────────────
set.seed(MICE_SEED)
message("开始 MICE 插补 (m = ", MICE_M, ")，请稍候...")
imp <- mice(data_sub, m = MICE_M, seed = MICE_SEED, printFlag = FALSE)
message("MICE 插补完成 ✓")

# ──────────────────────────────────────────────────────────────────
# 4. 核心函数 —— 已全部修复
# ──────────────────────────────────────────────────────────────────

# ── 4a. 完整案例线性回归
lm_cc_coef <- function(dat, outcome, xvar, covs) {
  fml <- as.formula(
    paste0(outcome, " ~ ", xvar, " + ", paste(covs, collapse = " + "))
  )
  fit <- lm(fml, data = dat)
  tb  <- broom::tidy(fit, conf.int = TRUE)
  row <- tb[tb$term == xvar, , drop = FALSE]
  data.frame(
    estimate  = row$estimate,
    conf.low  = row$conf.low,
    conf.high = row$conf.high,
    p.value   = row$p.value,
    n_model   = nobs(fit),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

# ── 4b. MICE 线性回归 —— ✅ 已修复：不再用 with()，彻底解决 bmi 找不到
lm_mice_coef <- function(mids_obj, outcome, xvar, covs) {
  fml <- as.formula(
    paste0(outcome, " ~ ", xvar, " + ", paste(covs, collapse = " + "))
  )

  # 核心修复：逐个插补集 + 显式 data=
  fits <- lapply(seq_len(mids_obj$m), function(i) {
    lm(fml, data = mice::complete(mids_obj, i))
  })

  pooled <- pool(fits)
  tb     <- summary(pooled, conf.int = TRUE)
  row    <- tb[tb$term == xvar, , drop = FALSE]

  pct <- grep("%", names(row), value = TRUE)
  if (length(pct) < 2L)
    stop("CI 列获取失败")

  data.frame(
    estimate  = row$estimate,
    conf.low  = row[[pct[1]]],
    conf.high = row[[pct[2]]],
    p.value   = row$p.value,
    n_model   = nrow(mice::complete(mids_obj, 1L)),
    row.names = NULL,
    stringsAsFactors = FALSE
  )
}

# ── 4c. 切片合并
slice_arm <- function(df, mdl, dtype, pfx) {
  keep <- c("diet_var", "estimate", "conf.low", "conf.high", "p.value", "n_model")
  s    <- df[df$model == mdl & df$data_type == dtype, keep, drop = FALSE]
  names(s)[2:6] <- paste0(pfx, c("_Beta", "_CI95L", "_CI95H", "_P", "_N"))
  s
}

# ──────────────────────────────────────────────────────────────────
# 5. 主循环：4 结局 × 4 组 = 16 个 CSV
# ──────────────────────────────────────────────────────────────────
dir.create("sensitivity_results", showWarnings = FALSE)

for (outcome in outcome_vars) {
  message("\n▶ 结局变量：", outcome)
  rows <- list()

  for (diet in diet_vars) {
    r_min_cc <- lm_cc_coef  (data_cc, outcome, diet, base_covs)
    r_min_mi <- lm_mice_coef(imp,     outcome, diet, base_covs)
    r_ful_cc <- lm_cc_coef  (data_cc, outcome, diet, full_covs)
    r_ful_mi <- lm_mice_coef(imp,     outcome, diet, full_covs)

    r_min_cc$diet_var <- diet;  r_min_cc$model <- "minimal";  r_min_cc$data_type <- "CC"
    r_min_mi$diet_var <- diet;  r_min_mi$model <- "minimal";  r_min_mi$data_type <- "MICE"
    r_ful_cc$diet_var <- diet;  r_ful_cc$model <- "full";     r_ful_cc$data_type <- "CC"
    r_ful_mi$diet_var <- diet;  r_ful_mi$model <- "full";     r_ful_mi$data_type <- "MICE"

    rows <- c(rows, list(r_min_cc, r_min_mi, r_ful_cc, r_ful_mi))
  }

  df <- do.call(rbind, rows)
  rownames(df) <- NULL

  emit <- function(tbl, tag) {
    tbl$outcome    <- outcome
    tbl$comparison <- tag
    fname <- file.path("sensitivity_results", paste0(outcome, "_", tag, ".csv"))
    write.csv(tbl, fname, row.names = FALSE)
    message("  → ", basename(fname))
  }

  # G1：极简模型 | CC vs MICE
  emit(
    merge(
      slice_arm(df, "minimal", "CC",   "CC"),
      slice_arm(df, "minimal", "MICE", "MICE"),
      by = "diet_var"
    ),
    "G1_Minimal_CC_vs_MICE"
  )

  # G2：全调整 | CC vs MICE
  emit(
    merge(
      slice_arm(df, "full", "CC",   "CC"),
      slice_arm(df, "full", "MICE", "MICE"),
      by = "diet_var"
    ),
    "G2_Full_CC_vs_MICE"
  )

  # G3：CC | 极简 vs 全调整
  emit(
    merge(
      slice_arm(df, "minimal", "CC", "Minimal"),
      slice_arm(df, "full",    "CC", "Full"),
      by = "diet_var"
    ),
    "G3_CC_Minimal_vs_Full"
  )

  # G4：MICE | 极简 vs 全调整
  emit(
    merge(
      slice_arm(df, "minimal", "MICE", "Minimal"),
      slice_arm(df, "full",    "MICE", "Full"),
      by = "diet_var"
    ),
    "G4_MICE_Minimal_vs_Full"
  )
}

message(
  "\n✅ 全部完成！共 ", length(outcome_vars) * 4L,
  " 个 CSV 文件保存于 sensitivity_results/ 目录"
)