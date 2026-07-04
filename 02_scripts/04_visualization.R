# =============================================================================
# 数据可视化脚本
# 项目: LHB-Diet-BMI-Brain-2025
# 创建日期: 2025-11-30
# =============================================================================

rm(list = ls())
gc()

library(tidyverse)
library(here)
library(patchwork)
library(ggpubr)
library(corrplot)
library(RColorBrewer)
library(tidyverse)  

set.seed(123)

# ===================== 自动循环 4 个指标 =====================
outcome_pairs <- list(
  c("bmi",        "bmi_category"),
  c("yao_wei",    "yao_wei_category"),
  c("yao_gao_bi",    "yao_gao_bi_category"),
  c("yao_tun_bi", "yao_tun_bi_category")
)

for (pair in outcome_pairs) {
  CONT_VAR <- pair[1]
  CAT_VAR  <- pair[2]
  
  cat("\n\n===========================================================\n")
  cat(" 正在绘图：", CONT_VAR, " | ", CAT_VAR, "\n")
  cat("===========================================================\n\n")
  
  # ===================== 以下完全是你原来的代码，一字未改 =====================
  
  cat("=== 开始数据可视化 ===\n\n")
  
  # 加载数据
  cat("=== 加载数据 ===\n")
  data_clean <- readRDS(here("01_data", "processed", "data_clean.rds"))
  variable_lists <- readRDS(here("03_results", "tables", "variable_lists.rds"))
  
  # 确保数据加载成功
  if (is.null(data_clean) || is.null(variable_lists)) {
    stop("数据加载失败，请检查文件路径和数据文件是否存在。")
  }
  
  # 确保 gender 列存在
  data_clean <- data_clean %>%
    mutate(gender = xing_bie)  # 将 xing_bie 映射为 gender
  
  # 创建图形输出目录
  cat("=== 创建图形输出目录 ===\n")
  dir.create(
    here("03_results", "figures"),
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # 设置Nature期刊风格主题
  theme_nature <- function() {
    theme_classic() +
      theme(
        text = element_text(size = 12, family = "sans"), # 替换为 "sans"
        axis.title = element_text(size = 12, face = "bold"),
        axis.text = element_text(size = 10, color = "black"),
        legend.title = element_text(size = 11, face = "bold"),
        legend.text = element_text(size = 10),
        plot.title = element_text(size = 13, face = "bold", hjust = 0.5),
        panel.grid.major = element_line(color = "gray90", size = 0.2),
        strip.background = element_rect(fill = "gray95", color = "black"),
        strip.text = element_text(size = 11, face = "bold")
      )
  }
  
  #图2: 分布特征 —— 自动替换为当前指标
  data_clean <- data_clean %>%
    mutate(
      gender = case_when(
        xing_bie == 0 ~ "Female",
        xing_bie == 1 ~ "Male",
        TRUE ~ as.character(xing_bie)
      )
    )
  
  p2a <- ggplot(data_clean, aes(x = .data[[CONT_VAR]])) +
    geom_histogram(
      aes(y = after_stat(density)),
      bins = 50,
      fill = "steelblue",
      color = "black",
      alpha = 0.7
    ) +
    geom_density(color = "red", size = 1) +
    labs(x = CONT_VAR, y = "密度", title = paste0(CONT_VAR, " 总体分布")) +
    theme_minimal()
  
  p2b <- ggplot(data_clean, aes(x = .data[[CONT_VAR]], fill = gender)) +
    geom_density(alpha = 0.6) +
    scale_fill_manual(values = c("Female" = "#FF6B6B", "Male" = "#4ECDC4")) +
    labs(x = CONT_VAR, y = "密度", title = paste0(CONT_VAR, " 按性别分布"), fill = "性别") +
    theme_minimal()
  
  p2c <- ggplot(data_clean, aes(x = .data[[CAT_VAR]], y = .data[[CONT_VAR]], fill = .data[[CAT_VAR]])) +
    geom_boxplot(alpha = 0.7, outlier.shape = 21, outlier.alpha = 0.3) +
    scale_fill_brewer(palette = "Set2") +
    labs(x = CAT_VAR, y = CONT_VAR, title = paste0(CONT_VAR, " 按分类分布")) +
    theme_minimal() +
    theme(legend.position = "none")
  
  p2_combined <- (p2a | p2b) / p2c +
    plot_annotation(
      tag_levels = "A",
      title = paste0("图2: ", CONT_VAR, " 分布特征"),
      theme = theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
    )
  
  ggsave(
    here("03_results", "figures", paste0("fig2_", CONT_VAR, "_distribution.png")),
    p2_combined,
    width = 12,
    height = 10,
    dpi = 300
  )
  
  # =============================================================================
  # 图3: 饮食变量相关性热图 —— 只跑一次
  # =============================================================================
  if(CONT_VAR == "bmi"){
    cat("【图3: 饮食变量相关性热图】\n")
    
    diet_data <- data_clean[, variable_lists$diet]
    diet_data <- diet_data[, sapply(diet_data, is.numeric)]
    
    if (ncol(diet_data) == 0) {
      stop("饮食变量中没有数值型列，请检查数据。")
    }
    
    cor_matrix <- cor(
      diet_data,
      use = "pairwise.complete.obs",
      method = "spearman"
    )
    
    pdf(
      here("03_results", "figures", "fig3_diet_correlation_heatmap.pdf"),
      width = 10,
      height = 10
    )
    corrplot(
      cor_matrix,
      method = "color",
      type = "upper",
      tl.col = "black",
      tl.srt = 45,
      tl.cex = 0.8,
      col = colorRampPalette(c("#6D9EC1", "white", "#E46726"))(200),
      addCoef.col = "black",
      number.cex = 0.6,
      title = "图3: 饮食变量相关性矩阵",
      mar = c(0, 0, 2, 0)
    )
    dev.off()
    
    png(
      here("03_results", "figures", "fig3_diet_correlation_heatmap.png"),
      width = 10,
      height = 10,
      units = "in",
      res = 300
    )
    corrplot(
      cor_matrix,
      method = "color",
      type = "upper",
      tl.col = "black",
      tl.srt = 45,
      tl.cex = 0.8,
      col = colorRampPalette(c("#6D9EC1", "white", "#E46726"))(200),
      addCoef.col = "black",
      number.cex = 0.6,
      title = "图3: 饮食变量相关性矩阵",
      mar = c(0, 0, 2, 0)
    )
    dev.off()
    
    cat("✓ 图3已保存\n\n")
  }
  
  # =============================================================================
  # 图4: 饮食得分与结局散点图
  # =============================================================================
  
  cat("【图4: 饮食得分与", CONT_VAR, "散点图】\n", sep = "")
  
  p4a <- ggplot(data_clean, aes(x = healthy_diet_score, y = .data[[CONT_VAR]])) +
    geom_point(alpha = 0.1, color = "steelblue") +
    geom_smooth(
      method = "lm",
      color = "red",
      se = TRUE,
      fill = "pink",
      alpha = 0.3
    ) +
    stat_cor(
      method = "spearman",
      label.x.npc = 0.1,
      label.y.npc = 0.95,
      size = 4
    ) +
    labs(x = "健康饮食得分", y = CONT_VAR, title = paste0("健康饮食得分与", CONT_VAR)) +
    theme_nature()
  
  p4b <- ggplot(data_clean, aes(x = unhealthy_diet_score, y = .data[[CONT_VAR]])) +
    geom_point(alpha = 0.1, color = "coral") +
    geom_smooth(
      method = "lm",
      color = "darkred",
      se = TRUE,
      fill = "pink",
      alpha = 0.3
    ) +
    stat_cor(
      method = "spearman",
      label.x.npc = 0.1,
      label.y.npc = 0.95,
      size = 4
    ) +
    labs(x = "不健康饮食得分", y = CONT_VAR, title = paste0("不健康饮食得分与", CONT_VAR)) +
    theme_nature()
  
  p4_combined <- p4a | p4b
  p4_combined <- p4_combined +
    plot_annotation(
      tag_levels = "A",
      title = paste0("图4: 饮食得分与", CONT_VAR, " 的关系"),
      theme = theme(
        plot.title = element_text(size = 14, face = "bold", hjust = 0.5)
      )
    )
  
  ggsave(
    here("03_results", "figures", paste0("fig4_diet_scores_", CONT_VAR, "_scatter.pdf")),
    p4_combined,
    width = 14,
    height = 6,
    device = "pdf"
  )
  ggsave(
    here("03_results", "figures", paste0("fig4_diet_scores_", CONT_VAR, "_scatter.png")),
    p4_combined,
    width = 14,
    height = 6,
    dpi = 300
  )
  
  cat("✓ 图4已保存\n\n")
  
  # =============================================================================
  # 图5: 饮食得分按分类比较
  # =============================================================================
  
  cat("【图5: 饮食得分按", CAT_VAR, "分类比较】\n", sep = "")
  
  required_columns <- c(CAT_VAR, "healthy_diet_score", "unhealthy_diet_score")
  missing_columns <- setdiff(required_columns, colnames(data_clean))
  if (length(missing_columns) > 0) {
    stop("以下列在数据中不存在: ", paste(missing_columns, collapse = ", "))
  }
  
  diet_scores_long <- data_clean[, required_columns] %>%
    pivot_longer(
      cols = c("healthy_diet_score", "unhealthy_diet_score"),
      names_to = "score_type",
      values_to = "score"
    ) %>%
    mutate(
      score_type = case_when(
        score_type == "healthy_diet_score" ~ "健康饮食得分",
        score_type == "unhealthy_diet_score" ~ "不健康饮食得分",
        TRUE ~ score_type
      )
    )
  
  p5 <- ggplot(
    diet_scores_long,
    aes(x = .data[[CAT_VAR]], y = score, fill = score_type)
  ) +
    geom_boxplot(alpha = 0.7, outlier.shape = 21, outlier.alpha = 0.3) +
    scale_fill_manual(
      values = c("健康饮食得分" = "#2ECC71", "不健康饮食得分" = "#E74C3C")
    ) +
    stat_compare_means(
      aes(group = .data[[CAT_VAR]]),
      method = "kruskal.test",
      label = "p.format",
      label.y.npc = 0.95
    ) +
    facet_wrap(~score_type, scales = "free_y") +
    labs(
      x = CAT_VAR,
      y = "饮食得分",
      title = paste0("图5: 不同", CAT_VAR, " 的饮食得分比较"),
      fill = "得分类型"
    ) +
    theme_nature() +
    theme(legend.position = "bottom")
  
  ggsave(
    here("03_results", "figures", paste0("fig5_diet_scores_by_", CAT_VAR, ".pdf")),
    p5,
    width = 12,
    height = 6,
    device = "pdf"
  )
  ggsave(
    here("03_results", "figures", paste0("fig5_diet_scores_by_", CAT_VAR, ".png")),
    p5,
    width = 12,
    height = 6,
    dpi = 300
  )
  
  cat("✓ 图5已保存\n\n")
  
  # ===================== 你的原版代码结束 =====================
  
  cat("=== ", CONT_VAR, " 可视化完成! ===\n\n", sep = "")
}

# =============================================================================
# 最终总结
# =============================================================================
cat("\n🎉 全部 4 个指标可视化完成！\n")
cat("已生成：BMI / 腰围 / yaogaobi / 腰臀比 全套图表\n")

rm(list = ls())
gc()