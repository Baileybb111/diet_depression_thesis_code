
# Refined color journal style + vector export
# 修改版：删除每个小图下方 Quantile 行；标题居中；使用 BMI/WC/WHR/WHtR
# ============================================================

library(ggplot2)
library(dplyr)
library(patchwork)

# ---- 1. Read data -------------------------------------------------------------
data_dir <- "/Users/apple/Desktop/lhb_dietary_depression/03_results/tables"

bmi <- read.csv(file.path(data_dir, "bmi-quantile_regression_results.csv"))
yao_wei <- read.csv(file.path(data_dir, "yao_wei_quantile_regression_results.csv"))
yao_gao_bi <- read.csv(file.path(data_dir, "yao_gao_bi_quantile_regression_results.csv"))
yao_tun_bi <- read.csv(file.path(data_dir, "yao_tun_bi_quantile_regression_results.csv"))

bmi$outcome <- "(A) BMI"
yao_wei$outcome <- "(B) WC"
yao_tun_bi$outcome <- "(C) WHR"
yao_gao_bi$outcome <- "(D) WHtR"

df <- bind_rows(bmi, yao_wei, yao_tun_bi, yao_gao_bi)

# ---- 2. Prepare data ----------------------------------------------------------
df <- df %>%
  mutate(
    Diet = case_when(
      term == "healthy_diet_score" ~ "Healthy Diet Score",
      term == "unhealthy_diet_score" ~ "Unhealthy Diet Score",
      TRUE ~ term
    ),
    Diet = factor(
      Diet,
      levels = c("Healthy Diet Score", "Unhealthy Diet Score")
    ),
    quantile_pct = if_else(quantile <= 1, quantile * 100, quantile),
    quantile_pct = as.numeric(quantile_pct),
    outcome = factor(
      outcome,
      levels = c(
        "(A) BMI",
        "(B) WC",
        "(C) WHR",
        "(D) WHtR"
      )
    )
  )

# ---- 3. Refined color palette -------------------------------------------------
diet_color <- c(
  "Healthy Diet Score" = "#2F6DAE",
  "Unhealthy Diet Score" = "#B94A48"
)

diet_fill <- c(
  "Healthy Diet Score" = scales::alpha("#2F6DAE", 0.14),
  "Unhealthy Diet Score" = scales::alpha("#B94A48", 0.14)
)

diet_shape <- c(
  "Healthy Diet Score" = 16,
  "Unhealthy Diet Score" = 17
)

base_theme <- theme_classic(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 11.5, hjust = 0.5),
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 9.2, color = "black"),
    axis.line = element_line(color = "black", linewidth = 0.35),
    axis.ticks = element_line(color = "black", linewidth = 0.35),
    panel.grid.major.y = element_line(color = "grey88", linewidth = 0.25),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 9.2),
    legend.key.width = unit(1.35, "cm"),
    plot.margin = margin(7, 8, 7, 8)
  )

# ---- 4. Panel function --------------------------------------------------------
plot_panel <- function(data, panel_title, y_lab = expression("Regression coefficient ("*beta*")")) {
  ggplot(
    data,
    aes(
      x = quantile_pct,
      y = estimate,
      group = Diet,
      color = Diet,
      fill = Diet,
      shape = Diet
    )
  ) +
    geom_ribbon(
      aes(ymin = conf.low, ymax = conf.high),
      color = NA,
      alpha = 0.18
    ) +
    geom_hline(
      yintercept = 0,
      linetype = "dashed",
      color = "grey45",
      linewidth = 0.35
    ) +
    geom_line(linewidth = 0.72) +
    geom_point(
      size = 2.45,
      stroke = 0.35
    ) +
    scale_x_continuous(
      breaks = c(10, 25, 50, 75, 90),
      labels = c("10th", "25th", "50th", "75th", "90th"),
      limits = c(7, 93),
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    scale_color_manual(values = diet_color) +
    scale_fill_manual(values = diet_fill) +
    scale_shape_manual(values = diet_shape) +
    labs(
      title = panel_title,
      x = NULL,
      y = y_lab
    ) +
    base_theme
}

# ---- 5. Draw panels -----------------------------------------------------------
p_a <- plot_panel(
  data = df %>% filter(outcome == "(A) BMI"),
  panel_title = "(A) BMI"
)

p_b <- plot_panel(
  data = df %>% filter(outcome == "(B) WC"),
  panel_title = "(B) WC"
)

p_c <- plot_panel(
  data = df %>% filter(outcome == "(C) WHR"),
  panel_title = "(C) WHR"
)

p_d <- plot_panel(
  data = df %>% filter(outcome == "(D) WHtR"),
  panel_title = "(D) WHtR"
)

fig <- (p_a | p_b) / (p_c | p_d) +
  plot_layout(guides = "collect") +
  plot_annotation(
    theme = theme(
      plot.title = element_text(
        face = "bold",
        size = 13,
        hjust = 0
      ),
      plot.margin = margin(6, 8, 6, 8)
    )
  ) &
  theme(legend.position = "bottom")

if (interactive()) {
  print(fig)
}

# ---- 6. Save outputs ----------------------------------------------------------
output_dir <- "/Users/apple/Desktop/lhb_dietary_depression"

ggsave(
  filename = file.path(output_dir, "Figure3_quantile_regression.pdf"),
  plot = fig,
  width = 11,
  height = 8.5,
  bg = "white"
)

ggsave(
  filename = file.path(output_dir, "Figure3_quantile_regression.png"),
  plot = fig,
  width = 11,
  height = 8.5,
  dpi = 300,
  bg = "white"
)
