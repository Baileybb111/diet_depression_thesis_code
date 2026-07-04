# =============================================================================
# Clinical Nutrition style forest plot
# Output: vector PDF + SVG
# =============================================================================

library(tidyverse)

# ---- Data --------------------------------------------------------------------
results <- tribble(
  ~term,                   ~OR,   ~lo,   ~hi,   ~p,          ~outcome,              ~gender,
  "healthy_diet_score",   0.710, 0.660, 0.764, 3.35e-20, "BMI Obesity",          "Female",
  "unhealthy_diet_score", 1.530, 1.450, 1.610, 1.19e-50, "BMI Obesity",          "Female",
  "healthy_diet_score",   0.640, 0.594, 0.688, 6.67e-33, "BMI Obesity",          "Male",
  "unhealthy_diet_score", 1.470, 1.390, 1.550, 3.27e-42, "BMI Obesity",          "Male",
  "healthy_diet_score",   0.698, 0.657, 0.741, 7.03e-32, "WC Abdominal Obesity", "Female",
  "unhealthy_diet_score", 1.460, 1.390, 1.530, 8.73e-58, "WC Abdominal Obesity", "Female",
  "healthy_diet_score",   0.605, 0.565, 0.648, 7.20e-46, "WC Abdominal Obesity", "Male",
  "unhealthy_diet_score", 1.430, 1.360, 1.510, 3.40e-41, "WC Abdominal Obesity", "Male",
  "healthy_diet_score",   0.779, 0.734, 0.825, 4.35e-17, "WHR Central Obesity",  "Female",
  "unhealthy_diet_score", 1.270, 1.210, 1.330, 7.26e-25, "WHR Central Obesity",  "Female",
  "healthy_diet_score",   0.673, 0.634, 0.714, 8.99e-39, "WHR Central Obesity",  "Male",
  "unhealthy_diet_score", 1.260, 1.200, 1.320, 1.23e-20, "WHR Central Obesity",  "Male",
  "healthy_diet_score",   0.698, 0.661, 0.737, 3.97e-38, "WHtR Increased",       "Female",
  "unhealthy_diet_score", 1.410, 1.360, 1.480, 4.83e-57, "WHtR Increased",       "Female",
  "healthy_diet_score",   0.638, 0.600, 0.678, 8.71e-48, "WHtR Increased",       "Male",
  "unhealthy_diet_score", 1.290, 1.230, 1.350, 1.81e-24, "WHtR Increased",       "Male"
)

# ---- Display settings --------------------------------------------------------
outcome_levels <- c(
  "BMI Obesity",
  "WC Abdominal Obesity",
  "WHR Central Obesity",
  "WHtR Increased"
)

diet_levels <- c("Healthy Diet Score", "Unhealthy Diet Score")

plot_min <- 0.50
plot_max <- 1.75
axis_breaks <- c(0.50, 0.75, 1.00, 1.25, 1.75)

female_left <- 43
female_right <- 56
male_left <- 72
male_right <- 85

map_to_panel <- function(x, left, right) {
  left + (x - plot_min) / (plot_max - plot_min) * (right - left)
}

fmt_or <- function(or, lo, hi) {
  sprintf("%.2f (%.2f, %.2f)", or, lo, hi)
}

# ---- Shape data into publication-style rows ----------------------------------
plot_data <- results |>
  mutate(
    outcome = factor(outcome, levels = outcome_levels),
    diet = case_when(
      term == "healthy_diet_score" ~ "Healthy Diet Score",
      term == "unhealthy_diet_score" ~ "Unhealthy Diet Score",
      TRUE ~ term
    ),
    diet = factor(diet, levels = diet_levels),
    gender = factor(gender, levels = c("Female", "Male")),
    estimate = fmt_or(OR, lo, hi),
    y_base = (as.integer(outcome) - 1) * 2.7,
    y_offset = if_else(diet == "Healthy Diet Score", 0, 0.95),
    y = max(y_base + y_offset) + 1 - (y_base + y_offset),
    panel_left = if_else(gender == "Female", female_left, male_left),
    panel_right = if_else(gender == "Female", female_right, male_right),
    x = map_to_panel(OR, panel_left, panel_right),
    xmin = map_to_panel(lo, panel_left, panel_right),
    xmax = map_to_panel(hi, panel_left, panel_right),
    color = if_else(gender == "Female", "#E85D75", "#2D9CDB")
  )

label_data <- plot_data |>
  select(outcome, diet, y) |>
  distinct() |>
  mutate(
    outcome_label = if_else(diet == "Healthy Diet Score", as.character(outcome), ""),
    diet_label = as.character(diet)
  )

or_text <- plot_data |>
  mutate(x_text = if_else(gender == "Female", 60, 89))

axis_data <- crossing(
  gender = factor(c("Female", "Male"), levels = c("Female", "Male")),
  value = axis_breaks
) |>
  mutate(
    panel_left = if_else(gender == "Female", female_left, male_left),
    panel_right = if_else(gender == "Female", female_right, male_right),
    x = map_to_panel(value, panel_left, panel_right),
    label = if_else(value == 1, "1", sprintf("%.2g", value))
  )

panel_guides <- tibble(
  gender = c("Female", "Male"),
  panel_left = c(female_left, male_left),
  panel_right = c(female_right, male_right),
  ref = map_to_panel(1, panel_left, panel_right)
)

y_min <- min(plot_data$y) - 0.85
y_max <- max(plot_data$y) + 1.9
axis_y <- y_min + 0.25

# ---- Plot --------------------------------------------------------------------
clinical_forest <- ggplot() +
  geom_segment(
    data = panel_guides,
    aes(x = ref, xend = ref, y = min(plot_data$y) - 0.1, yend = max(plot_data$y) + 0.9),
    linewidth = 0.35,
    color = "black"
  ) +
  geom_segment(
    data = plot_data,
    aes(x = xmin, xend = xmax, y = y, yend = y, color = color),
    linewidth = 0.35,
    show.legend = FALSE
  ) +
  geom_point(
    data = plot_data,
    aes(x = x, y = y, color = color),
    shape = 15,
    size = 1.5,
    show.legend = FALSE
  ) +
  geom_text(
    data = label_data,
    aes(x = 2, y = y, label = outcome_label),
    hjust = 0,
    size = 3.25,
    family = "Arial"
  ) +
  geom_text(
    data = label_data,
    aes(x = 24, y = y, label = diet_label),
    hjust = 0,
    size = 3.05,
    family = "Arial"
  ) +
  geom_text(
    data = or_text,
    aes(x = x_text, y = y, label = estimate),
    hjust = 0,
    size = 3.05,
    family = "Arial"
  ) +
  geom_segment(
    data = panel_guides,
    aes(x = panel_left, xend = panel_right, y = axis_y, yend = axis_y),
    linewidth = 0.4,
    color = "black"
  ) +
  geom_segment(
    data = axis_data,
    aes(x = x, xend = x, y = axis_y, yend = axis_y + 0.18),
    linewidth = 0.35,
    color = "black"
  ) +
  geom_text(
    data = axis_data,
    aes(x = x, y = axis_y - 0.18, label = label),
    vjust = 1,
    size = 2.9,
    fontface = "bold",
    family = "Arial"
  ) +
  annotate("text", x = 2, y = y_max - 0.35, label = "Outcome", hjust = 0,
           size = 3.35, fontface = "bold", family = "Arial") +
  annotate("text", x = 24, y = y_max - 0.35, label = "Diet score", hjust = 0,
           size = 3.35, fontface = "bold", family = "Arial") +
  annotate("text", x = mean(c(female_left, female_right)), y = y_max,
           label = "Women", hjust = 0.5, size = 3.35,
           fontface = "bold", family = "Arial") +
  annotate("text", x = 60, y = y_max - 0.35, label = "OR (95% CI)", hjust = 0,
           size = 3.35, fontface = "bold", family = "Arial") +
  annotate("text", x = mean(c(male_left, male_right)), y = y_max,
           label = "Men", hjust = 0.5, size = 3.35,
           fontface = "bold", family = "Arial") +
  annotate("text", x = 89, y = y_max - 0.35, label = "OR (95% CI)", hjust = 0,
           size = 3.35, fontface = "bold", family = "Arial") +
  annotate("text", x = mean(c(female_left, female_right)), y = axis_y - 0.85,
           label = "OR (95% CI)", hjust = 0.5, size = 3.2,
           fontface = "bold", family = "Arial") +
  annotate("text", x = mean(c(male_left, male_right)), y = axis_y - 0.85,
           label = "OR (95% CI)", hjust = 0.5, size = 3.2,
           fontface = "bold", family = "Arial") +
  annotate("segment", x = 1.5, xend = 98, y = y_max - 0.75, yend = y_max - 0.75,
           linewidth = 0.35) +
  annotate("segment", x = 1.5, xend = 98, y = axis_y + 0.3, yend = axis_y + 0.3,
           linewidth = 0.35) +
  scale_color_identity() +
  coord_cartesian(xlim = c(0, 100), ylim = c(y_min - 1.0, y_max + 0.35), clip = "off") +
  theme_void(base_family = "Arial") +
  theme(
    plot.margin = margin(8, 8, 8, 8),
    plot.background = element_rect(fill = "white", color = NA)
  )

# ---- Save vector files --------------------------------------------------------
ggsave(
  filename = "clinical_nutrition_forest.pdf",
  plot = clinical_forest,
  width = 11,
  height = 4.8,
  device = cairo_pdf,
  bg = "white"
)

svg(
  filename = "clinical_nutrition_forest.svg",
  width = 11,
  height = 4.8,
  family = "Arial",
  bg = "white"
)
print(clinical_forest)
dev.off()

clinical_forest
