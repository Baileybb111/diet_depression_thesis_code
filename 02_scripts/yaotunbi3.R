# =============================================================================
# 腰臀比 yao_tun_bi 、
# =============================================================================
rm(list=ls())
gc()

library(caret)
library(randomForest)
library(xgboost)
library(data.table)

set.seed(123)

# 加载数据
data_clean <- readRDS("01_data/processed/data_clean.rds")
variable_lists <- readRDS("03_results/tables/variable_lists.rds")

outcome <- "yao_tun_bi"
age_var <- "nian_ling"
gender_var <- "xing_bie"

diet_vars <- variable_lists$diet
diet_vars <- diet_vars[diet_vars %in% colnames(data_clean)]
use_cols <- c(outcome, age_var, gender_var, diet_vars)

model_data <- data_clean[, use_cols]
model_data <- model_data[complete.cases(model_data), ]
model_data[[gender_var]] <- as.numeric(as.factor(model_data[[gender_var]]))

# ---------------------------
# 随机森林
# ---------------------------
x_rf <- model_data[, colnames(model_data) != outcome]
y_rf <- model_data[[outcome]]

rf_model <- randomForest(
  x = x_rf,
  y = y_rf,
  ntree = 100,
  importance = TRUE
)

write.csv(
  importance(rf_model),
  "03_results/tables/rf_yao_tun_bi.csv",
  row.names = TRUE
)

# ---------------------------
# XGBoost —— 修复版，不报错
# ---------------------------
x_xgb <- as.matrix(x_rf)
y_xgb <- y_rf

idx <- createDataPartition(y_xgb, p=0.8, list=FALSE)
dtrain <- xgb.DMatrix(x_xgb[idx, ], label = y_xgb[idx])

# 关闭提前停止，避免模型报错
xgb_model <- xgb.train(
  params = list(
    objective = "reg:squarederror",
    eta = 0.1,
    max_depth = 3
  ),
  data = dtrain,
  nrounds = 30,
  verbose = 0
)

# 提取重要性
imp <- xgb.importance(model = xgb_model)
write.csv(
  imp,
  "03_results/tables/xgb_yao_tun_bi.csv",
  row.names = FALSE
)

cat("✅ 腰臀比 全部完成！\n")