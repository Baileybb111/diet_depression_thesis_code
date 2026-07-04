# =============================================================================
# 高级分析（仅RF+XGBoost）| 结局：BMI
# 完全兼容旧版R，无 all_of 错误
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

# 固定变量名
outcome <- "bmi"
age_var <- "nian_ling"
gender_var <- "xing_bie"

# 饮食变量
diet_vars <- variable_lists$diet
diet_vars <- diet_vars[diet_vars %in% colnames(data_clean)]

# 合并要使用的列
use_cols <- c(outcome, age_var, gender_var, diet_vars)

# 基础R取列，完全不触发tidyverse错误
model_data <- data_clean[, use_cols]
model_data <- model_data[complete.cases(model_data), ]

# 性别转数值
model_data[[gender_var]] <- as.numeric(as.factor(model_data[[gender_var]]))

# =============================================================================
# 随机森林
# =============================================================================
cat("正在运行随机森林...\n")
x_rf <- model_data[, colnames(model_data) != outcome]
y_rf <- model_data[[outcome]]

rf_model <- randomForest(
  x = x_rf,
  y = y_rf,
  ntree = 200,
  importance = TRUE
)

imp_rf <- importance(rf_model)
write.csv(imp_rf, "03_results/tables/rf_bmi.csv", row.names=TRUE)

# =============================================================================
# XGBoost
# =============================================================================
cat("正在运行XGBoost...\n")
x_xgb <- as.matrix(x_rf)
y_xgb <- y_rf

idx <- createDataPartition(y_xgb, p=0.8, list=FALSE)
dtrain <- xgb.DMatrix(x_xgb[idx, ], label=y_xgb[idx])
dtest  <- xgb.DMatrix(x_xgb[-idx, ], label=y_xgb[-idx])

params <- list(
  objective = "reg:squarederror",
  eta = 0.1,
  max_depth = 6,
  subsample = 0.8,
  colsample_bytree = 0.8
)

xgb_model <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = 100,
  watchlist = list(test = dtest),
  early_stopping_rounds = 10,
  verbose = 0
)

imp_xgb <- xgb.importance(model=xgb_model)
write.csv(imp_xgb, "03_results/tables/xgb_bmi.csv", row.names=FALSE)

cat("✅ BMI 分析全部完成！\n")