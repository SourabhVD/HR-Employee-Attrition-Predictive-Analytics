# 07_model_interpretation.R
# This script generates a detailed model comparison table and provides feature interpretation.

library(dplyr)
library(caret)
library(xgboost)
library(pROC)

cat("Loading test dataset and trained models...\n")
data <- read.csv("data/processed/test_engineered.csv")
data$Attrition <- factor(data$Attrition, levels = c("no", "yes"))
names(data) <- make.names(names(data))

lr_model <- readRDS("models/logistic_regression_model.rds")
rf_model <- readRDS("models/random_forest_model.rds")
xgb_model <- readRDS("models/xgboost_model.rds")

labels <- as.numeric(data$Attrition) - 1
dtest <- xgb.DMatrix(data = as.matrix(data %>% select(-Attrition)), label = labels)

# Using tuned optimal F1 thresholds
lr_threshold <- 0.55
rf_threshold <- 0.45
xgb_threshold <- 0.10

# Generate predictions
lr_pred_prob <- predict(lr_model, newdata = data, type = "prob")[,"yes"]
lr_pred_class <- factor(ifelse(lr_pred_prob > lr_threshold, "yes", "no"), levels = c("no", "yes"))

rf_pred_prob <- predict(rf_model, newdata = data, type = "prob")[,"yes"]
rf_pred_class <- factor(ifelse(rf_pred_prob > rf_threshold, "yes", "no"), levels = c("no", "yes"))

xgb_pred_prob <- predict(xgb_model, dtest)
xgb_pred_class <- factor(ifelse(xgb_pred_prob > xgb_threshold, "yes", "no"), levels = c("no", "yes"))

# Confusion Matrices
lr_cm <- confusionMatrix(lr_pred_class, data$Attrition, positive = "yes")
rf_cm <- confusionMatrix(rf_pred_class, data$Attrition, positive = "yes")
xgb_cm <- confusionMatrix(xgb_pred_class, data$Attrition, positive = "yes")

# AUC (Area Under ROC)
lr_roc <- roc(data$Attrition, lr_pred_prob, levels = c("no", "yes"), direction = "<", quiet = TRUE)
rf_roc <- roc(data$Attrition, rf_pred_prob, levels = c("no", "yes"), direction = "<", quiet = TRUE)
xgb_roc <- roc(data$Attrition, xgb_pred_prob, levels = c("no", "yes"), direction = "<", quiet = TRUE)

# Function to bundle metrics cleanly
get_metrics <- function(cm, auc_val, model_name) {
  acc <- cm$overall["Accuracy"]
  sens <- cm$byClass["Sensitivity"]
  spec <- cm$byClass["Specificity"]
  prec <- cm$byClass["Precision"]
  f1 <- cm$byClass["F1"]
  
  data.frame(
    Model = model_name,
    Accuracy = round(acc, 4),
    Sensitivity_Recall = round(sens, 4),
    Specificity = round(spec, 4),
    Precision = round(prec, 4),
    F1_Score = round(f1, 4),
    AUC = round(auc_val, 4)
  )
}

# Create the final comparison table
comparison_table <- rbind(
  get_metrics(lr_cm, auc(lr_roc), "Logistic Regression"),
  get_metrics(rf_cm, auc(rf_roc), "Random Forest"),
  get_metrics(xgb_cm, auc(xgb_roc), "XGBoost")
)

rownames(comparison_table) <- NULL

cat("\n--- Final Model Comparison Table (30% Threshold) ---\n")
print(comparison_table)

cat("\nSaving comparison table to 'reports/model_comparison.csv'...\n")
write.csv(comparison_table, "reports/model_comparison.csv", row.names = FALSE)
cat("Table saved successfully!\n")
