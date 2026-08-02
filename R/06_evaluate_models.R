# 06_evaluate_models.R
# This script evaluates the trained models, calculates metrics, and generates visualizations.

library(dplyr)
library(caret)
library(xgboost)
library(pROC)
library(ggplot2)

cat("Loading engineered dataset...\n")
data <- read.csv("data/processed/test_engineered.csv")
data$Attrition <- factor(data$Attrition, levels = c("no", "yes"))
names(data) <- make.names(names(data))

cat("Loading trained models...\n")
lr_model <- readRDS("models/logistic_regression_model.rds")
rf_model <- readRDS("models/random_forest_model.rds")
xgb_model <- readRDS("models/xgboost_model.rds")

# Prepare data for XGBoost
labels <- as.numeric(data$Attrition) - 1
dtest <- xgb.DMatrix(data = as.matrix(data %>% select(-Attrition)), label = labels)

cat("\nGenerating Predictions with tuned optimal F1 thresholds...\n")

# Logistic Regression predictions (Optimal Threshold: 0.55)
lr_threshold <- 0.55
lr_pred_prob <- predict(lr_model, newdata = data, type = "prob")[,"yes"]
lr_pred_class <- factor(ifelse(lr_pred_prob > lr_threshold, "yes", "no"), levels = c("no", "yes"))

# Random Forest predictions (Optimal Threshold: 0.45)
rf_threshold <- 0.45
rf_pred_prob <- predict(rf_model, newdata = data, type = "prob")[,"yes"]
rf_pred_class <- factor(ifelse(rf_pred_prob > rf_threshold, "yes", "no"), levels = c("no", "yes"))

# XGBoost predictions (Optimal Threshold: 0.10)
xgb_threshold <- 0.10
xgb_pred_prob <- predict(xgb_model, dtest)
xgb_pred_class <- factor(ifelse(xgb_pred_prob > xgb_threshold, "yes", "no"), levels = c("no", "yes"))

cat("\n--- Model Evaluation: Confusion Matrices ---\n")
cat("\nLogistic Regression:\n")
lr_cm <- confusionMatrix(lr_pred_class, data$Attrition, positive = "yes")
print(lr_cm$table)

cat("\nRandom Forest:\n")
rf_cm <- confusionMatrix(rf_pred_class, data$Attrition, positive = "yes")
print(rf_cm$table)

cat("\nXGBoost:\n")
xgb_cm <- confusionMatrix(xgb_pred_class, data$Attrition, positive = "yes")
print(xgb_cm$table)

# Plot Confusion Matrices using ggplot2 and patchwork
library(patchwork)
if (!dir.exists("reports/figures")) dir.create("reports/figures", recursive = TRUE)

plot_cm <- function(cm, title) {
  tab <- as.data.frame(cm$table)
  # as.data.frame(table) ordering for 2x2: (no/no), (yes/no), (no/yes), (yes/yes)
  tab$text_label <- paste0(c("TN: ", "FP: ", "FN: ", "TP: "), tab$Freq)
  
  ggplot(tab, aes(Reference, Prediction, fill = Freq)) +
    geom_tile(color = "black", alpha = 0.7) +
    geom_text(aes(label = text_label), size = 6, fontface = "bold") +
    scale_fill_gradient(low = "lightcoral", high = "lightgreen") +
    labs(title = title) +
    theme_minimal() +
    theme(
      plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
      axis.title = element_text(size = 14, face = "bold"),
      axis.text = element_text(size = 12),
      legend.position = "none"
    ) +
    scale_y_discrete(limits = rev(levels(tab$Prediction))) # put "no" at the top
}

p1 <- plot_cm(lr_cm, "Logistic Regression")
p2 <- plot_cm(rf_cm, "Random Forest")
p3 <- plot_cm(xgb_cm, "XGBoost")

png("reports/figures/confusion_matrices.png", width = 1200, height = 400)
print(p1 + p2 + p3)
dev.off()
cat("\nConfusion matrices plot saved to 'reports/figures/confusion_matrices.png'\n")

cat("\n--- Performance Metrics ---\n")
# Function to extract metrics
get_metrics <- function(cm, model_name) {
  acc <- cm$overall["Accuracy"]
  sens <- cm$byClass["Sensitivity"]
  spec <- cm$byClass["Specificity"]
  prec <- cm$byClass["Precision"]
  f1 <- cm$byClass["F1"]
  
  data.frame(
    Model = model_name,
    Accuracy = acc,
    Sensitivity_Recall = sens,
    Specificity = spec,
    Precision = prec,
    F1_Score = f1
  )
}

metrics_df <- rbind(
  get_metrics(lr_cm, "Logistic Regression"),
  get_metrics(rf_cm, "Random Forest"),
  get_metrics(xgb_cm, "XGBoost")
)
rownames(metrics_df) <- NULL
print(metrics_df)

cat("\n--- ROC Curves and AUC ---\n")
# Using direction = "<" because higher probability means "yes" (class 1)
lr_roc <- roc(data$Attrition, lr_pred_prob, levels = c("no", "yes"), direction = "<", quiet = TRUE)
rf_roc <- roc(data$Attrition, rf_pred_prob, levels = c("no", "yes"), direction = "<", quiet = TRUE)
xgb_roc <- roc(data$Attrition, xgb_pred_prob, levels = c("no", "yes"), direction = "<", quiet = TRUE)

cat(sprintf("Logistic Regression AUC: %.4f\n", auc(lr_roc)))
cat(sprintf("Random Forest AUC: %.4f\n", auc(rf_roc)))
cat(sprintf("XGBoost AUC: %.4f\n", auc(xgb_roc)))

# Plot ROC Curves
if (!dir.exists("reports/figures")) dir.create("reports/figures", recursive = TRUE)
png("reports/figures/roc_curves.png", width = 800, height = 600)
plot(lr_roc, col = "blue", main = "ROC Curves for Attrition Models", lwd = 2)
plot(rf_roc, col = "red", add = TRUE, lwd = 2)
plot(xgb_roc, col = "green", add = TRUE, lwd = 2)
legend("bottomright", legend = c(
  sprintf("Logistic Regression (AUC: %.3f)", auc(lr_roc)),
  sprintf("Random Forest (AUC: %.3f)", auc(rf_roc)),
  sprintf("XGBoost (AUC: %.3f)", auc(xgb_roc))
), col = c("blue", "red", "green"), lwd = 2)
dev.off()
cat("\nROC curve plot saved to 'reports/figures/roc_curves.png'\n")

# Feature Importance
cat("\n--- Feature Importance ---\n")
cat("Random Forest Top 10 Features:\n")
rf_imp <- varImp(rf_model)
print(head(rf_imp$importance[order(-rf_imp$importance$Overall), , drop = FALSE], 10))

cat("\nXGBoost Top 10 Features:\n")
xgb_imp <- xgb.importance(model = xgb_model)
print(head(xgb_imp, 10))

# Plot XGBoost Feature Importance
png("reports/figures/xgb_feature_importance.png", width = 800, height = 600)
xgb.plot.importance(importance_matrix = head(xgb_imp, 15), main = "XGBoost Top 15 Feature Importance")
dev.off()
cat("\nXGBoost Feature Importance plot saved to 'reports/figures/xgb_feature_importance.png'\n")
