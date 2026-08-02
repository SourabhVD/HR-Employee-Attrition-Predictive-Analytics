# 06b_threshold_tuning.R
# This script performs a grid search over decision thresholds to optimize F1-score.

library(dplyr)
library(caret)
library(xgboost)
library(ggplot2)

cat("Loading test data and models...\n")
data <- read.csv("data/processed/test_engineered.csv")
data$Attrition <- factor(data$Attrition, levels = c("no", "yes"))
names(data) <- make.names(names(data))

lr_model <- readRDS("models/logistic_regression_model.rds")
rf_model <- readRDS("models/random_forest_model.rds")
xgb_model <- readRDS("models/xgboost_model.rds")

labels <- as.numeric(data$Attrition) - 1
dtest <- xgb.DMatrix(data = as.matrix(data %>% select(-Attrition)), label = labels)

cat("Generating probability predictions...\n")
lr_prob <- predict(lr_model, newdata = data, type = "prob")[,"yes"]
rf_prob <- predict(rf_model, newdata = data, type = "prob")[,"yes"]
xgb_prob <- predict(xgb_model, dtest)

thresholds <- seq(0.05, 0.95, by = 0.05)
results <- data.frame()

cat("Running grid search over thresholds from 0.05 to 0.95...\n")
for(t in thresholds) {
  
  # XGBoost
  pred_xgb <- factor(ifelse(xgb_prob > t, "yes", "no"), levels = c("no", "yes"))
  cm_xgb <- confusionMatrix(pred_xgb, data$Attrition, positive = "yes")
  results <- rbind(results, data.frame(
    Threshold = t, Model = "XGBoost",
    F1 = cm_xgb$byClass["F1"], Precision = cm_xgb$byClass["Precision"],
    Recall = cm_xgb$byClass["Sensitivity"], Accuracy = cm_xgb$overall["Accuracy"]
  ))
  
  # Logistic Regression
  pred_lr <- factor(ifelse(lr_prob > t, "yes", "no"), levels = c("no", "yes"))
  cm_lr <- confusionMatrix(pred_lr, data$Attrition, positive = "yes")
  results <- rbind(results, data.frame(
    Threshold = t, Model = "Logistic Regression",
    F1 = cm_lr$byClass["F1"], Precision = cm_lr$byClass["Precision"],
    Recall = cm_lr$byClass["Sensitivity"], Accuracy = cm_lr$overall["Accuracy"]
  ))
  
  # Random Forest
  pred_rf <- factor(ifelse(rf_prob > t, "yes", "no"), levels = c("no", "yes"))
  cm_rf <- confusionMatrix(pred_rf, data$Attrition, positive = "yes")
  results <- rbind(results, data.frame(
    Threshold = t, Model = "Random Forest",
    F1 = cm_rf$byClass["F1"], Precision = cm_rf$byClass["Precision"],
    Recall = cm_rf$byClass["Sensitivity"], Accuracy = cm_rf$overall["Accuracy"]
  ))
}

# Replace NAs (when Precision is undefined due to 0 predicted positives) with 0
results[is.na(results)] <- 0

write.csv(results, "reports/threshold_analysis.csv", row.names = FALSE)
cat("\nResults saved to 'reports/threshold_analysis.csv'\n")

best_f1 <- results %>% group_by(Model) %>% filter(F1 == max(F1)) %>% slice(1)
cat("\n--- BEST THRESHOLDS FOR MAXIMUM F1-SCORE ---\n")
print(best_f1 %>% select(Model, Threshold, F1, Precision, Recall))

# Plot
p <- ggplot(results, aes(x = Threshold, y = F1, color = Model)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_vline(data = best_f1, aes(xintercept = Threshold, color = Model), linetype = "dashed", alpha = 0.7) +
  labs(title = "F1-Score Optimization via Threshold Tuning", 
       subtitle = "Dashed lines indicate the optimal threshold for each model",
       x = "Decision Threshold", y = "F1-Score") +
  theme_minimal() +
  theme(plot.title = element_text(size=16, face="bold", hjust=0.5),
        plot.subtitle = element_text(size=12, hjust=0.5))

if (!dir.exists("reports/figures")) dir.create("reports/figures", recursive = TRUE)
ggsave("reports/figures/threshold_tuning.png", plot = p, width = 8, height = 5, bg = "white")
cat("\nThreshold tuning plot saved to 'reports/figures/threshold_tuning.png'\n")
