# 05_train_models.R
# This script trains machine learning models using Cross-Validation and Grid Search.

library(dplyr)
library(readr)
library(caret)
library(randomForest)
library(xgboost)

# 1. Load the balanced, engineered data
cat("Loading engineered dataset for training...\n")
data <- read_csv("data/processed/train_engineered.csv", show_col_types = FALSE)

# Ensure Attrition is a factor with valid level names (required by caret)
data$Attrition <- factor(data$Attrition, levels = c("no", "yes"))

# Clean column names (XGBoost fails if column names contain spaces or special characters)
names(data) <- make.names(names(data))

# 2. Set up K-Fold Cross-Validation
# We use 5-fold cross-validation. 
# classProbs = TRUE allows us to calculate probabilities (needed for threshold tuning later)
# summaryFunction = twoClassSummary allows us to optimize for ROC/AUC instead of just Accuracy
cat("Setting up 5-Fold Cross-Validation...\n")
fitControl <- trainControl(
  method = "cv",
  number = 5,
  classProbs = TRUE,
  summaryFunction = twoClassSummary
)

# 3. Train Model 1: Logistic Regression (Baseline)
cat("Training Logistic Regression model...\n")
set.seed(123)
lr_model <- train(
  Attrition ~ ., 
  data = data, 
  method = "glm", 
  family = "binomial",
  trControl = fitControl,
  metric = "ROC"
)
cat("Logistic Regression training complete.\n")

# 4. Train Model 2: Random Forest with Grid Search
cat("\nTraining Random Forest with Grid Search...\n")
# Grid Search: Test different values for mtry (number of variables randomly sampled at each split)
rfGrid <- expand.grid(mtry = c(2, 5, 10, 15))

set.seed(123)
rf_model <- train(
  Attrition ~ ., 
  data = data, 
  method = "rf", 
  trControl = fitControl,
  tuneGrid = rfGrid,
  metric = "ROC",
  ntree = 100 # Keeping trees at 100 for faster grid search computation
)
cat("Random Forest training complete.\n")

# 5. Train Model 3: XGBoost with Grid Search (Native Implementation)
# We use the native xgboost package here because the latest version has 
# a known compatibility bug with caret's 'xgbTree' method.
cat("\nTraining XGBoost with Grid Search...\n")

# Prepare data for native XGBoost (requires numeric matrix and 0/1 labels)
labels <- as.numeric(data$Attrition) - 1 # Converts factor ("no", "yes") to 0 and 1
dtrain <- xgb.DMatrix(data = as.matrix(data %>% select(-Attrition)), label = labels)

best_auc <- 0
best_params <- list()
best_nrounds <- 0

# Grid Search: Test combinations of max_depth and learning rate (eta)
for(depth in c(3, 6)) {
  for(eta in c(0.1, 0.3)) {
    params <- list(
      objective = "binary:logistic",
      eval_metric = "auc",
      max_depth = depth,
      eta = eta
    )
    
    set.seed(123)
    cv_res <- xgb.cv(
      params = params,
      data = dtrain,
      nrounds = 100,
      nfold = 5,
      verbose = 0,
      early_stopping_rounds = 10
    )
    
    max_auc <- max(cv_res$evaluation_log$test_auc_mean)
    if(max_auc > best_auc) {
      best_auc <- max_auc
      best_params <- params
      best_nrounds <- cv_res$best_iteration
      # Handle case where best_iteration is NULL
      if(is.null(best_nrounds) || length(best_nrounds) == 0 || best_nrounds == 0) {
        best_nrounds <- 100
      }
    }
  }
}

# Train the final XGBoost model with the best parameters
set.seed(123)
xgb_model <- xgb.train(params = best_params, data = dtrain, nrounds = best_nrounds)
cat("XGBoost training complete.\n")

cat("\n--- Grid Search Results ---\n")
cat("Random Forest Optimal ROC:\n")
print(max(rf_model$results$ROC))
cat("\nXGBoost Optimal ROC (AUC):\n")
print(best_auc)
cat("---------------------------\n\n")


# 6. Save the trained models for evaluation
cat("Saving trained models to 'models/' directory...\n")
if(!dir.exists("models")) dir.create("models")
saveRDS(lr_model, "models/logistic_regression_model.rds")
saveRDS(rf_model, "models/random_forest_model.rds")
saveRDS(xgb_model, "models/xgboost_model.rds")

cat("Models successfully saved! Ready for evaluation.\n")
