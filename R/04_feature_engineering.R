# 04_feature_engineering.R
# This script performs feature engineering on the cleaned dataset.

library(dplyr)
library(readr)
library(fastDummies)
library(smotefamily)
library(caret)

# 1. Load the cleaned data
cat("Loading cleaned dataset...\n")
data_path <- "data/processed/employee_attrition_clean.csv"
data <- read_csv(data_path, show_col_types = FALSE)

# 2. Drop highly correlated features identified during EDA
cat("Dropping multicollinear features...\n")
data_engineered <- data %>%
  select(-JobLevel, -PerformanceRating, -YearsInCurrentRole, -YearsWithCurrManager)

# 3. Log transform MonthlyIncome to reduce skewness
cat("Applying log transformation to MonthlyIncome...\n")
data_engineered <- data_engineered %>%
  mutate(MonthlyIncome_Log = log(MonthlyIncome + 1)) %>%
  select(-MonthlyIncome)

# 4. Handle Categorical Variables (One-Hot Encoding)
cat("One-hot encoding categorical variables...\n")
target <- data_engineered$Attrition
data_engineered <- data_engineered %>% select(-Attrition)

cat_cols <- names(data_engineered)[sapply(data_engineered, function(x) is.character(x) | is.factor(x))]

data_encoded <- dummy_cols(data_engineered, 
                           select_columns = cat_cols,
                           remove_first_dummy = TRUE, 
                           remove_selected_columns = TRUE)

data_encoded$Attrition <- ifelse(target == "yes", 1, 0)

# 5. Train-Test Split (80/20) BEFORE SMOTE
cat("Splitting data into 80% Train and 20% Test sets...\n")
set.seed(123)
train_index <- createDataPartition(data_encoded$Attrition, p = 0.8, list = FALSE)
train_data <- data_encoded[train_index, ]
test_data <- data_encoded[-train_index, ]

# 6. Apply SMOTE to balance the classes ONLY on the Training Set
cat("Applying SMOTE to handle class imbalance on the Training Set...\n")
set.seed(123)
smote_result <- SMOTE(X = train_data %>% select(-Attrition), 
                      target = train_data$Attrition, 
                      K = 5, 
                      dup_size = 0)

train_balanced <- smote_result$data
train_balanced <- train_balanced %>%
  rename(Attrition = class) %>%
  mutate(Attrition = ifelse(Attrition == 1, "yes", "no"))

test_data <- test_data %>%
  mutate(Attrition = ifelse(Attrition == 1, "yes", "no"))

cat("Original Train Attrition distribution:\n")
print(table(train_data$Attrition))
cat("\nBalanced Train Attrition distribution (after SMOTE):\n")
print(table(train_balanced$Attrition))
cat("\nTest Attrition distribution (unbalanced):\n")
print(table(test_data$Attrition))

# 7. Save the engineered datasets
cat("Saving final engineered datasets...\n")
write_csv(train_balanced, "data/processed/train_engineered.csv")
write_csv(test_data, "data/processed/test_engineered.csv")
cat("Datasets saved successfully.\n")
