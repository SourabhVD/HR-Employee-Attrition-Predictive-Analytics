#### 01_load_validate_data.R

# Load necessary libraries
suppressPackageStartupMessages(library(dplyr))

cat("\n--- STARTING DATA LOAD AND VALIDATION ---\n")

#### Load data

cat("\nLoading data from 'data/raw/HR-Employee-Attrition.csv'...\n")
attrition.df <- read.csv("data/raw/HR-Employee-Attrition.csv", stringsAsFactors = FALSE)
attrition.df <- as_tibble(attrition.df)
cat("Data loaded successfully!\n")

#### Data Validation

cat("\n--- DATA DIMENSIONS (Rows, Columns) ---\n")
# find the dimension of data frame
print(dim(attrition.df))

cat("\n--- FIRST SIX ROWS ---\n")
# show the first six rows
print(head(attrition.df))

cat("\n--- VARIABLES (COLUMN NAMES) ---\n")
# print a list of variables to the screen
print(names(attrition.df))

cat("\n--- SUMMARY STATISTICS ---\n")
# find summary statistics for each column
print(summary(attrition.df))

cat("\n--- DATA QUALITY CHECKS ---\n")

# Check missing values
cat("Total Missing Values (NAs): ", sum(is.na(attrition.df)), "\n")

# Check duplicate rows
cat("Total Duplicate Rows: ", sum(duplicated(attrition.df)), "\n")

cat("\n--- DATA TYPES (Key Columns) ---\n")
cat("Attrition Class: ", class(attrition.df$Attrition), "\n")
cat("Age Class: ", class(attrition.df$Age), "\n")
cat("MonthlyIncome Class: ", class(attrition.df$MonthlyIncome), "\n")

cat("\n--- SPECIFIC VALIDATION CHECKS ---\n")
# Check if Attrition is only Yes/No by looking at its levels
cat("Unique levels in 'Attrition' column:\n")
print(levels(as.factor(attrition.df$Attrition)))

# Check Age range to ensure no anomalies (e.g. under 18)
cat("Age Range: ", min(attrition.df$Age), "to", max(attrition.df$Age), "\n")

cat("\n--- VALIDATION COMPLETE ---\n")
