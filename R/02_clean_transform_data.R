#### 02_clean_transform_data.R

# Load necessary libraries
suppressPackageStartupMessages(library(dplyr))

cat("\n--- STARTING DATA CLEANING & TRANSFORMATION ---\n")

#### 1. Load the raw data
cat("\nLoading raw data from 'data/raw/HR-Employee-Attrition.csv'...\n")
attrition.df <- read.csv("data/raw/HR-Employee-Attrition.csv", stringsAsFactors = FALSE)
attrition.df <- as_tibble(attrition.df)

# Create a working copy
attrition.clean <- attrition.df
cat("Initial dataset dimensions: ", dim(attrition.clean)[1], " rows, ", dim(attrition.clean)[2], " columns.\n")

#### 2. Handle Duplicate Records
cat("\nRemoving exact duplicates and duplicate employee keys...\n")
# 2a. Exact duplicate records
attrition.clean <- distinct(attrition.clean)

# 2b. Duplicate employee keys with conflicting values (keep the first record for each ID)
if ("EmployeeNumber" %in% names(attrition.clean)) {
  attrition.clean <- attrition.clean %>% distinct(EmployeeNumber, .keep_all = TRUE)
}

#### 3. Handle Missing Values and Placeholders
cat("\nHandling placeholders and missing values...\n")
# Convert common placeholder text to true NA
attrition.clean[attrition.clean == ""] <- NA
attrition.clean[attrition.clean == "?"] <- NA
attrition.clean[attrition.clean == "N/A"] <- NA
attrition.clean[attrition.clean == "NA"] <- NA

cat("NAs before dropping: ", sum(is.na(attrition.clean)), "\n")
attrition.clean <- na.omit(attrition.clean)
cat("NAs after dropping: ", sum(is.na(attrition.clean)), "\n")

#### 4. Numeric Values Stored as Text
cat("\nFixing numeric values stored as text...\n")
# If columns like MonthlyIncome have "$", commas, or were read as text, strip non-numeric characters
numeric_cols_expected <- c("Age", "DailyRate", "DistanceFromHome", "HourlyRate", 
                           "MonthlyIncome", "MonthlyRate", "PercentSalaryHike", 
                           "TotalWorkingYears", "YearsAtCompany", "YearsInCurrentRole", 
                           "YearsSinceLastPromotion", "YearsWithCurrManager")

for (col in numeric_cols_expected) {
  if (col %in% names(attrition.clean) && is.character(attrition.clean[[col]])) {
    # Remove everything except digits, minus signs, and decimals, then convert to numeric
    attrition.clean[[col]] <- as.numeric(gsub("[^0-9.-]", "", attrition.clean[[col]]))
  }
}

#### 5. Clean Category Spelling, Case, Whitespace, and Abbreviations
cat("\nStandardizing text categories (whitespace, case, abbreviations)...\n")
# Convert all character columns to lowercase and trim whitespace to unify categories
attrition.clean <- attrition.clean %>%
  mutate(across(where(is.character), ~ trimws(tolower(.))))

# Fix common abbreviations (example for Department)
if ("Department" %in% names(attrition.clean)) {
  attrition.clean$Department[attrition.clean$Department %in% c("r&d", "rnd")] <- "research & development"
  attrition.clean$Department[attrition.clean$Department == "hr"] <- "human resources"
}

#### 6. Drop Unnecessary Columns (Zero Variance & IDs)
cat("\nDropping zero-variance columns and IDs (EmployeeCount, StandardHours, Over18, EmployeeNumber)...\n")
# Use any_of so it doesn't fail if the columns are already missing
cols_to_drop <- c("EmployeeCount", "StandardHours", "Over18", "EmployeeNumber")
attrition.clean <- attrition.clean %>% select(-any_of(cols_to_drop))

#### 7. Convert Categories to Factors
cat("\nConverting character variables to factors...\n")
# After cleaning the text, we convert all remaining character columns into factors for modeling
attrition.clean <- attrition.clean %>%
  mutate(across(where(is.character), as.factor))

#### 8. Handle Invalid Ranges and Impossible Values
cat("\nFiltering out invalid ranges and impossible values...\n")
# Ensure standard limits on Age (e.g., 18 to 100) and positive values for distances/rates
if ("Age" %in% names(attrition.clean)) {
  attrition.clean <- attrition.clean %>% filter(Age >= 18 & Age <= 100)
}
if ("DistanceFromHome" %in% names(attrition.clean)) {
  attrition.clean <- attrition.clean %>% filter(DistanceFromHome >= 0)
}

#### 9. Handle Cross-Field Logical Inconsistencies
cat("\nFixing cross-field logical inconsistencies...\n")
# e.g., A person cannot be at a company longer than their (Age - 18), assuming starting work at 18
if (all(c("YearsAtCompany", "Age") %in% names(attrition.clean))) {
  attrition.clean <- attrition.clean %>% filter(YearsAtCompany <= (Age - 18))
}
# e.g., Years in current role cannot exceed years at the company
if (all(c("YearsInCurrentRole", "YearsAtCompany") %in% names(attrition.clean))) {
  attrition.clean <- attrition.clean %>% filter(YearsInCurrentRole <= YearsAtCompany)
}
# e.g., Years with current manager cannot exceed years at the company
if (all(c("YearsWithCurrManager", "YearsAtCompany") %in% names(attrition.clean))) {
  attrition.clean <- attrition.clean %>% filter(YearsWithCurrManager <= YearsAtCompany)
}


#### 10. Verify transformations
cat("\n--- CLEANED DATA SUMMARY ---\n")
cat("Final dimensions of cleaned data: ")
print(dim(attrition.clean))

if ("Attrition" %in% names(attrition.clean)) {
  cat("\nAttrition levels: \n")
  print(levels(attrition.clean$Attrition))
}

#### 11. Save the cleaned dataset
cat("\nSaving cleaned data to 'data/processed/employee_attrition_clean.csv'...\n")
write.csv(attrition.clean, "data/processed/employee_attrition_clean.csv", row.names = FALSE)
cat("Data saved successfully!\n")

cat("\n--- CLEANING & TRANSFORMATION COMPLETE ---\n")
