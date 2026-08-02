# ==============================================================================
# Script: 03_exploratory_analysis.R
# Purpose: Perform Exploratory Data Analysis (EDA) on the processed dataset.
# Focus: Simple ggplot2 visualizations (reference style)
# ==============================================================================

# Ensure the plots directory exists
if (!dir.exists("analysis/plots")) {
  dir.create("analysis/plots", recursive = TRUE)
}

library(ggplot2)

df <- read.csv("data/processed/employee_attrition_clean.csv")

# Ensure categorical variables are factors
df$Attrition <- as.factor(df$Attrition)
df$Department <- as.factor(df$Department)
df$JobRole <- as.factor(df$JobRole)


#### Univariate Analysis: Target Variable (Attrition)

attrition_table <- table(df$Attrition)
attrition_df <- as.data.frame(attrition_table)
names(attrition_df) <- c("Attrition", "Count")

p1 <- ggplot(attrition_df) + 
  geom_bar(aes(x = Attrition, y = Count), stat = "identity") +
  theme_minimal()
ggsave("analysis/plots/01_attrition_barchart.png", plot = p1, width = 6, height = 4, bg = "white")


#### Univariate Analysis: Numerical Variables

p2 <- ggplot(df) + 
  geom_histogram(aes(x = Age), binwidth = 5) +
  theme_minimal()
ggsave("analysis/plots/02_age_histogram.png", plot = p2, width = 6, height = 4, bg = "white")

p3 <- ggplot(df) + 
  geom_histogram(aes(x = MonthlyIncome), binwidth = 1000) +
  theme_minimal()
ggsave("analysis/plots/03_monthlyincome_histogram.png", plot = p3, width = 6, height = 4, bg = "white")

p4 <- ggplot(df) + 
  geom_histogram(aes(x = TotalWorkingYears), binwidth = 2) +
  theme_minimal()
ggsave("analysis/plots/04_workingyears_histogram.png", plot = p4, width = 6, height = 4, bg = "white")


#### Univariate Analysis: Categorical Variables

dept_table <- table(df$Department)
dept_df <- as.data.frame(dept_table)
names(dept_df) <- c("Department", "Count")

p5 <- ggplot(dept_df) + 
  geom_bar(aes(x = Department, y = Count), stat = "identity") +
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("analysis/plots/05_department_barchart.png", plot = p5, width = 6, height = 4, bg = "white")

role_table <- table(df$JobRole)
role_df <- as.data.frame(role_table)
names(role_df) <- c("JobRole", "Count")

p6 <- ggplot(role_df) + 
  geom_bar(aes(x = JobRole, y = Count), stat = "identity") +
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
ggsave("analysis/plots/06_jobrole_barchart.png", plot = p6, width = 6, height = 4, bg = "white")


#### Bivariate Analysis: Target vs Numerical Variables

p7 <- ggplot(df) + 
  geom_boxplot(aes(x = Attrition, y = Age)) +
  theme_minimal()
ggsave("analysis/plots/07_bivariate_age_attrition.png", plot = p7, width = 6, height = 4, bg = "white")

p8 <- ggplot(df) + 
  geom_boxplot(aes(x = Attrition, y = MonthlyIncome)) +
  theme_minimal()
ggsave("analysis/plots/08_bivariate_income_attrition.png", plot = p8, width = 6, height = 4, bg = "white")


#### Bivariate Analysis: Target vs Categorical Variables

p9 <- ggplot(df) + 
  geom_bar(aes(x = Department, fill = Attrition), position = "dodge") +
  theme_minimal()
ggsave("analysis/plots/09_bivariate_dept_attrition.png", plot = p9, width = 6, height = 4, bg = "white")


#### Bivariate Analysis: Numerical vs Numerical (Scatter plots)

# Order dataframe so 'yes' plots on top of 'no'
df_sorted <- df[order(df$Attrition), ]
p10 <- ggplot(df_sorted, aes(x = Age, y = MonthlyIncome, colour = Attrition)) +
  geom_point(aes(alpha = Attrition)) +
  scale_color_manual(values = c("no" = "steelblue", "yes" = "firebrick")) +
  scale_alpha_manual(values = c("no" = 0.3, "yes" = 0.9)) +
  theme_minimal()
ggsave("analysis/plots/10_bivariate_age_income.png", plot = p10, width = 6, height = 4, bg = "white")


#### Multivariate Analysis: Correlation Matrix Heatmap

num_vars <- sapply(df, is.numeric)
df_num <- df[, num_vars]
cor_matrix <- cor(df_num, use = "complete.obs")

library(reshape)
cor_mat_rounded <- round(cor_matrix, 2)
melted_cor_mat <- melt(cor_mat_rounded)

p11 <- ggplot(melted_cor_mat, aes(x = X1, y = X2, fill = value)) + 
  geom_tile(color = "white") + 
  geom_text(aes(label = value), size = 2.5, color = "black") + 
  scale_fill_gradient2(low = "blue", high = "red", mid = "white", midpoint = 0, limit = c(-1,1)) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.x = element_blank(),
        axis.title.y = element_blank())
ggsave("analysis/plots/11_correlation_heatmap.png", plot = p11, width = 10, height = 10, bg = "white")


#### Advanced EDA: Missing Values, Skewness, PCA

# Missing Values Map
na_mat <- 1 * is.na(df)
melted_na <- melt(na_mat)
p12 <- ggplot(melted_na, aes(x = X2, y = X1, fill = as.factor(value))) +
  geom_tile() +
  scale_fill_manual(values = c("0" = "white", "1" = "red")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1),
        axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank())
ggsave("analysis/plots/12_missing_values.png", plot = p12, width = 8, height = 6, bg = "white")

# Skewness Visualization (Density Plot)
p13 <- ggplot(df, aes(x = MonthlyIncome)) + 
  geom_density(fill = "blue", alpha = 0.5) +
  theme_minimal()
ggsave("analysis/plots/13_density_monthlyincome.png", plot = p13, width = 6, height = 4, bg = "white")
