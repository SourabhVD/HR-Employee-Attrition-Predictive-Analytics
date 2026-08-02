# Data Description: IBM HR Analytics Employee Attrition Dataset

**Source Link:** [Kaggle: IBM HR Analytics Attrition Dataset](https://www.kaggle.com/datasets/pavansubhasht/ibm-hr-analytics-attrition-dataset)

## Overview
This is a comprehensive, synthetic dataset created by IBM data scientists to uncover the complex factors that lead to employee attrition. It serves as the foundation for building predictive HR models to identify flight risks and explore correlations between job satisfaction, compensation, and retention.

## Key Features
The dataset contains 1,470 employee records across 35 variables. The primary features include:

* **Target Variable:** `Attrition` (Yes/No) - Whether the employee has left the company.
* **Demographics:** `Age`, `Gender`, `MaritalStatus`, `Education`, and `DistanceFromHome`.
* **Job & Environment:** `Department`, `JobRole`, `JobLevel`, `JobInvolvement`, and `EnvironmentSatisfaction`.
* **Compensation & Benefits:** `MonthlyIncome`, `StockOptionLevel`, `OverTime`, and `PercentSalaryHike`.
* **Tenure Metrics:** `YearsAtCompany`, `TotalWorkingYears`, `YearsInCurrentRole`, and `YearsSinceLastPromotion`.

*Note: For a granular breakdown of every individual feature and how they were engineered/dropped during the pipeline, please refer to the `data_dictionary.csv` located in the `data/metadata/` directory.*
