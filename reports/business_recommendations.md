# HR Business Recommendations: Employee Attrition

Based on the mathematically optimized XGBoost predictive model, we have identified the core drivers of employee attrition at the company. The model operates at an optimized **10% Risk Threshold**, granting HR a 73% detection rate (Recall) of future flight risks.

## Top 5 Predictive Drivers of Attrition
1. **Overtime (`OverTime_yes`)**: The single largest driver. Employees forced to work overtime have a drastically higher probability of burning out and leaving.
2. **Marital Status (`MaritalStatus_single`)**: Single employees are highly mobile and present a significant flight risk compared to married or divorced peers.
3. **Monthly Income**: Lower base salaries strictly correlate with higher attrition.
4. **Age**: Younger employees (early career) leave at significantly higher rates.
5. **Job Satisfaction**: Employees rating their satisfaction poorly (1 or 2) are highly predictive flight risks.

## Actionable HR Policies
Based on the machine learning findings, we strongly recommend implementing the following policies:

### 1. Mandatory Overtime Cool-Downs
> **Action:** Cap consecutive weeks of overtime. If an employee logs overtime for 3 consecutive weeks, mandate a 2-week standard-hours cool-down period.
> **Why:** The model isolated `OverTime_yes` as the #1 predictive trigger for attrition. Burnout is the company's biggest vulnerability.

### 2. Targeted Retention Bonuses for Young, Single Top-Performers
> **Action:** Introduce a 'Milestone Stay Bonus' at the 2-year and 4-year marks specifically targeting younger, single employees in high-value roles.
> **Why:** The model shows high mobility in the `Single` demographic and `Age` categories. They require aggressive financial incentives to stay.

### 3. Salary Band Adjustments for Flight-Risk Departments
> **Action:** Audit the `MonthlyIncome` bands for the roles flagged most frequently in the *Attrition Risk Hitlist* (e.g., Laboratory Technicians, Sales Representatives).
> **Why:** Income strongly dictates retention in this dataset. Adjusting the lower percentile bands will yield immediate retention improvements.

## The Attrition Risk Hitlist
An automated, predictive hitlist has been generated: `reports/attrition_risk_list.csv`.
This list flags all current employees whose probability of leaving has crossed the 10% threshold. HR Business Partners should schedule immediate, casual 1-on-1 check-ins with these individuals to assess flight risk.
