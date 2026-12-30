# Identifying the Key Drivers of Profit in a Global Retail Setting

**Spring 2026 · STAT 7210 Applied Regression Analysis · Kennesaw State University**

**Team:**  Manuella Naoussi and Niya Antoine

**Faculty advisor:** Dr. Lauren Matheny

## Project Overview

Profitability in global retail depends on the interaction of sales volume, discounting, operating costs and market characteristics. This collaborative project uses applied regression analysis to investigate the factors associated with profit and to explore the implications of discounting on high-value orders.

## Individual Contribution — Manuella Naoussi

My main contributions focused on data preparation, exploratory analysis, regression modeling, assumption checking, statistical transformations, variable selection, and the implementation and interpretation of Weighted Least Squares.

Throughout the project, I collaborated with my teammate, Niya Antoine, who supported the review and verification of our analyses and findings. This experience strengthened my skills in statistical modeling, problem-solving, collaborative research, and communicating business insights.

## Data

The original analysis used the **Global Superstore dataset**, with 51,290 retail transactions across seven markets: Africa, APAC, Canada, EMEA, EU, LATAM and US. Three observations were excluded following influence diagnostics and sensitivity analysis, leaving 51,287 observations.

- **Response:** Profit (USD)
- **Numerical predictors:** Sales, Quantity, Discount, Shipping Cost
- **Additional predictors examined:** Market, Order Priority, Segment, Ship Mode, Sub-Category, Category, Year and week number

The final specification includes Year, market and operational predictors and the Sales × Discount interaction.

## Analytical Workflow

1. Data preparation and exploratory analysis.
2. Baseline ordinary least squares (OLS) multiple regression.
3. Assumption assessment using residual plots, Q–Q plots, Breusch–Pagan testing and VIF/GVIF.
4. Influence diagnostics using Cook's distance, leverage, DFFITS, DFBETAS and studentized residuals, followed by sensitivity analysis.
5. Investigation of Box–Cox, log, square-root and Yeo–Johnson transformations.
6. Weighted Least Squares (WLS) using weights derived from the fitted OLS model, to address nonconstant variance.
7. Forward and backward variable selection using AIC.
8. Assessment of Sales × Discount interaction and final model interpretation, including HC3 robust standard errors.

## Exploratory Analysis

![Bivariate analysis of profit and continuous predictors](figures/correlation_matrix.jpg)

*Original scatterplot and correlation matrix. Sales and shipping cost had a reported correlation of 0.768.*

## Regression Diagnostics

| Initial OLS model | Weighted model |
| --- | --- |
| ![Initial OLS residuals versus fitted values](figures/ols_residuals.jpg) | ![WLS residuals versus fitted values](figures/wls_residuals.jpg) |

*The original diagnostic plots illustrate the change in residual patterns after weighting. This is not a guarantee of constant variance.*

| Initial OLS model | Final weighted model |
| --- | --- |
| ![Initial OLS QQ plot](figures/ols_qq.jpg) | ![Final model QQ plot](figures/final_qq.jpg) |

*The final model's Q–Q plot still shows departures from normality in the tails.*

## Reported Results

| Metric | Original reported value |
| --- | ---: |
| Final adjusted weighted R² | 0.669 |
| Final analysis sample | 51,287 |
| Sales coefficient | 0.297 |
| Sales × Discount coefficient | -1.547 |
| Reported WLS Breusch–Pagan p-value | 0.999 |

The negative Sales × Discount interaction indicates that the fitted marginal association of discount with profit becomes more negative as sales increase, holding the other modeled predictors constant. Market and product sub-category differences were also important in the reported model.

This suggests a business opportunity to evaluate high-value order discount policies and investigate product categories associated with lower profit. These are associations from an observational dataset, not causal estimates.

## Limitations

- The reported R² values for OLS and WLS use different weighting schemes and should not be interpreted as a direct out-of-sample accuracy comparison.
- The diagnostic plots show remaining tail departures; a reported nonsignificant variance test does not prove that all assumptions are satisfied.
- Independence was assumed in the original analysis; repeated customers, orders and temporal structure may introduce dependence.
- The model was evaluated primarily on its observed sample, not an independent holdout.
- The original prepared workbook is missing from this repository; the results are those reported in the original academic poster, not independently reproduced.

## Tools

R, dplyr, ggplot2, GGally, car, lmtest, MASS, modelsummary, sandwich, olsrr and ppcor.

## Repository Contents

- `retail_profit_analysis.R` — main historical analytical workflow.
- `figures/` — original poster visualizations extracted for documentation.
- `research_poster.pdf` — original academic research poster.
- `data/README.md` — input workbook requirements.

## How to Run

Install the required packages in R (if not installed):

```r
install.packages(c("dplyr", "writexl", "ggplot2", "GGally", "e1071",
  "car", "knitr", "modelsummary", "tidyverse", "lmtest", "MASS",
  "corrplot", "sandwich", "olsrr", "ppcor", "lm.beta", "readxl"))
```

Place the original prepared workbook in `data/sales_data.xlsx`, open R with the repository root as the working directory, and run:

```r
source("retail_profit_analysis.R")
```

The script is the more comprehensive of the two supplied versions. Only the local workbook path, a course-title typo and the package namespace for the optional standardized-coefficients call were adjusted; the statistical workflow was not rerun or changed.

## Learning Outcomes

This project developed our ability to assess regression assumptions, investigate influential data points, choose an appropriate model specification, interpret interaction effects and translate statistical evidence into actionable business questions.
