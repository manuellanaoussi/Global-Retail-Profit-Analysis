## =============================================================================
## Project Title: Identifying the Key Drivers of Profit in a Global Retail Setting 
## =============================================================================
## Course: STAT 7210 Applied Regression Analysis
## Lecturer: Dr. Lauren Matheny
## Group Members:
##        Niya Antoine
##        Manuella Naoussi
##
## Sections:
##   1.  Libraries
##   2.  Data Loading and Preparation
##   3.  Exploratory Data Analysis
##   4.  Full Model
##   5.  Assumption Checking
##   6.  Outliers Detection
##   7.  Transformation and assumption reassessment
##   8.  Weighted Least Squares (WLS) for heteroscedasticity
##   9.  Variable selection (Forward & Backward)
##   10. Interaction assessment
##   12. Final model & interpretation
## =============================================================================


# ==============================================================================
# 1. LIBRARIES
# ==============================================================================

library(dplyr)
library(writexl)
library(ggplot2)
library(GGally)
library(e1071)
library(car)
library(knitr)
library(modelsummary)
library(tidyverse)
library(lmtest)       # BP test
library(MASS)         # Box-Cox
library(corrplot)     # Correlation plots
library(sandwich)     # Robust (HC) standard errors
library(olsrr)        # Cook's D plot


# ==============================================================================
# 2. DATA LOADING & PREPARATION
# ==============================================================================

sale_data <- readxl::read_xlsx(
  "data/sales_data.xlsx"
)

## Convert fields to factors
sale_data$Category       <- as.factor(sale_data$Category)
sale_data$Country        <- as.factor(sale_data$Country)
sale_data$City           <- as.factor(sale_data$City)
sale_data$Segment        <- as.factor(sale_data$Segment)
sale_data$Market         <- as.factor(sale_data$Market)
sale_data$Region         <- as.factor(sale_data$Region)
sale_data$State          <- as.factor(sale_data$State)
sale_data$Sub.Category   <- as.factor(sale_data$Sub.Category)
sale_data$Ship.Mode      <- as.factor(sale_data$Ship.Mode)
sale_data$Order.Priority <- as.factor(sale_data$Order.Priority)

str(sale_data)


# ==============================================================================
# 3. EXPLORATORY DATA ANALYSIS (EDA)
# ==============================================================================

## ── a. Univariate Analysis — Numeric Variables ────────────────────────────────
numeric_vars <- sale_data[, c("Profit", "Sales", "Quantity", "Discount", "Shipping.Cost")]

summary_table <- data.frame(
  Variable        = names(numeric_vars),
  Mean            = sapply(numeric_vars, mean,   na.rm = TRUE),
  Median          = sapply(numeric_vars, median, na.rm = TRUE),
  SD              = sapply(numeric_vars, sd,     na.rm = TRUE),
  Variance        = sapply(numeric_vars, var,    na.rm = TRUE),
  Min             = sapply(numeric_vars, min,    na.rm = TRUE),
  Max             = sapply(numeric_vars, max,    na.rm = TRUE),
  N               = sapply(numeric_vars, function(x) sum(!is.na(x))),
  Percent_Missing = sapply(numeric_vars, function(x) mean(is.na(x)) * 100)
)
print(summary_table)

### Histograms
par(mfrow = c(2, 3), mar = c(3, 3, 2, 1))
for (i in names(numeric_vars)) {
  hist(numeric_vars[[i]],
       main = paste("Histogram of", i),
       col  = "lightblue", border = "white")
}
par(mfrow = c(1, 1))

### Boxplots
boxplot(sale_data[c("Profit", "Sales", "Quantity", "Discount", "Shipping.Cost")],
        main = "Boxplots of Key Variables",
        col  = "lightgreen", las = 2)

## ── a. Univariate Analysis — Categorical Variables ────────────────────────────
categorical_vars <- c("Category", "Market", "Order.Priority",
                      "Segment", "Ship.Mode", "Sub.Category")

cat_summary <- function(x) {
  data.frame(
    Level   = names(table(x)),
    Count   = as.numeric(table(x)),
    Percent = round(prop.table(table(x)) * 100, 2)
  )
}

for (v in categorical_vars) {
  cat("\n\nVariable:", v, "\n")
  print(cat_summary(sale_data[[v]]))
}

### Boxplots of Profit by categorical variables
for (v in categorical_vars) {
  p <- ggplot(sale_data, aes(x = .data[[v]], y = Profit)) +
    geom_boxplot(fill = "skyblue") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
    labs(title = paste("Profit by", v))
  print(p)
}

## ── b. Bivariate Analysis — Correlation Matrix ────────────────────────────────
numeric_vars_df <- data.frame(lapply(numeric_vars, as.numeric))

GGally::ggpairs(
  numeric_vars_df,
  upper = list(continuous = "cor"),
  lower = list(continuous = "points"),
  diag  = list(continuous = "densityDiag"),
  title = "Profit vs Continuous Variables"
)


# ==============================================================================
# 4. FULL MODEL (baseline — fit on all sale_data)
# ==============================================================================

full_model <- lm(Profit ~ Sales + Quantity + Discount + Shipping.Cost +
                   Market + Order.Priority +
                   Segment + Ship.Mode + Sub.Category,
                 data = sale_data)

summary(full_model)


# ==============================================================================
# 5. ASSUMPTION CHECKING — FULL MODEL
# ==============================================================================

sale_data$fitted_full   <- fitted(full_model)
sale_data$rstudent_full <- rstudent(full_model)

## ── a. Linearity: Residuals vs Fitted ────────────────────────────────────────
ggplot(sale_data, aes(x = fitted_full, y = rstudent_full,
                      color = abs(rstudent_full) > 2)) +
  geom_point(alpha = 0.4) +
  geom_hline(yintercept = c(-2, 0, 2),
             linetype = c("dashed", "solid", "dashed"),
             color    = c("blue", "black", "blue")) +
  scale_color_manual(values = c("gray50", "red")) +
  labs(title = "Residuals vs Fitted — Full Model",
       x = "Fitted Values", y = "R-Student Residuals") +
  theme_minimal() + theme(legend.position = "none")

## ── b. Normality: QQ Plot ────────────────────────────────────────────────────
ggplot(sale_data, aes(sample = rstudent_full)) +
  stat_qq(size = 0.8, color = "black") +
  stat_qq_line(color = "blue", linewidth = 0.8) +
  labs(title = "Q–Q Plot of R-Student Residuals — Full Model",
       x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_minimal()
## Shapiro-Wilk is not applicable here (n > 5000)

## ── c. Constant Variance: Breusch–Pagan Test ─────────────────────────────────
bp_full <- bptest(full_model, studentize = TRUE)
print(bp_full)

## ── d. Multicollinearity: VIF ────────────────────────────────────────────────
alias(full_model)
vif_full <- car::vif(full_model)
print(vif_full)


# ==============================================================================
# 6. OUTLIER DETECTION (on full model / full dataset)
# ==============================================================================

## ── Cook's Distance ───────────────────────────────────────────────────────────
cd1 <- tibble(`Cook's D` = cooks.distance(full_model),
              Obs        = seq(nrow(sale_data)))
cd1 |> dplyr::filter(`Cook's D` > 1)

olsrr::ols_plot_cooksd_chart(full_model)

## ── Full Influence Diagnostics ────────────────────────────────────────────────
n_full <- nrow(sale_data)
p_full <- length(coef(full_model))

data_influence <- sale_data %>%
  mutate(
    obs         = row_number(),
    leverage    = hatvalues(full_model),
    cooks_d     = cooks.distance(full_model),
    dffits_val  = dffits(full_model),
    dfbetas_max = apply(dfbetas(full_model), 1, function(x) max(abs(x)))
  )

outliers <- data_influence %>%
  filter(
    abs(rstudent_full) > 2                       &
      leverage           > (2 * p_full / n_full)   &
      cooks_d            > 1                        &
      abs(dffits_val)    > (2 * sqrt(p_full / n_full)) &
      dfbetas_max        > (2 / sqrt(n_full))
  ) %>%
  dplyr::select(obs, Profit, rstudent_full, leverage,
                cooks_d, dffits_val, dfbetas_max) %>%
  arrange(desc(cooks_d))

kable(outliers, caption = "Influential Observations (All Thresholds)")

## Store outlier indices
outlier_obs <- outliers$obs
cat("Outlier row indices:", outlier_obs, "\n")

## ── Sensitivity Analysis ──────────────────────────────────────────────────────
all_sets <- list(
  "All data"           = c(),
  "Remove top outlier" = outlier_obs[1],
  "Remove top 2"       = outlier_obs[1:min(2, length(outlier_obs))],
  "Remove all flagged" = outlier_obs
)

models_sensitivity <- lapply(all_sets, function(remove_idx) {
  data_temp <- if (length(remove_idx) > 0) sale_data[-remove_idx, ] else sale_data
  lm(Profit ~ Sales + Quantity + Discount + Shipping.Cost +
       Market + Order.Priority + Segment + Ship.Mode + Sub.Category,
     data = data_temp)
})

modelsummary(
  models_sensitivity,
  statistic = "({std.error})",
  gof_map   = tibble::tribble(
    ~raw,        ~clean,  ~fmt,
    "r.squared", "R²",    5,
    "sigma",     "Sigma", 5
  )
)

## Decision: remove all flagged outliers
clean_data <- sale_data[-outlier_obs, ]
cat("Rows removed:", length(outlier_obs),
    "| Remaining rows:", nrow(clean_data), "\n")


# ==============================================================================
# 7. TRANSFORMATIONS (on clean_data)
# ==============================================================================
## Profit contains negative values, so all transforms require a shift first.
## These are attempted to resolve heteroscedasticity before moving to WLS.

## ── 7a. Box-Cox Transformation ───────────────────────────────────────────────
min_profit            <- min(clean_data$Profit, na.rm = TRUE)
clean_data$Profit_shifted <- if (min_profit <= 0) {
  clean_data$Profit + abs(min_profit) + 1
} else {
  clean_data$Profit
}

model_for_bc <- lm(Profit_shifted ~ Sales + Quantity + Discount + Shipping.Cost +
                     Market + Order.Priority + Segment + Ship.Mode + Sub.Category,
                   data = clean_data)

bc     <- boxcox(model_for_bc, plotit = TRUE)
lambda <- bc$x[which.max(bc$y)]
cat("Box-Cox lambda:", lambda, "\n")

clean_data$bc_Profit <- if (abs(lambda) < 0.01) {
  log(clean_data$Profit_shifted)
} else {
  (clean_data$Profit_shifted ^ lambda - 1) / lambda
}

boxcox_model <- lm(bc_Profit ~ Sales + Quantity + Discount + Shipping.Cost +
                     Market + Order.Priority + Segment + Ship.Mode + Sub.Category,
                   data = clean_data)
summary(boxcox_model)

clean_data$fitted_bc   <- fitted(boxcox_model)
clean_data$rstudent_bc <- rstudent(boxcox_model)

ggplot(clean_data, aes(x = fitted_bc, y = rstudent_bc,
                       color = abs(rstudent_bc) > 2)) +
  geom_point(alpha = 0.4) +
  geom_hline(yintercept = c(-2, 0, 2),
             linetype = c("dashed", "solid", "dashed")) +
  scale_color_manual(values = c("gray50", "red")) +
  labs(title = "Residuals vs Fitted — Box-Cox Model",
       x = "Fitted Values", y = "R-Student Residuals") +
  theme_minimal() + theme(legend.position = "none")

ggplot(clean_data, aes(sample = rstudent_bc)) +
  stat_qq(size = 0.8) + stat_qq_line(color = "blue") +
  labs(title = "Q–Q Plot — Box-Cox Model") + theme_minimal()

bptest(boxcox_model, studentize = TRUE)


## ── 7b. Log Transformation ───────────────────────────────────────────────────
## Shift and log-transform using clean_data min only
clean_data$log_Profit <- log(clean_data$Profit - min(clean_data$Profit) + 1)

log_model <- lm(log_Profit ~ Sales + Quantity + Discount + Shipping.Cost +
                  Market + Order.Priority + Segment + Ship.Mode + Sub.Category,
                data = clean_data)
summary(log_model)

ggplot(mapping = aes(sample = rstudent(log_model))) +
  stat_qq(size = 0.8) + stat_qq_line(color = "blue") +
  labs(title = "Q–Q Plot — Log Model") + theme_minimal()

ggplot(mapping = aes(x = fitted(log_model), y = rstudent(log_model))) +
  geom_point(alpha = 0.3, color = "steelblue") +
  geom_hline(yintercept = c(-2, 0, 2),
             linetype = c("dashed", "solid", "dashed")) +
  labs(title = "Residuals vs Fitted — Log Model",
       x = "Fitted Values", y = "R-Student Residuals") +
  theme_minimal()

bptest(log_model, studentize = TRUE)


## ── 7c. Square Root Transformation ──────────────────────────────────────────
## Shift and sqrt-transform using clean_data min only
clean_data$sqrt_Profit <- sqrt(clean_data$Profit - min(clean_data$Profit) + 1)

sqrt_model <- lm(sqrt_Profit ~ Sales + Quantity + Discount + Shipping.Cost +
                   Market + Order.Priority + Segment + Ship.Mode + Sub.Category,
                 data = clean_data)
summary(sqrt_model)

ggplot(mapping = aes(sample = rstudent(sqrt_model))) +
  stat_qq(size = 0.8) + stat_qq_line(color = "blue") +
  labs(title = "Q–Q Plot — Square Root Model") + theme_minimal()

ggplot(mapping = aes(x = fitted(sqrt_model), y = rstudent(sqrt_model))) +
  geom_point(alpha = 0.3, color = "steelblue") +
  geom_hline(yintercept = c(-2, 0, 2),
             linetype = c("dashed", "solid", "dashed")) +
  labs(title = "Residuals vs Fitted — Square Root Model",
       x = "Fitted Values", y = "R-Student Residuals") +
  theme_minimal()

bptest(sqrt_model, studentize = TRUE)


## ── 7d. Yeo-Johnson Transformation ──────────────────────────────────────────
## Handles negatives natively: no shift needed
pt        <- powerTransform(clean_data$Profit, family = "yjPower")
lambda_yj <- pt$lambda
cat("Yeo-Johnson lambda:", lambda_yj, "\n")

clean_data$yj_Profit <- yjPower(clean_data$Profit, lambda_yj)

yj_model <- lm(yj_Profit ~ Sales + Quantity + Discount + Shipping.Cost +
                 Market + Order.Priority + Segment + Ship.Mode + Sub.Category,
               data = clean_data)
summary(yj_model)

ggplot(mapping = aes(sample = rstudent(yj_model))) +
  stat_qq(size = 0.8) + stat_qq_line(color = "blue") +
  labs(title = "Q–Q Plot — Yeo-Johnson Model") + theme_minimal()

ggplot(mapping = aes(x = fitted(yj_model), y = rstudent(yj_model))) +
  geom_point(alpha = 0.3, color = "steelblue") +
  geom_hline(yintercept = c(-2, 0, 2),
             linetype = c("dashed", "solid", "dashed")) +
  labs(title = "Residuals vs Fitted — Yeo-Johnson Model",
       x = "Fitted Values", y = "R-Student Residuals") +
  theme_minimal()

bptest(yj_model, studentize = TRUE)


# ==============================================================================
# 8. WEIGHTED LEAST SQUARES (WLS)
# ==============================================================================
## Transformations did not resolve heteroscedasticity.
## WLS directly models non-constant variance by downweighting high-variance obs.
# ==============================================================================

## Fit OLS on clean_data — used solely to derive weights
ols_clean <- lm(Profit ~ Sales + Quantity + Discount + Shipping.Cost +
                  Market + Order.Priority + Segment + Ship.Mode + Sub.Category,
                data = clean_data)

## Compute weights once — named distinctly to avoid accidental overwrite
wts_wls <- 1 / (abs(fitted(ols_clean)) + 1)   # +1 avoids division by zero

## Fit WLS model
wls_model_fitted <- lm(Profit ~ Sales + Quantity + Discount + Shipping.Cost +
                         Market + Order.Priority + Segment + Ship.Mode + Sub.Category,
                       data    = clean_data,
                       weights = wts_wls)

summary(wls_model_fitted)

## ── Assumption Checks — WLS Model ────────────────────────────────────────────
clean_data$fitted_wls   <- fitted(wls_model_fitted)
clean_data$rstudent_wls <- rstudent(wls_model_fitted)

### Residuals vs Fitted
ggplot(clean_data, aes(x = fitted_wls, y = rstudent_wls,
                       color = abs(rstudent_wls) > 2)) +
  geom_point(alpha = 0.4) +
  geom_hline(yintercept = c(-2, 0, 2),
             linetype = c("dashed", "solid", "dashed")) +
  scale_color_manual(values = c("gray50", "red")) +
  labs(title = "Residuals vs Fitted — WLS Model",
       x = "Fitted Values", y = "R-Student Residuals") +
  theme_minimal() + theme(legend.position = "none")

### QQ Plot
ggplot(clean_data, aes(sample = rstudent_wls)) +
  stat_qq(size = 0.8) + stat_qq_line(color = "blue") +
  labs(title = "Q–Q Plot — WLS Model") + theme_minimal()

### Breusch-Pagan
bp_wls <- bptest(wls_model_fitted, studentize = TRUE)
print(bp_wls)

### VIF
vif_wls <- car::vif(wls_model_fitted)
print(vif_wls)


# ==============================================================================
# 9. VARIABLE SELECTION — Forward & Backward (all meaningful predictors)
# ==============================================================================
## Excluded: Row.ID, Order.ID, Customer.ID, Customer.Name, Product.ID,
##           Product.Name, Order.Date, Ship.Date, 记录数 (record count field)
##           — identifiers, names, and dates carry no predictive signal
## Excluded geography: Region, Country, City, State — Market captures geography
## Excluded: Market2 — redundant broader grouping of Market
## Excluded: transformed Profit columns added in Section 7
## Added vs previous model: Category, Year, weeknum
# ==============================================================================

## Convert remaining character columns to factors on clean_data
clean_data$Category       <- as.factor(clean_data$Category)
clean_data$Segment        <- as.factor(clean_data$Segment)
clean_data$Market         <- as.factor(clean_data$Market)
clean_data$Sub.Category   <- as.factor(clean_data$Sub.Category)
clean_data$Ship.Mode      <- as.factor(clean_data$Ship.Mode)
clean_data$Order.Priority <- as.factor(clean_data$Order.Priority)

## Year and weeknum treated as numeric (continuous trend/seasonality signals)

## Null and full WLS models for stepwise scope
null_wls <- lm(Profit ~ 1,
               data    = clean_data,
               weights = wts_wls)

full_wls_all <- lm(Profit ~ Sales + Quantity + Discount + Shipping.Cost +
                     Market + Order.Priority + Segment +
                     Ship.Mode + Sub.Category + Category +
                     Year + weeknum,
                   data    = clean_data,
                   weights = wts_wls)

summary(full_wls_all)

## ── Backward Selection ────────────────────────────────────────────────────────
cat("\n===== BACKWARD SELECTION =====\n")
model_backward <- step(full_wls_all, direction = "backward", trace = 1)
summary(model_backward)

## ── Forward Selection ─────────────────────────────────────────────────────────
cat("\n===== FORWARD SELECTION =====\n")
model_forward <- step(null_wls,
                      scope     = formula(full_wls_all),
                      direction = "forward",
                      trace     = 1)
summary(model_forward)

## ── Compare All ───────────────────────────────────────────────────────────────
modelsummary(
  list(
    "WLS Full" = full_wls_all,
    "Backward" = model_backward,
    "Forward"  = model_forward
  ),
  statistic = "({std.error})",
  stars     = TRUE,
  gof_map   = tibble::tribble(
    ~raw,        ~clean,  ~fmt,
    "r.squared", "R²",    4,
    "AIC",       "AIC",   2,
    "sigma",     "Sigma", 4
  ),
  title = "Variable Selection — Full vs Backward vs Forward"
)

## ── Assumption Checks on Both Selected Models ─────────────────────────────────
for (nm in c("Backward", "Forward")) {
  m <- if (nm == "Backward") model_backward else model_forward
  
  cat("\n--- BP Test:", nm, "---\n")
  print(bptest(m, studentize = TRUE))
  
  plot(fitted(m), rstudent(m),
       main = paste("Residuals vs Fitted —", nm),
       xlab = "Fitted Values", ylab = "R-Student Residuals",
       col  = ifelse(abs(rstudent(m)) > 2, "red", "gray50"),
       pch  = 16, cex = 0.5)
  abline(h = c(-2, 0, 2), lty = c(2, 1, 2),
         col = c("blue", "black", "blue"))
  
  qqnorm(rstudent(m), main = paste("QQ —", nm),
         pch = 16, cex = 0.5, col = "gray30")
  qqline(rstudent(m), col = "blue", lwd = 1.5)
}

## ── Set Selected Model ────────────────────────────────────────────────────────
## Both selections gave the same model
selected_model <- model_backward
cat("\nProceeding with:", deparse(formula(selected_model)), "\n")


# ==============================================================================
# 10. INTERACTION ASSESSMENT
# ==============================================================================
## Discount × Sales: high discount on large orders may drive disproportionate
## profit loss beyond what an additive model captures.

model_interact <- lm(Profit ~ Sales * Discount + Quantity + Shipping.Cost +
                       Market + Order.Priority + Segment + Ship.Mode + Sub.Category + Year,
                     data    = clean_data,
                     weights = wts_wls)   # same weight vector throughout

summary(model_interact)

## F-test: interaction vs selected additive model
AIC(selected_model, model_interact)


# ==============================================================================
# 11. FINAL MODEL SUMMARY & INTERPRETATION
# ==============================================================================
##   wls_model_fitted  — WLS, no selection
##   selected_model    — after backward/forward selection
##   model_interact    — includes Sales × Discount interaction

final_model <- model_interact

cat("\n===== FINAL MODEL SUMMARY =====\n")
summary(final_model)

## Coefficient table with robust (HC3) standard errors
cat("\n===== ROBUST STANDARD ERRORS (HC3) =====\n")
print(coeftest(final_model, vcov = vcovHC(final_model, type = "HC3")))

## ── Final Assumption Checks ───────────────────────────────────────────────────
clean_data$fitted_final   <- fitted(final_model)
clean_data$rstudent_final <- rstudent(final_model)

### Residuals vs Fitted
ggplot(clean_data, aes(x = fitted_final, y = rstudent_final,
                       color = abs(rstudent_final) > 2)) +
  geom_point(alpha = 0.4) +
  geom_hline(yintercept = c(-2, 0, 2),
             linetype = c("dashed", "solid", "dashed")) +
  scale_color_manual(values = c("gray50", "red")) +
  labs(title = "Residuals vs Fitted — Final Model",
       x = "Fitted Values", y = "R-Student Residuals") +
  theme_minimal() + theme(legend.position = "none")

### QQ Plot
ggplot(clean_data, aes(sample = rstudent_final)) +
  stat_qq(size = 0.8) + stat_qq_line(color = "blue") +
  labs(title = "Q–Q Plot — Final Model") + theme_minimal()

### Breusch-Pagan
cat("\n===== BREUSCH-PAGAN TEST — FINAL MODEL =====\n")
print(bptest(final_model, studentize = TRUE))

### VIF
cat("\n===== VIF — FINAL MODEL =====\n")
print(car::vif(final_model))


# ==============================================================================
# 12. Partial Correlations and Coefficient Standardization
# ==============================================================================

library(ppcor)

## Profit and Sales, controlling for all other continuous predictors
partial.sales <- pcor.test(clean_data$Profit,
                           clean_data$Sales,
                           c(clean_data$Quantity,
                             clean_data$Discount,
                             clean_data$Shipping.Cost))
partial.sales

## Profit and Discount, controlling for all other continuous predictors
partial.discount <- pcor.test(clean_data$Profit,
                              clean_data$Discount,
                              c(clean_data$Sales,
                                clean_data$Quantity,
                                clean_data$Shipping.Cost))
partial.discount

## Profit and Quantity, controlling for all other continuous predictors
partial.quantity <- pcor.test(clean_data$Profit,
                              clean_data$Quantity,
                              c(clean_data$Sales,
                                clean_data$Discount,
                                clean_data$Shipping.Cost))
partial.quantity

## Profit and Shipping.Cost, controlling for all other continuous predictors
partial.shipping <- pcor.test(clean_data$Profit,
                              clean_data$Shipping.Cost,
                              c(clean_data$Sales,
                                clean_data$Quantity,
                                clean_data$Discount))
partial.shipping

# ==============================================================================
# Summary Table
# ==============================================================================

partial_summary <- data.frame(
  Predictor  = c("Sales", "Discount", "Quantity", "Shipping.Cost"),
  Partial_r  = c(partial.sales$estimate,
                 partial.discount$estimate,
                 partial.quantity$estimate,
                 partial.shipping$estimate),
  Partial_r2 = c(partial.sales$estimate^2,
                 partial.discount$estimate^2,
                 partial.quantity$estimate^2,
                 partial.shipping$estimate^2),
  p_value    = c(partial.sales$p.value,
                 partial.discount$p.value,
                 partial.quantity$p.value,
                 partial.shipping$p.value)
)

kable(partial_summary,
      digits  = 4,
      caption = "Partial Correlations with Profit — Controlling for All Other Continuous Predictors")




## ── Standardized coefficients ───────────────────────────────────────────────────────────────
std_model <- lm.beta::lm.beta(final_model)
summary(std_model)