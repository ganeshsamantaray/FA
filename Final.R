

setwd("C:/Users/Devi Prasad/OneDrive/Desktop/MM2527104_Devi Prasad_Financial Analytics")


# ============================================================================
# Q31  [Descriptive Analytics]
# ============================================================================
# QUESTION
# Calculate summary statistics for a numeric vector of daily returns: mean,
# median, standard deviation, variance, minimum, maximum and quartiles.
# Interpret the standard deviation.
# Data: R vector `daily_ret` is supplied in `Q31.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q31_input <- readRDS("Q31.RDS")

# Summary statistics
summary_table <- data.frame(
  Statistic = c("Mean", "Median", "SD", "Variance", "Minimum", "Maximum", "Q1", "Q3"),
  Value = c(mean(Q31_input), median(Q31_input), sd(Q31_input), var(Q31_input),
            min(Q31_input), max(Q31_input),
            quantile(Q31_input, 0.25), quantile(Q31_input, 0.75))
)
summary_table$Value <- round(summary_table$Value, 6)

Q31_Output <- list(Results = summary_table)
Q31_Output

saveRDS(Q31_Output, "Q31_Output.RDS")

# ANSWER AND INTERPRETATION
# Mean = 0.10%, median = 0.04%, SD = 1.14%, variance = 0.00013, minimum =
# -3.01%, maximum = 3.22%, Q1 = -0.69%, Q3 = 0.80%.
# The SD of 1.14% shows how far daily returns typically move from the 0.10%
# mean. Daily risk is much larger than the average daily return. Annualised,
# the SD is about 18.1%.


# ============================================================================
# Q32  [Descriptive Analytics]
# ============================================================================
# QUESTION
# Create a frequency table for a categorical variable `rating` and calculate
# the proportion in each rating category.
# Data: Data frame `borrowers` in `Q32.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q32_input <- readRDS("Q32.RDS")

# Counts and proportions
freq <- table(Q32_input$rating)
rating_table <- data.frame(
  Rating = names(freq),
  Count = as.vector(freq),
  Proportion = round(as.vector(prop.table(freq)), 4)
)

Q32_Output <- list(Results = rating_table)
Q32_Output

saveRDS(Q32_Output, "Q32_Output.RDS")

# ANSWER AND INTERPRETATION
# A = 36 (15.00%), B = 53 (22.08%), C = 69 (28.75%), D = 57 (23.75%), E = 25
# (10.42%). Total = 240 borrowers.
# C is the most common rating and E the least common. About 34% of borrowers
# are rated D or E.


# ============================================================================
# Q33  [Correlation Analytics]
# ============================================================================
# QUESTION
# Calculate the correlation matrix for `RELIANCE`, `TCS`, `INFY` and `SBIN`
# returns. Identify the pair with the strongest positive correlation.
# Data: Data frame `stock_returns` in `Q33.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q33_input <- readRDS("Q33.RDS")

# Correlation matrix
cor_matrix <- cor(Q33_input[, c("RELIANCE", "TCS", "INFY", "SBIN")])

# Keep each pair once, then find the largest correlation
upper <- cor_matrix
upper[lower.tri(upper, diag = TRUE)] <- NA
pos <- which(upper == max(upper, na.rm = TRUE), arr.ind = TRUE)
strongest_pair <- data.frame(
  Stock1 = rownames(upper)[pos[1, 1]],
  Stock2 = colnames(upper)[pos[1, 2]],
  Correlation = round(max(upper, na.rm = TRUE), 4)
)

Q33_Output <- list(Results = round(cor_matrix, 4), Selection = strongest_pair)
Q33_Output

saveRDS(Q33_Output, "Q33_Output.RDS")

# ANSWER AND INTERPRETATION
# RELIANCE and TCS have the strongest positive correlation, r = 0.8922. The
# two stocks move closely together, so holding both gives little
# diversification.
# All other pairs are close to zero (between -0.05 and 0.05), so INFY and SBIN
# diversify better in this data.


# ============================================================================
# Q34  [Regression Analytics]
# ============================================================================
# QUESTION
# Fit a simple linear regression of loan amount on annual income using `lm()`.
# Extract and interpret the income coefficient.
# Data: Data frame `loan_data` in `Q34.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q34_input <- readRDS("Q34.RDS")

# Simple linear regression
model <- lm(loan_amnt ~ annual_inc, data = Q34_input)
income_coef <- coef(model)["annual_inc"]

Q34_Output <- list(
  Results = summary(model)$coefficients,
  Income_Coefficient = income_coef,
  Effect_per_1_lakh = income_coef * 100000,
  R_squared = summary(model)$r.squared
)
Q34_Output

saveRDS(Q34_Output, "Q34_Output.RDS")

# ANSWER AND INTERPRETATION
# Loan amount = 51,766 + 0.2767 x annual income. R-squared = 0.7786.
# Each extra Re 1 of annual income is associated with about Re 0.28 more loan,
# or about Rs 27,674 more for every extra Rs 1 lakh of income. The coefficient
# is significant (p < 0.001). Income alone explains about 78% of the variation
# in loan amount.


# ============================================================================
# Q35  [Regression Analytics]
# ============================================================================
# QUESTION
# Fit a multiple linear regression of loan amount on annual income, DTI and
# credit score. Interpret the income coefficient, controlling for the other
# predictors.
# Data: Data frame `loan_data` in `Q35.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q35_input <- readRDS("Q35.RDS")

# Multiple linear regression
model <- lm(loan_amnt ~ annual_inc + dti + credit_score, data = Q35_input)
income_coef <- coef(model)["annual_inc"]

Q35_Output <- list(
  Results = summary(model)$coefficients,
  Income_Coefficient = income_coef,
  Effect_per_1_lakh = income_coef * 100000
)
Q35_Output

saveRDS(Q35_Output, "Q35_Output.RDS")

# ANSWER AND INTERPRETATION
# Loan amount = -6,672 + 0.2762 x annual income - 1,672.59 x DTI + 142.65 x
# credit score.
# Holding DTI and credit score constant, every extra Rs 1 lakh of annual
# income is associated with about Rs 27,619 more loan (p < 0.001).
# DTI is also significant and negative (p = 0.0005). Credit score is not
# significant at 5% (p = 0.149).


# ============================================================================
# Q36  [Regression Analytics]
# ============================================================================
# QUESTION
# Use `summary()` to report adjusted R-squared and the global F-test p-value
# for a multiple regression model.
# Data: Use `loan_data` in `Q35.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q36_input <- readRDS("Q35.RDS")

# Fit the model and read adjusted R-squared and the F-test from summary()
model <- lm(loan_amnt ~ annual_inc + dti + credit_score, data = Q36_input)
s <- summary(model)
f <- s$fstatistic
p_value <- pf(f[["value"]], f[["numdf"]], f[["dendf"]], lower.tail = FALSE)

Q36_Output <- list(
  Adjusted_R_squared = s$adj.r.squared,
  F_statistic = f,
  F_test_p_value = p_value
)
Q36_Output

saveRDS(Q36_Output, "Q36_Output.RDS")

# ANSWER AND INTERPRETATION
# Adjusted R-squared = 0.7851. F = 426.06 on 3 and 346 degrees of freedom,
# p-value = 8.74e-116.
# The model explains about 78.5% of the variation in loan amount after
# adjusting for the number of predictors. The p-value is far below 0.05, so
# the predictors are jointly significant.


# ============================================================================
# Q37  [Regression Analytics]
# ============================================================================
# QUESTION
# Generate fitted values and residuals from a multiple regression model.
# Calculate RMSE.
# Data: Use `loan_data` in `Q35.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q37_input <- readRDS("Q35.RDS")

# Fitted values, residuals and RMSE
model <- lm(loan_amnt ~ annual_inc + dti + credit_score, data = Q37_input)
fit_table <- data.frame(
  Actual = Q37_input$loan_amnt,
  Fitted = fitted(model),
  Residual = residuals(model)
)
rmse <- sqrt(mean(fit_table$Residual^2))

Q37_Output <- list(Results = fit_table, RMSE = rmse)
head(Q37_Output$Results)
Q37_Output$RMSE

saveRDS(Q37_Output, "Q37_Output.RDS")

# ANSWER AND INTERPRETATION
# RMSE = Rs 93,438.58.
# The model's predicted loan amounts typically miss the actual amounts by
# about Rs 93,439. A positive residual means the actual loan was higher than
# predicted, and a negative residual means it was lower.


# ============================================================================
# Q38  [Regression Analytics]
# ============================================================================
# QUESTION
# Fit a logistic regression for binary default status using DTI and credit
# score. Use `glm(..., family=binomial)`.
# Data: Data frame `default_data` in `Q38.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q38_input <- readRDS("Q38.RDS")

# Logistic regression
model <- glm(default_status ~ dti + credit_score, data = Q38_input, family = binomial)

Q38_Output <- list(
  Results = summary(model)$coefficients,
  AIC = AIC(model)
)
Q38_Output

saveRDS(Q38_Output, "Q38_Output.RDS")

# ANSWER AND INTERPRETATION
# Log-odds of default = -1.5106 + 0.0576 x DTI - 0.0047 x credit score. AIC =
# 191.28.
# Higher DTI raises the likelihood of default, and the effect is significant
# (p = 0.0013). A higher credit score is linked to lower default risk, but the
# effect is not significant in this data (p = 0.201).


# ============================================================================
# Q39  [Regression Analytics]
# ============================================================================
# QUESTION
# Exponentiate logistic regression coefficients and interpret the odds ratio
# for DTI.
# Data: Use `default_data` in `Q38.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q39_input <- readRDS("Q38.RDS")

# Odds ratios with 95% confidence limits
model <- glm(default_status ~ dti + credit_score, data = Q39_input, family = binomial)
odds_table <- exp(cbind(Odds_Ratio = coef(model), confint.default(model)))

Q39_Output <- list(
  Results = odds_table,
  DTI_Odds_Ratio = odds_table["dti", "Odds_Ratio"]
)
Q39_Output

saveRDS(Q39_Output, "Q39_Output.RDS")

# ANSWER AND INTERPRETATION
# DTI odds ratio = 1.0593 (95% CI 1.0228 to 1.0970).
# Holding credit score constant, a 1-unit rise in DTI raises the odds of
# default by about 5.9%. The interval does not include 1, so the effect is
# significant. This is a change in odds, not in probability.
# Credit score odds ratio = 0.9953. Its interval includes 1, so it is not
# significant.


# ============================================================================
# Q40  [Regression Analytics]
# ============================================================================
# QUESTION
# Generate predicted default probabilities and classify observations using a
# 0.50 cut-off. Create a confusion matrix.
# Data: Use `default_data` in `Q38.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q40_input <- readRDS("Q38.RDS")

# Predicted probabilities and classes at a 0.50 cut-off
model <- glm(default_status ~ dti + credit_score, data = Q40_input, family = binomial)
prob <- predict(model, type = "response")
pred_class <- ifelse(prob >= 0.50, 1, 0)

# Confusion matrix
conf_matrix <- table(
  Predicted = factor(pred_class, levels = c(0, 1)),
  Actual = factor(Q40_input$default_status, levels = c(0, 1))
)
TN <- conf_matrix["0", "0"]
FN <- conf_matrix["0", "1"]
FP <- conf_matrix["1", "0"]
TP <- conf_matrix["1", "1"]
metric_table <- c(
  Accuracy = (TP + TN) / sum(conf_matrix),
  Precision = TP / (TP + FP),
  Recall = TP / (TP + FN),
  Specificity = TN / (TN + FP)
)

Q40_Output <- list(
  Confusion_Matrix = conf_matrix,
  Results = round(metric_table, 4),
  Probabilities = prob
)
Q40_Output$Confusion_Matrix
Q40_Output$Results

saveRDS(Q40_Output, "Q40_Output.RDS")

# ANSWER AND INTERPRETATION
# TN = 475, FN = 25, FP = 0, TP = 0. Accuracy = 95%, recall = 0%, specificity
# = 100%.
# Precision is NaN (undefined) because the model predicts no defaults at all.
# This is not a coding error.
# The 95% accuracy is misleading. Only 5% of borrowers defaulted (25 of 500),
# and the model missed every one of them. A 0.50 cut-off is too high for this
# data, so a lower cut-off should be tested.


# ============================================================================
# Q41  [Portfolio Analytics]
# ============================================================================
# QUESTION
# Calculate simple returns from a price series using
# `diff(price)/head(price,-1)` and compare with
# `PerformanceAnalytics::Return.calculate()`.
# Data: Data frame `prices` in `Q41.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q41_input <- readRDS("Q41.RDS")

# Method 1: manual formula
price <- Q41_input$price
manual_ret <- diff(price) / head(price, -1)

# Method 2: PerformanceAnalytics (needs an xts object)
price_xts <- xts(price, order.by = Q41_input$date)
pa_ret <- na.omit(Return.calculate(price_xts, method = "discrete"))

compare_table <- data.frame(
  Date = index(pa_ret),
  Manual = manual_ret,
  PerformanceAnalytics = as.numeric(pa_ret)
)

Q41_Output <- list(
  Results = compare_table,
  Same_Result = all.equal(manual_ret, as.numeric(pa_ret))
)
head(Q41_Output$Results)
Q41_Output$Same_Result

saveRDS(Q41_Output, "Q41_Output.RDS")

# ANSWER AND INTERPRETATION
# Both methods give the same 300 daily returns (all.equal returns TRUE). First
# return = -0.0122%.
# Return.calculate() with method = "discrete" uses the same simple return
# formula. The first price has no previous price, so its NA is removed.


# ============================================================================
# Q42  [Portfolio Analytics]
# ============================================================================
# QUESTION
# Calculate an equal-weight portfolio return series from five asset return
# columns.
# Data: Data frame `returns` in `Q42.RDS`; weights are equal.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q42_input <- readRDS("Q42.RDS")

# Equal weights across the five assets
w <- rep(1 / ncol(Q42_input), ncol(Q42_input))
portfolio_ret <- as.vector(as.matrix(Q42_input) %*% w)

Q42_Output <- list(
  Weights = setNames(w, names(Q42_input)),
  Results = portfolio_ret,
  Mean_Daily_Return = mean(portfolio_ret),
  SD_Daily = sd(portfolio_ret)
)
Q42_Output$Weights
head(Q42_Output$Results)
Q42_Output$Mean_Daily_Return
Q42_Output$SD_Daily

saveRDS(Q42_Output, "Q42_Output.RDS")

# ANSWER AND INTERPRETATION
# Each asset has a weight of 20%. Mean daily portfolio return = 0.0455%, daily
# SD = 0.5097%.
# With equal weights, the portfolio return each day is the simple average of
# the five asset returns.


# ============================================================================
# Q43  [Portfolio Analytics]
# ============================================================================
# QUESTION
# Calculate annualized return and annualized standard deviation using 252
# trading days.
# Data: Portfolio return vector `portfolio_ret` in `Q43.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q43_input <- readRDS("Q43.RDS")

# Annualise using 252 trading days
r <- Q43_input$portfolio_ret
ann_table <- c(
  Annual_Return_Geometric = prod(1 + r)^(252 / length(r)) - 1,
  Annual_Return_Arithmetic = mean(r) * 252,
  Annual_SD = sd(r) * sqrt(252)
)

Q43_Output <- list(Results = round(ann_table, 4))
Q43_Output

saveRDS(Q43_Output, "Q43_Output.RDS")

# ANSWER AND INTERPRETATION
# Annualised return = 11.77% (geometric) or 11.46% (arithmetic). Annualised SD
# = 8.09%.
# The geometric figure includes compounding and matches Return.annualized().
# The SD is multiplied by the square root of 252 because variance grows with
# time.


# ============================================================================
# Q44  [Portfolio Analytics]
# ============================================================================
# QUESTION
# Calculate Sharpe ratio using the supplied annual risk-free rate and
# annualized portfolio return and volatility.
# Data: Data frame `performance` in `Q44.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q44_input <- readRDS("Q44.RDS")

# Sharpe ratio = (annual return - risk-free rate) / annual SD
sharpe <- (Q44_input$annual_return - Q44_input$annual_rf) / Q44_input$annual_sd

Q44_Output <- list(
  Annual_Return = Q44_input$annual_return,
  Annual_Rf = Q44_input$annual_rf,
  Annual_SD = Q44_input$annual_sd,
  Sharpe_Ratio = sharpe
)
Q44_Output

saveRDS(Q44_Output, "Q44_Output.RDS")

# ANSWER AND INTERPRETATION
# Sharpe ratio = (12% - 6%) / 18% = 0.3333.
# The portfolio earned 0.33 units of excess return for each unit of total
# risk. The figure is positive but modest, and should be compared with a
# benchmark or peer.


# ============================================================================
# Q45  [Portfolio Analytics]
# ============================================================================
# QUESTION
# Calculate maximum drawdown from a portfolio return series using
# PerformanceAnalytics.
# Data: Portfolio return vector `portfolio_ret` in `Q45.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q45_input <- readRDS("Q45.RDS")

# The file has no dates, so daily dates are added to make an xts object
r <- Q45_input$portfolio_ret
dates <- seq(as.Date("2025-01-01"), by = "day", length.out = length(r))
r_xts <- xts(r, order.by = dates)

Q45_Output <- list(
  Max_Drawdown = maxDrawdown(r_xts),
  Results = table.Drawdowns(r_xts, top = 3)
)
Q45_Output

saveRDS(Q45_Output, "Q45_Output.RDS")

# ANSWER AND INTERPRETATION
# Maximum drawdown = 6.27%.
# The largest fall from a peak to a later low was 6.27%. The portfolio had not
# recovered this loss by the end of the data. The next largest falls were
# 3.84% and 2.48%.
# Dates in the table are placeholders, so only the depth and number of days
# should be reported.


# ============================================================================
# Q46  [Portfolio Risk]
# ============================================================================
# QUESTION
# Calculate historical 95% VaR and Expected Shortfall from daily portfolio
# returns. State the sign convention used.
# Data: Portfolio return vector `portfolio_ret` in `Q46.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q46_input <- readRDS("Q46.RDS")

# The file has no dates, so daily dates are added to make an xts object
r <- Q46_input$portfolio_ret
dates <- seq(as.Date("2025-01-01"), by = "day", length.out = length(r))
r_xts <- xts(r, order.by = dates)

var_95 <- as.numeric(VaR(r_xts, p = 0.95, method = "historical"))
es_95 <- as.numeric(ES(r_xts, p = 0.95, method = "historical"))

Q46_Output <- list(
  Results = c(VaR_95 = var_95, ES_95 = es_95),
  Sign_Convention = "Losses are shown as negative returns"
)
Q46_Output

saveRDS(Q46_Output, "Q46_Output.RDS")

# ANSWER AND INTERPRETATION
# 95% VaR = -0.76%, 95% ES = -1.03% (daily).
# Sign convention: losses are shown as negative returns.
# On 95% of days the loss should not exceed 0.76%. On the worst 5% of days,
# the average loss is about 1.03%. ES is larger than VaR because it measures
# the average loss in the tail.


# ============================================================================
# Q47  [Portfolio Performance]
# ============================================================================
# QUESTION
# Calculate tracking error from portfolio and benchmark daily returns.
# Data: Data frame `active_returns` in `Q47.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q47_input <- readRDS("Q47.RDS")

# Tracking error = SD of (portfolio return - benchmark return)
active <- Q47_input$portfolio - Q47_input$benchmark
te_daily <- sd(active)
te_annual <- te_daily * sqrt(252)

Q47_Output <- list(Results = c(TE_Daily = te_daily, TE_Annual = te_annual))
Q47_Output

saveRDS(Q47_Output, "Q47_Output.RDS")

# ANSWER AND INTERPRETATION
# Tracking error = 0.43% daily, 6.81% annualised.
# The portfolio's return typically differs from the benchmark's by about 6.8%
# a year. This suggests active management, not close index tracking.


# ============================================================================
# Q48  [Portfolio Performance]
# ============================================================================
# QUESTION
# Calculate Information Ratio using annualized active return and annualized
# tracking error.
# Data: Data frame `active_returns` in `Q47.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q48_input <- readRDS("Q47.RDS")

# Information ratio = annualised active return / annualised tracking error
active <- Q48_input$portfolio - Q48_input$benchmark
active_annual <- mean(active) * 252
te_annual <- sd(active) * sqrt(252)
info_ratio <- active_annual / te_annual

Q48_Output <- list(
  Results = c(Active_Return = active_annual, Tracking_Error = te_annual,
              Information_Ratio = info_ratio)
)
Q48_Output

saveRDS(Q48_Output, "Q48_Output.RDS")

# ANSWER AND INTERPRETATION
# Active return = 3.13%, tracking error = 6.81%, information ratio = 0.46.
# The manager earned 0.46% of active return for every 1% of active risk. This
# is positive but moderate. Active return is annualised arithmetically (mean x
# 252).


# ============================================================================
# Q49  [Portfolio Contribution]
# ============================================================================
# QUESTION
# Calculate asset-level return contributions for one period from weights and
# asset returns.
# Data: Data frame `contribution` in `Q49.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q49_input <- readRDS("Q49.RDS")

# Contribution = weight x return
contribution_table <- Q49_input
contribution_table$contribution <- contribution_table$weight * contribution_table$return
portfolio_return <- sum(contribution_table$contribution)
contribution_table$share_pct <- round(
  contribution_table$contribution / portfolio_return * 100, 2)

Q49_Output <- list(Results = contribution_table, Portfolio_Return = portfolio_return)
Q49_Output

saveRDS(Q49_Output, "Q49_Output.RDS")

# ANSWER AND INTERPRETATION
# Contributions: Asset1 = 0.40%, Asset2 = 0.20%, Asset3 = -0.10%, Asset4 =
# 0.30%, Asset5 = 0.16%. Portfolio return = 0.96%.
# Asset1 contributed the most (41.67% of the total). Asset3 was the only
# detractor. Weights are equal, so the differences come only from asset
# returns.


# ============================================================================
# Q50  [Portfolio Contribution]
# ============================================================================
# QUESTION
# Use `PerformanceAnalytics::StdDev(..., portfolio_method='component')` to
# obtain component risk contributions.
# Data: Data frame `risk_returns` and weights in `Q50.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q50_input <- readRDS("Q50.RDS")

# The file has no dates, so daily dates are added to make an xts object
dates <- seq(as.Date("2025-01-01"), by = "day", length.out = nrow(Q50_input$returns))
ret_xts <- xts(Q50_input$returns, order.by = dates)

# Component risk contributions
comp <- StdDev(ret_xts, weights = Q50_input$weights, portfolio_method = "component")
risk_table <- data.frame(
  Asset = colnames(ret_xts),
  Weight = Q50_input$weights,
  Contribution = as.numeric(comp$contribution),
  Percent = round(as.numeric(comp$pct_contrib_StdDev) * 100, 2)
)

Q50_Output <- list(Results = risk_table, Portfolio_SD = as.numeric(comp$StdDev))
Q50_Output

saveRDS(Q50_Output, "Q50_Output.RDS")

# ANSWER AND INTERPRETATION
# Portfolio daily SD = 0.5097%. Risk shares: A = 15.92%, B = 23.53%, C =
# 21.01%, D = 20.57%, E = 18.96%. They add to 100%, allowing for rounding.
# All weights are 20%, but risk is not shared equally. B adds the most risk
# and A the least, because contribution depends on volatility and correlation
# as well as weight.


# ============================================================================
# Q51  [Portfolio Performance]
# ============================================================================
# QUESTION
# Calculate portfolio beta and Jensen's alpha using portfolio and benchmark
# returns.
# Data: Data frame `capm_data` in `Q51.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q51_input <- readRDS("Q51.RDS")

# Beta
rp <- Q51_input$portfolio
rb <- Q51_input$benchmark
rf <- Q51_input$annual_rf[1]
beta <- cov(rp, rb) / var(rb)

# Jensen's alpha = Rp - [Rf + beta x (Rb - Rf)], annual figures
rp_annual <- mean(rp) * 252
rb_annual <- mean(rb) * 252
alpha <- rp_annual - (rf + beta * (rb_annual - rf))

Q51_Output <- list(
  Results = c(Beta = beta, Portfolio_Return = rp_annual,
              Benchmark_Return = rb_annual, Jensen_Alpha = alpha)
)
Q51_Output

saveRDS(Q51_Output, "Q51_Output.RDS")

# ANSWER AND INTERPRETATION
# Beta = 0.5827. Portfolio return = 11.46%, benchmark return = 20.73%, Rf =
# 6%. Jensen's alpha = -3.13% a year.
# CAPM required return = 6% + 0.5827 x (20.73% - 6%) = 14.58%. Alpha = 11.46%
# - 14.58% = -3.13% (from unrounded figures).
# The portfolio is less volatile than the market (beta below 1), but it earned
# 3.13% less than its market risk required.
# Returns are annualised arithmetically (mean x 252). The file also supplies
# beta = 1.10 and portfolio return = 12%, but this question asks for beta from
# the return series.


# ============================================================================
# Q52  [Portfolio Risk]
# ============================================================================
# QUESTION
# Calculate covariance matrix and portfolio variance using a weight vector.
# Data: Data frame `risk_returns` and weights in `Q50.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q52_input <- readRDS("Q50.RDS")

# Portfolio variance = w' x covariance matrix x w
cov_matrix <- cov(Q52_input$returns)
w <- Q52_input$weights
port_var <- as.numeric(t(w) %*% cov_matrix %*% w)

Q52_Output <- list(
  Covariance_Matrix = cov_matrix,
  Results = c(Variance_Daily = port_var, SD_Daily = sqrt(port_var),
              SD_Annual = sqrt(port_var * 252))
)
Q52_Output

saveRDS(Q52_Output, "Q52_Output.RDS")

# ANSWER AND INTERPRETATION
# Daily portfolio variance = 0.00002598, daily SD = 0.5097%, annualised SD =
# 8.09%.
# Each asset has a daily SD of about 1.1% to 1.25%, but the portfolio SD is
# only 0.51%. Covariances between the assets are close to zero, so
# diversification removes a large part of the risk.


# ============================================================================
# Q53  [Portfolio Performance]
# ============================================================================
# QUESTION
# Calculate Sortino ratio using a target/minimum acceptable return and
# downside deviation.
# Data: Data frame `performance` in `Q44.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q53_input <- readRDS("Q44.RDS")

# Downside deviation uses only returns below the target
r <- Q53_input$portfolio_ret
target <- Q53_input$target
downside_dev <- sqrt(mean(pmin(r - target, 0)^2))
sortino_daily <- (mean(r) - target) / downside_dev

Q53_Output <- list(
  Results = c(Downside_Deviation = downside_dev, Sortino_Daily = sortino_daily,
              Sortino_Annual = sortino_daily * sqrt(252))
)
Q53_Output

saveRDS(Q53_Output, "Q53_Output.RDS")

# ANSWER AND INTERPRETATION
# Downside deviation = 0.34% daily. Sortino ratio = 0.1337 daily, 2.1225
# annualised. Target = 0% per day.
# The portfolio earned good return for its downside risk. Unlike the Sharpe
# ratio, Sortino penalises only returns below the target. It should not be
# compared directly with the Q44 Sharpe ratio, which uses separately supplied
# annual figures.


# ============================================================================
# Q54  [Portfolio Performance]
# ============================================================================
# QUESTION
# Calculate Treynor ratio using portfolio excess return and portfolio beta.
# Data: Data frame `capm_data` in `Q51.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q54_input <- readRDS("Q51.RDS")

# Treynor ratio = (portfolio return - risk-free rate) / beta, supplied figures
rp <- Q54_input$annual_portfolio_return[1]
rf <- Q54_input$annual_rf[1]
beta <- Q54_input$beta[1]
treynor <- (rp - rf) / beta

Q54_Output <- list(
  Results = c(Portfolio_Return = rp, Rf = rf, Beta = beta, Treynor_Ratio = treynor)
)
Q54_Output

saveRDS(Q54_Output, "Q54_Output.RDS")

# ANSWER AND INTERPRETATION
# Treynor ratio = (12% - 6%) / 1.10 = 0.0545, or 5.45%.
# The portfolio earned 5.45% of excess return for each unit of market risk.
# This uses the supplied annual return and beta. The beta estimated from daily
# returns in Q51 is 0.58, so the answer depends on which beta is used.


# ============================================================================
# Q55  [Portfolio Attribution]
# ============================================================================
# QUESTION
# Calculate allocation, selection, interaction and total active return by
# sector using Brinson-Fachler formulas.
# Data: Data frame `brinson` in `Q55.RDS`.

# Load libraries
library(quantmod)
library(xts)
library(TTR)
library(PerformanceAnalytics)
library(moments)

# Read input
Q55_input <- readRDS("Q55.RDS")

# Brinson-Fachler formulas
b <- Q55_input
bench_total <- sum(b$W_Bench * b$R_Bench)
port_total <- sum(b$W_Port * b$R_Port)

b$Allocation <- (b$W_Port - b$W_Bench) * (b$R_Bench - bench_total)
b$Selection <- b$W_Bench * (b$R_Port - b$R_Bench)
b$Interaction <- (b$W_Port - b$W_Bench) * (b$R_Port - b$R_Bench)
b$Total <- b$Allocation + b$Selection + b$Interaction
effects <- b[, c("Sector", "Allocation", "Selection", "Interaction", "Total")]
effects[, -1] <- round(effects[, -1] * 100, 3)   # in percentage points

Q55_Output <- list(
  Results = effects,
  Totals = colSums(effects[, -1]),
  Check = c(Portfolio = port_total, Benchmark = bench_total,
            Active_Return = port_total - bench_total) * 100
)
Q55_Output

saveRDS(Q55_Output, "Q55_Output.RDS")

# ANSWER AND INTERPRETATION
# Effects in percentage points (allocation, selection, interaction, total):
# Banking: -0.075, +0.600, +0.100, total +0.625
# IT: -0.175, +0.450, -0.050, total +0.225
# Energy: 0.000, +0.250, 0.000, total +0.250
# Total: -0.250, +1.300, +0.050, total +1.100
# Portfolio return = 12.6%, benchmark = 11.5%, active return = 1.1%, so the
# attribution reconciles fully.
# Outperformance came from security selection, which was positive in all three
# sectors. Allocation hurt because the manager overweighted Banking, which
# lagged the benchmark, and underweighted IT, which beat it.




# ---------------------------------------------------------------------------
# Q56. RETAIL LENDING PORTFOLIO: DISTRIBUTION, OUTLIERS AND DECISION METRICS
# ---------------------------------------------------------------------------
#
# QUESTION
# A bank reviews 12,000 personal-loan accounts. The following summary is
# extracted from a clean sample of loan balances (₹ lakh):
# Mean = 8.4; Median = 5.6; SD = 6.9; Q1 = 3.2; Q3 = 9.1; P90 = 17.8;
# Maximum = 74.0.
# The average balance has increased sharply, while the median has changed
# only marginally. A histogram supplied as Q56.png shows a long right tail.
#
# Required:
# (a) Interpret the distribution using mean, median and percentile information.
# (b) Calculate the IQR and upper outlier fence. Comment on the maximum balance.
# (c) Explain why median and P90 provide different but useful management
#     information.
# (d) Recommend two analyses before treating high balances as errors or policy
#     exceptions.
# (e) State measures for a concise monthly dashboard and justify them.
#
# ANSWER
# (a) Mean (₹8.4 lakh) is greater than median (₹5.6 lakh), and the histogram
#     has a long right tail. This indicates a positively/right-skewed
#     distribution. A relatively small number of large loans pull the mean
#     upward. The median better represents the typical borrower balance.
#     P90 = ₹17.8 lakh means about 90% of balances are at or below ₹17.8 lakh
#     and about 10% are above it.
# (b) IQR = Q3 - Q1 = 9.1 - 3.2 = ₹5.9 lakh.
#     Upper fence = Q3 + 1.5(IQR) = 9.1 + 1.5(5.9)
#                  = 9.1 + 8.85 = ₹17.95 lakh.
#     Maximum = ₹74 lakh, which is far above the upper fence and is a
#     potential statistical outlier. It is not automatically an error.
# (c) Median describes the central/typical borrower and is less affected by
#     extreme balances. P90 describes the high-balance segment and helps
#     management understand upper-tail exposure, concentration and risk.
# (d) Check the source records and loan documentation for data-entry,
#     duplication or unit errors. Also segment high balances by product,
#     borrower income, credit score, geography and approval channel; review
#     policy exceptions and repayment/default performance.
# (e) Include account count, mean, median, P90, SD or IQR, maximum/outlier
#     count, and delinquency/default rate by balance band. These show typical
#     exposure, dispersion, upper-tail concentration and credit quality.


# ---------------------------------------------------------------------------
# Q57. EQUITY RETURNS: DESCRIPTIVE STATISTICS AND DISTRIBUTION RISK
# ---------------------------------------------------------------------------
#
# QUESTION
# Two equity funds are compared over 250 trading days.
# Fund A: mean 0.06%; median 0.05%; SD 0.85%; min -3.2%; max 3.8%;
#          skewness +0.9.
# Fund B: mean 0.07%; median 0.02%; SD 1.25%; min -6.1%; max 4.2%;
#          skewness -0.7.
# Histograms are provided in Q57.png and Q58.png.
#
# Required:
# (a) Compare central tendency and volatility.
# (b) Interpret skewness and extreme observations. Which has more concerning
#     downside risk?
# (c) Explain why Fund B's higher mean does not automatically make it better.
# (d) Identify two additional downside-risk measures and explain their value.
# (e) Give a short investment-committee recommendation and state limitations.
#
# ANSWER
# (a) Fund B has a slightly higher mean daily return (0.07% vs 0.06%), but
#     Fund A has a higher median (0.05% vs 0.02%). Fund B is more volatile:
#     SD is 1.25% compared with 0.85% for Fund A.
# (b) Fund A's positive skew (+0.9) indicates a longer/right tail and some
#     relatively large positive returns. Fund B's negative skew (-0.7)
#     indicates a longer downside tail. Fund B also has a much worse minimum
#     daily return (-6.1% vs -3.2%). Fund B therefore has the more concerning
#     downside profile.
# (c) A higher average return does not account for volatility or extreme
#     losses. Fund B's higher mean comes with greater variability and more
#     severe downside observations.
# (d) Calculate historical VaR to estimate a loss threshold at a selected
#     confidence level, and Expected Shortfall (ES) to estimate the average
#     loss beyond that threshold. Maximum drawdown is another useful measure.
# (e) Fund A appears more stable based on this 250-day sample. However, the
#     sample is limited to one period and may not represent future conditions.
#     Compare longer periods, fees, benchmark-relative returns, VaR/ES and
#     drawdown before making a final selection.


# ---------------------------------------------------------------------------
# Q58. CORRELATION AND DIVERSIFICATION: BANK AND TECHNOLOGY SHARES
# ---------------------------------------------------------------------------
#
# QUESTION
# A portfolio manager holds four shares with equal initial weights.
# Expected annual returns: Bank A 13%; Bank B 14%; IT A 16%; IT B 15%.
# Correlations:
# Bank A–Bank B = 0.88; Bank A–IT A = 0.28; Bank A–IT B = 0.35;
# Bank B–IT A = 0.32; Bank B–IT B = 0.25; IT A–IT B = 0.72.
# Annualised volatilities are 24%, 27%, 30% and 26%, respectively.
# A correlation heatmap is supplied as Q59.png.
#
# Required:
# (a) Identify the pair offering least diversification benefit and the pair
#     offering relatively greater diversification potential.
# (b) Explain why lower-correlated assets can reduce portfolio risk.
# (c) Identify two limitations of this correlation matrix for allocation.
# (d) Explain why correlation should be monitored during market stress.
# (e) Recommend a practical diversification review and at least two other
#     risk dimensions.
#
# ANSWER
# (a) Bank A and Bank B have the highest correlation (0.88), so they offer
#     the least diversification benefit. Bank B and IT B have the lowest
#     correlation (0.25), so they offer the greatest diversification
#     potential among the listed pairs.
# (b) Portfolio risk depends on both individual asset variances and the
#     covariance between assets. Lower correlation generally reduces the
#     covariance contribution to portfolio variance, even if each asset's
#     own volatility stays the same.
# (c) The matrix is based on historical data and correlations may change.
#     It also does not by itself show expected losses, liquidity, tail risk
#     or concentration by common economic factors.
# (d) During market stress, investors may sell many assets together and
#     correlations can rise. Diversification benefits observed in normal
#     markets may therefore weaken when they are most needed.
# (e) Review sector, industry and common-factor concentration. Also examine
#     volatility, covariance, downside risk, drawdown, liquidity and stress
#     scenario losses. Recalculate correlations periodically and under stress.


# ---------------------------------------------------------------------------
# Q59. SIMPLE REGRESSION FOR LOAN UNDERWRITING
# ---------------------------------------------------------------------------
#
# QUESTION
# A retail bank models sanctioned loan amount (₹ lakh) using annual income
# (₹ lakh). A sample of 180 borrowers produces:
# Loan = 1.25 + 0.62 × Annual Income.
# Slope standard error = 0.08; slope p-value = 0.001; R² = 0.58;
# residual standard error = 2.4. Scatter plot and fitted line are in Q60.png.
#
# Required:
# (a) Interpret intercept and slope, including units.
# (b) Estimate predicted loan amount for annual income of ₹10 lakh.
# (c) Interpret p-value and R².
# (d) Explain why this should not be the sole basis for loan approval; identify
#     two omitted factors.
# (e) Recommend two diagnostic or validation checks.
#
# ANSWER
# (a) Intercept 1.25 means the model predicts a loan amount of ₹1.25 lakh
#     when annual income is zero. This may have limited practical meaning.
#     Slope 0.62 means each additional ₹1 lakh of annual income is associated
#     with an average increase of ₹0.62 lakh in predicted loan amount.
# (b) For income = ₹10 lakh:
#     Loan = 1.25 + 0.62(10) = 1.25 + 6.20 = ₹7.45 lakh.
# (c) p = 0.001 is below 0.05, so the income slope is statistically
#     significant. R² = 0.58 means 58% of the sample variation in loan
#     amount is explained by income in this fitted linear model.
# (d) Association does not establish that income alone determines a safe
#     loan amount. Other factors include credit score, existing debt/DTI,
#     employment stability, repayment history and collateral.
# (e) Inspect residual-versus-fitted plots, linearity, heteroscedasticity and
#     influential observations. Validate on a holdout/out-of-sample dataset
#     and assess prediction error and stability across borrower segments.


# ---------------------------------------------------------------------------
# Q60. MULTIPLE REGRESSION: BORROWER AFFORDABILITY AND DIAGNOSTICS
# ---------------------------------------------------------------------------
#
# QUESTION
# A bank estimates loan amount using annual income, DTI (percentage points)
# and credit score.
# Intercept = 2.10 (p=.04); Income = 0.48 (p<.001);
# DTI = -0.075 (p=.012); Credit score = 0.018 (p=.08).
# Adjusted R² = 0.67; model F-test p<.001.
# VIF: Income 2.2; DTI 8.7; Credit score 3.1.
# Breusch-Pagan p=.018. Cook's distance flags three influential observations.
#
# Required:
# (a) Interpret all three slope coefficients, holding other predictors
#     constant.
# (b) Explain adjusted R² and overall F-test.
# (c) Identify concerns indicated by VIF, Breusch-Pagan and Cook's distance.
# (d) Recommend refinement and validation before lending use.
#
# ANSWER
# (a) Holding other variables constant:
#     Income coefficient +0.48: each additional ₹1 lakh of income is
#     associated with a ₹0.48 lakh increase in predicted loan amount.
#     DTI coefficient -0.075: each one-percentage-point increase in DTI is
#     associated with a ₹0.075 lakh decrease in predicted loan amount.
#     Credit score +0.018: each one-point increase is associated with a
#     ₹0.018 lakh increase in predicted loan amount.
# (b) Adjusted R² = 0.67 means the model explains about 67% of the variation,
#     after adjusting for the number of predictors. The significant F-test
#     (p<.001) indicates the predictors are jointly useful; at least one
#     slope is non-zero.
# (c) DTI VIF 8.7 indicates substantial multicollinearity concern, though
#     thresholds are guidelines. Breusch-Pagan p=.018 suggests evidence of
#     heteroscedasticity. Three high Cook's-distance observations may exert
#     undue influence and should be investigated.
# (d) Check whether influential records are genuine; do not delete them
#     without justification. Investigate correlated predictors, consider
#     robust standard errors or a suitable model specification, inspect
#     residuals, and validate on new data. Assess fairness and lending
#     performance across borrower groups before operational use.


# ---------------------------------------------------------------------------
# Q61. LOGISTIC REGRESSION: PROBABILITY OF RETAIL LOAN DEFAULT
# ---------------------------------------------------------------------------
#
# QUESTION
# Default = 1 if a borrower defaults within 12 months.
# logit(P(Default)) = -4.20 + 0.065×DTI - 0.012×CreditScore.
# Coefficient p-values: DTI .002; CreditScore .015.
# At a 0.50 cut-off:
# Actual default predicted default = 74;
# actual default predicted non-default = 26;
# actual non-default predicted default = 20;
# actual non-default predicted non-default = 180.
#
# Required:
# (a) Interpret signs and significance of both predictors.
# (b) Calculate the DTI odds ratio for a one-unit increase and interpret it.
# (c) Calculate accuracy, precision and recall.
# (d) Explain why a 0.50 cut-off may be inappropriate for credit risk.
# (e) Recommend two further performance or governance checks.
#
# ANSWER
# (a) DTI has a positive coefficient: higher DTI is associated with higher
#     default odds, holding credit score constant. Its p-value .002 indicates
#     statistical significance at 5%. Credit score has a negative
#     coefficient: higher scores are associated with lower default odds.
#     Its p-value .015 is also significant at 5%.
# (b) DTI odds ratio = exp(0.065) = 1.067 approximately.
#     Each one-unit increase in DTI multiplies default odds by about 1.067,
#     or increases the odds by approximately 6.7%, holding credit score fixed.
# (c) TP=74, FN=26, FP=20, TN=180; total = 300.
#     Accuracy = (TP+TN)/Total = (74+180)/300 = 84.67%.
#     Precision = TP/(TP+FP) = 74/(74+20) = 78.72%.
#     Recall = TP/(TP+FN) = 74/(74+26) = 74%.
# (d) False negatives may allow risky borrowers to be classified as safe,
#     while false positives may reject borrowers who would repay. These
#     costs are not necessarily equal. The cut-off should reflect business
#     costs, risk appetite and regulatory requirements.
# (e) Examine ROC-AUC/precision-recall performance and calibration on
#     out-of-sample data. Also test fairness, stability, data quality and
#     model governance across relevant borrower segments.


# ---------------------------------------------------------------------------
# Q62. REGRESSION DIAGNOSTICS: MODEL FITNESS
# ---------------------------------------------------------------------------
#
# QUESTION
# Diagnostics for a corporate credit-utilisation regression:
# Residual-versus-fitted plot: fan-shaped spread.
# Jarque-Bera residual normality p=.003.
# Breusch-Pagan p=.001.
# Maximum Cook's distance = 1.25 for one observation.
# VIF values: 1.8, 2.4, 4.1, 11.2.
# Plots are supplied as Q62.png and Q62_vif.png.
#
# Required:
# (a) Interpret residual plot and Breusch-Pagan result.
# (b) Explain implication of Jarque-Bera result for inference.
# (c) Interpret Cook's distance and high VIF.
# (d) Distinguish diagnostic failure from lack of predictive value.
# (e) Set out a prioritised remediation and validation plan.
#
# ANSWER
# (a) A fan-shaped residual spread suggests non-constant error variance
#     (heteroscedasticity). Breusch-Pagan p=.001 is strong evidence against
#     constant error variance.
# (b) Jarque-Bera p=.003 is below .05, so residual normality is rejected.
#     This can affect small-sample t-tests and confidence intervals that
#     rely on normally distributed errors. It does not automatically make
#     predictions useless.
# (c) Cook's distance 1.25 suggests the observation may be highly
#     influential; inspect its validity and impact. VIF 11.2 indicates
#     serious multicollinearity for at least one predictor.
# (d) Diagnostic failures mean some regression assumptions are not met.
#     They can weaken coefficient inference or stability, but do not alone
#     prove that the model has no predictive value. Predictive performance
#     must be tested separately on unseen data.
# (e) First investigate the influential observation and data quality.
#     Then examine correlated predictors and model specification. Consider
#     robust standard errors or appropriate transformations, re-check
#     residual diagnostics, and validate on a holdout sample and across
#     time/segments.


# ---------------------------------------------------------------------------
# Q63. TREND IDENTIFICATION AND DOW THEORY
# ---------------------------------------------------------------------------
#
# QUESTION
# Over 12 weeks, swing highs are ₹420, ₹438, ₹455 and ₹472; intervening
# swing lows are ₹398, ₹411, ₹427 and ₹444. Volume expands on upward weeks
# and contracts during pullbacks. Recent price is ₹468. Chart: Q66.png.
#
# Required:
# (a) Identify the prevailing trend.
# (b) Explain significance of volume behaviour.
# (c) Identify a level/structure whose break would show weakening.
# (d) Explain primary, secondary and minor trends under Dow Theory and
#     classify the information supplied.
# (e) Give a disciplined technical view, with confirmation and risk caveat.
#
# ANSWER
# (a) The stock is in an uptrend because it is making higher highs
#     (420, 438, 455, 472) and higher lows (398, 411, 427, 444).
# (b) Rising volume on advances and lower volume on pullbacks supports the
#     uptrend. It suggests stronger participation during upward moves.
# (c) A break below the latest higher low around ₹444 would be an early
#     warning that the uptrend is weakening. A break below the prior
#     higher-low structure around ₹427 would provide stronger evidence.
# (d) Primary trend is the major long-term market direction; secondary trend
#     is an intermediate correction/rally within it; minor trend is
#     short-term movement. Twelve weeks of swing structure describes a
#     shorter/intermediate observation and is not enough by itself to
#     establish the long-term primary trend.
# (e) The structure remains bullish while higher lows hold. Confirmation
#     could be a sustained close above ₹472 with supportive volume. A false
#     breakout, market-wide decline or break below support remains a risk.


# ---------------------------------------------------------------------------
# Q64. DOWNTREND, SUPPORT AND RESISTANCE
# ---------------------------------------------------------------------------
#
# QUESTION
# A stock declined from ₹860 to ₹710 over eight weeks. Swing highs are
# ₹842, ₹815, ₹790 and ₹758; swing lows are ₹820, ₹780, ₹745 and ₹710.
# Support is near ₹700–₹715 and resistance near ₹755–₹765. Chart: Q67.png.
#
# Required:
# (a) Identify trend and support/resistance zones.
# (b) Explain why proximity to support is not itself a buy signal.
# (c) Describe two price confirmations of a possible trend change.
# (d) Explain a risk-managed approach if support fails.
# (e) Distinguish a pullback from a confirmed reversal.
#
# ANSWER
# (a) The stock is in a downtrend because both swing highs and swing lows
#     are declining. Support is approximately ₹700–₹715; resistance is
#     approximately ₹755–₹765.
# (b) Support may fail. Price being near support does not prove buyers have
#     entered or that the trend has reversed. Buying without confirmation
#     risks entering during a continuing downtrend.
# (c) Possible confirmation includes a higher low followed by a higher high,
#     or a strong close above resistance with increased volume.
# (d) If support fails, use a predefined stop/invalidation level, control
#     position size and avoid averaging down without evidence of recovery.
# (e) A pullback is a temporary upward move that remains within the sequence
#     of lower highs/lows. A reversal requires evidence such as a break of
#     the lower-high structure and formation of higher highs and higher lows.


# ---------------------------------------------------------------------------
# Q65. BREAKOUT ANALYSIS: PRICE, VOLUME AND FALSE-BREAK RISK
# ---------------------------------------------------------------------------
#
# QUESTION
# A share trades between ₹485 and ₹510 for six weeks.
# Day 1 closes at ₹516 with volume 1.8 million versus 20-day average 0.9m.
# Day 2 closes at ₹521 with volume 1.6m.
# Day 3 opens at ₹523 and closes at ₹506 on volume 2.1m. Chart: Q68.png.
#
# Required:
# (a) Assess whether first two sessions show a breakout.
# (b) Interpret Day 3 price/volume action. Is breakout confirmed or weakened?
# (c) Identify two possible false-breakout explanations.
# (d) Describe confirmation using close, volume and retest.
# (e) Recommend risk control for a Day 1 entrant.
#
# ANSWER
# (a) ₹510 was resistance. Day 1 closed above it with twice the average
#     volume, and Day 2 closed higher again with strong volume. These provide
#     initial evidence of an upside breakout.
# (b) Day 3 reversed from an opening price of ₹523 to a close of ₹506,
#     below the former resistance, on even higher volume. This weakens the
#     breakout and raises the possibility of a false breakout.
# (c) Possible reasons include profit-taking after the initial rise,
#     insufficient sustained buying demand, negative news or a failed
#     attempt to attract buyers above resistance.
# (d) Look for sustained closes above ₹510, volume confirmation, and a
#     successful retest of ₹510 as support followed by renewed upward movement.
# (e) Define an exit/invalidation level in advance, reduce exposure if the
#     breakout fails, and avoid averaging down without fresh confirmation.
#     Position size should reflect the distance to the stop.


# ---------------------------------------------------------------------------
# Q66. MOVING AVERAGES AND MOMENTUM: SMA, EMA AND RSI
# ---------------------------------------------------------------------------
#
# QUESTION
# A stock trades at ₹1,245. EMA 20 = ₹1,220; SMA 50 = ₹1,205;
# SMA 200 = ₹1,150. EMA 20 has crossed above SMA 50. RSI = 74.
# Charts: Q69.png and Q70.png.
#
# Required:
# (a) Interpret price relative to moving averages and crossover.
# (b) Explain why EMA and SMA may give different signals.
# (c) Interpret RSI 74 and why it is not an automatic sell signal.
# (d) Identify two confirmations or warning signs to monitor.
# (e) Explain one limitation in sideways markets.
#
# ANSWER
# (a) Price is above all three averages, which supports a bullish trend.
#     EMA 20 above/crossing SMA 50 is a positive shorter-term momentum signal.
#     Price above SMA 200 also supports a longer-term positive structure.
# (b) SMA gives equal weight to observations in its window. EMA gives more
#     weight to recent prices and responds faster to new movements.
# (c) RSI 74 is commonly considered overbought and indicates strong momentum.
#     It is not an automatic sell signal because a strong uptrend can remain
#     overbought for an extended period.
# (d) Monitor volume confirmation and whether price holds above moving
#     averages. Also watch for bearish RSI divergence or a failed breakout.
# (e) In sideways markets, moving averages can repeatedly cross and RSI can
#     oscillate, creating whipsaws and false trading signals.


# ---------------------------------------------------------------------------
# Q67. BOLLINGER BANDS AND VOLATILITY EXPANSION
# ---------------------------------------------------------------------------
#
# QUESTION
# 20-day Bollinger middle band = ₹980; upper = ₹1,035; lower = ₹925.
# Current price = ₹1,032. Band width expanded from 8% to 13% in five
# sessions. RSI = 68 and 20-day EMA is rising. Chart: Q67.png.
#
# Required:
# (a) Interpret current price within the bands.
# (b) Explain increase in band width.
# (c) Combine Bands, RSI and EMA for a balanced interpretation.
# (d) Explain why upper-band touch is not automatically a sell signal.
# (e) Identify trade confirmation and invalidation/risk condition.
#
# ANSWER
# (a) Price ₹1,032 is very close to the upper band of ₹1,035, indicating
#     strong recent upward movement.
# (b) Band width increasing from 8% to 13% indicates expanding volatility.
#     The stock is experiencing larger price movements.
# (c) RSI 68 shows strong momentum and is approaching the commonly used
#     overbought level of 70. The rising EMA supports a bullish trend.
#     Together, the indicators suggest positive momentum but also warn
#     that volatility is increasing and price is near the upper band.
# (d) In a strong uptrend, price can continue moving along the upper band.
#     An upper-band touch alone is not proof of a reversal.
# (e) A sustained close above ₹1,035 with supportive volume could confirm
#     a bullish breakout. A fall below the middle band near ₹980 could be
#     treated as a warning/invalidation level, depending on the trading plan.


# ---------------------------------------------------------------------------
# Q68. PORTFOLIO SELECTION: RETURN, VOLATILITY AND RATIOS
# ---------------------------------------------------------------------------
#
# QUESTION
# Risk-free rate = 6%; benchmark return = 12%; benchmark SD = 12%.
# Portfolio A: return 14%, SD 10%, beta 0.85, downside deviation 7%.
# Portfolio B: return 17%, SD 18%, beta 1.30, downside deviation 13%.
# Figures are annualised and measured consistently.
#
# Required:
# (a) Calculate Sharpe ratio for each portfolio.
# (b) Calculate Treynor ratio for each portfolio.
# (c) Calculate Sortino ratio using risk-free rate as target.
# (d) Compare and explain why highest-return portfolio may not be preferred.
# (e) Recommend for moderate risk and state one additional factor.
#
# ANSWER
# (a) Sharpe = (Portfolio return - Risk-free rate) / SD.
#     A = (14-6)/10 = 0.80.
#     B = (17-6)/18 = 0.61 approximately.
#     A has higher excess return per unit of total volatility.
# (b) Treynor = (Return - Risk-free rate) / Beta.
#     A = (14-6)/0.85 = 9.41%.
#     B = (17-6)/1.30 = 8.46%.
#     A has higher excess return per unit of systematic risk.
# (c) Sortino = (Return - target return) / downside deviation.
#     A = (14-6)/7 = 1.14.
#     B = (17-6)/13 = 0.85.
#     A performs better relative to downside risk.
# (d) B has the higher absolute return, but it also has substantially higher
#     volatility, beta and downside deviation. A performs better on all
#     three supplied risk-adjusted ratios.
# (e) Portfolio A is more suitable for a moderate-risk investor based on
#     these measures. Also examine maximum drawdown, fees, diversification
#     and performance over a longer period.


# ---------------------------------------------------------------------------
# Q69. BENCHMARK-RELATIVE PERFORMANCE: ACTIVE RETURN, TE AND IR
# ---------------------------------------------------------------------------
#
# QUESTION
# Portfolio return = 15.2%; NIFTY 50 return = 12.0%;
# portfolio volatility = 16%; benchmark volatility = 14%;
# tracking error = 5%; risk-free rate = 6%.
# The manager claims strong outperformance because the portfolio beat the
# benchmark by more than 3 percentage points.
#
# Required:
# (a) Calculate active return and Information Ratio.
# (b) Calculate portfolio Sharpe ratio.
# (c) Explain tracking error.
# (d) Assess whether strong active management is established.
# (e) Identify two additional measures/analyses for fair evaluation.
#
# ANSWER
# (a) Active return = 15.2% - 12.0% = 3.2%.
#     Information Ratio = Active return / Tracking error
#                       = 3.2% / 5% = 0.64.
#     The manager earned 0.64 units of active return per unit of active risk.
# (b) Sharpe = (15.2%-6%)/16% = 9.2/16 = 0.575.
# (c) Tracking error is the standard deviation of portfolio returns minus
#     benchmark returns. It measures variability of relative performance.
#     A 5% TE indicates meaningful active risk relative to the benchmark.
# (d) Outperformance in one period does not prove skill. The IR is positive,
#     but persistence, market conditions, fees and risk exposures matter.
# (e) Examine multi-year rolling returns/IR, factor exposures, alpha,
#     drawdown, downside risk and performance after fees.


# ---------------------------------------------------------------------------
# Q70. CAPM AND JENSEN'S ALPHA
# ---------------------------------------------------------------------------
#
# QUESTION
# Portfolio return = 13.8%; risk-free rate = 6%; benchmark return = 11%;
# beta = 1.20. Regression of portfolio excess returns on benchmark excess
# returns gives alpha = 1.2% p.a., beta = 1.20, alpha p-value = .18,
# R² = .82.
#
# Required:
# (a) Calculate CAPM expected return.
# (b) Calculate Jensen's alpha directly and compare with regression alpha.
# (c) Interpret beta and R².
# (d) Assess evidence of manager skill.
# (e) State two limitations of CAPM alpha.
#
# ANSWER
# (a) CAPM expected return = Rf + beta(Rm-Rf)
#     = 6% + 1.20(11%-6%) = 6% + 6% = 12%.
# (b) Direct one-period alpha = Actual return - CAPM expected return
#     = 13.8% - 12% = 1.8%.
#     Regression alpha is 1.2%. They differ because the direct calculation
#     uses the supplied single-period figures, while regression alpha is
#     estimated from a series of observations over time.
# (c) Beta 1.20 indicates the portfolio has about 20% more systematic
#     sensitivity than the benchmark/market under the model. R² 0.82 means
#     82% of variation in the dependent excess returns is explained by the
#     benchmark excess returns in the regression.
# (d) Alpha is positive, but p=.18 is greater than .05. It is not statistically
#     significant at the 5% level, so there is insufficient evidence to
#     conclude that the manager generated skill-based positive alpha.
# (e) CAPM relies on assumptions and a single market factor; beta and alpha
#     estimates depend on the sample period and benchmark. Other factors,
#     fees and changing exposures may affect measured performance.


# ---------------------------------------------------------------------------
# Q71. TAIL RISK: VALUE AT RISK AND EXPECTED SHORTFALL
# ---------------------------------------------------------------------------
#
# QUESTION
# Portfolio value = ₹5 crore. One-day 95% historical VaR = 2.2%;
# one-day 95% ES = 3.5%; one-day 99% VaR = 3.8%.
# The portfolio had three daily losses greater than 3% in 250 trading days.
#
# Required:
# (a) Convert 95% VaR and ES to rupee loss magnitudes.
# (b) Explain 95% VaR and ES and why ES is larger.
# (c) Interpret 99% VaR relative to 95% VaR.
# (d) Discuss whether three losses above 3% contradict 95% VaR.
# (e) Recommend risk actions/analyses, including one VaR limitation.
#
# ANSWER
# (a) 95% VaR = 5 crore × 2.2% = ₹11 lakh.
#     95% ES = 5 crore × 3.5% = ₹17.5 lakh.
# (b) 95% VaR of ₹11 lakh means that, under the model and horizon, losses
#     are expected to exceed ₹11 lakh on about 5% of days. ES of ₹17.5 lakh
#     estimates the average loss in that worst 5% tail. ES is larger because
#     it considers the severity of losses beyond the VaR threshold.
# (c) 99% VaR of 3.8% is higher than 95% VaR of 2.2% because the 99% measure
#     focuses on a more extreme tail-loss threshold.
# (d) Three losses greater than 3% do not necessarily contradict the 95% VaR.
#     A 95% VaR threshold of 2.2% can be exceeded on about 5% of 250 days,
#     or roughly 12.5 days on average. The three losses above 3% are a more
#     extreme subset; sampling variation is also possible.
# (e) Back-test VaR exceedances, perform stress/scenario tests, monitor
#     concentration and liquidity, and use ES alongside VaR. Historical VaR
#     assumes the past is informative and may understate unprecedented risks.


# ---------------------------------------------------------------------------
# Q72. DRAWDOWN AND RECOVERY
# ---------------------------------------------------------------------------
#
# QUESTION
# A ₹10 lakh portfolio follows this path:
# Start ₹10.00 lakh; rises to ₹11.50 lakh; falls to ₹9.20 lakh;
# recovers to ₹10.35 lakh; later peaks at ₹12.00 lakh; ends at ₹11.40 lakh.
# Wealth/running-peak chart is Q72.png.
#
# Required:
# (a) Calculate drawdown from ₹11.50 lakh to ₹9.20 lakh.
# (b) Calculate drawdown from later peak ₹12 lakh to ending value.
# (c) Explain positive total-period return with material drawdown.
# (d) Calculate gain required to recover from a 20% loss.
# (e) Recommend two complementary risk measures/reporting disclosures.
#
# ANSWER
# (a) Drawdown = (Trough - Peak) / Peak
#     = (9.20 - 11.50) / 11.50 = -20%.
# (b) Drawdown = (11.40 - 12.00) / 12.00 = -5%.
# (c) The ending value ₹11.40 lakh is above the initial ₹10 lakh, giving a
#     total-period return of 14%. However, the portfolio experienced a 20%
#     fall from an earlier peak. A positive final return does not show the
#     path or emotional/financial burden experienced by the investor.
# (d) After a 20% loss, value is 80% of the peak. Required recovery gain
#     = (1/0.80)-1 = 25%.
# (e) Report volatility, VaR/ES, downside deviation, recovery time and
#     maximum drawdown together. Show peak-to-trough loss and time to recover.


# ---------------------------------------------------------------------------
# Q73. PORTFOLIO CONTRIBUTION: SOURCES OF RETURN
# ---------------------------------------------------------------------------
#
# QUESTION
# A ₹50 lakh equity portfolio has:
# Stock A: weight 30%, return +12%.
# Stock B: weight 25%, return -8%.
# Stock C: weight 20%, return +6%.
# Stock D: weight 15%, return +15%.
# Stock E: weight 10%, return -3%.
# Assume no external cash flows and fixed weights for the quarter.
#
# Required:
# (a) Calculate each stock's contribution in percentage points.
# (b) Calculate total portfolio return.
# (c) Identify largest positive and negative contributors and role of weight.
# (d) Calculate rupee gain/loss contribution on initial ₹50 lakh.
# (e) Explain one limitation of single-period contribution analysis.
#
# ANSWER
# (a) Contribution = Portfolio weight × Asset return.
#     A = 0.30 × 12% = +3.60 percentage points.
#     B = 0.25 × -8% = -2.00 percentage points.
#     C = 0.20 × 6% = +1.20 percentage points.
#     D = 0.15 × 15% = +2.25 percentage points.
#     E = 0.10 × -3% = -0.30 percentage points.
# (b) Portfolio return = 3.60 - 2.00 + 1.20 + 2.25 - 0.30 = 4.75%.
# (c) Stock A is the largest positive contributor (+3.60 pp); Stock B is
#     the largest negative contributor (-2.00 pp). Contribution depends on
#     both the asset return and the amount invested (weight).
# (d) Initial value = ₹50 lakh.
#     A: +3.60% × 50 lakh = +₹1.80 lakh.
#     B: -2.00% × 50 lakh = -₹1.00 lakh.
#     C: +1.20% × 50 lakh = +₹0.60 lakh.
#     D: +2.25% × 50 lakh = +₹1.125 lakh.
#     E: -0.30% × 50 lakh = -₹0.15 lakh.
#     Net gain = ₹2.375 lakh; ending value = ₹52.375 lakh.
# (e) One quarter may not represent long-term performance. Contributions
#     can change with weights, market conditions, trading and cash flows.


# ---------------------------------------------------------------------------
# Q74. COMPONENT RISK CONTRIBUTION
# ---------------------------------------------------------------------------
#
# QUESTION
# Weights: A 30%, B 25%, C 20%, D 15%, E 10%.
# Component SD contributions (percentage points): A 2.1; B 4.8; C 1.5;
# D 1.0; E 0.6. Total portfolio SD = 10%.
# Standalone volatilities: A 18%; B 28%; C 20%; D 22%; E 25%.
#
# Required:
# (a) Calculate each stock's percentage contribution to total portfolio SD.
# (b) Identify largest risk contributor and compare with its portfolio weight.
# (c) Explain covariance, volatility and weight in risk contribution.
# (d) Recommend two actions without automatically selling the largest
#     contributor.
# (e) State a limitation of using component risk contribution as a forecast.
#
# ANSWER
# (a) Risk contribution percentage = Component contribution / Total SD.
#     A = 2.1/10 = 21%.
#     B = 4.8/10 = 48%.
#     C = 1.5/10 = 15%.
#     D = 1.0/10 = 10%.
#     E = 0.6/10 = 6%.
# (b) Stock B contributes 48% of total portfolio risk despite having only
#     25% of the portfolio weight. It is the largest risk contributor.
# (c) Risk contribution depends on the asset's weight, its own volatility
#     and how its returns covary with the rest of the portfolio. A high
#     standalone-volatility asset can sometimes diversify risk if its
#     correlation with other holdings is low.
# (d) Review B's concentration, business fundamentals and stress behaviour.
#     Also examine whether other assets can diversify the portfolio or
#     whether a modest weight adjustment improves total risk without
#     sacrificing the portfolio objective.
# (e) The calculation is based on historical volatilities and correlations.
#     These can change, especially during market stress, so contributions
#     are not guaranteed forecasts of future risk.


# ---------------------------------------------------------------------------
# Q75. PORTFOLIO ATTRIBUTION: ALLOCATION, SELECTION AND INTERACTION
# ---------------------------------------------------------------------------
#
# QUESTION
# Sector data:
# Banking: portfolio weight 40%, benchmark weight 35%, portfolio return 14%,
#          benchmark return 12%.
# IT:      portfolio weight 35%, benchmark weight 40%, portfolio return 10%,
#          benchmark return 13%.
# Energy:  portfolio weight 25%, benchmark weight 25%, portfolio return 8%,
#          benchmark return 7%.
# Reported benchmark total return = 10.95%; portfolio total return = 11.35%.
# Brinson-Fachler:
# Allocation = (Wp-Wb) × (Rb-Rbenchmark)
# Selection  = Wb × (Rp-Rb)
# Interaction = (Wp-Wb) × (Rp-Rb)
#
# Required:
# (a) Calculate allocation, selection and interaction for each sector.
# (b) Sum each effect and total attribution.
# (c) Reconcile attribution with portfolio active return.
# (d) Identify sector/effect most helpful and most harmful.
# (e) Explain action the investment committee should investigate.
#
# ANSWER
# (a) Use percentage-point units:
#     Banking:
#       Allocation = (0.40-0.35)×(12%-10.95%) = +0.0525%.
#       Selection  = 0.35×(14%-12%) = +0.70%.
#       Interaction= (0.40-0.35)×(14%-12%) = +0.10%.
#     IT:
#       Allocation = (0.35-0.40)×(13%-10.95%) = -0.1025%.
#       Selection  = 0.40×(10%-13%) = -1.20%.
#       Interaction= (0.35-0.40)×(10%-13%) = +0.15%.
#     Energy:
#       Allocation = (0.25-0.25)×(7%-10.95%) = 0%.
#       Selection  = 0.25×(8%-7%) = +0.25%.
#       Interaction= (0.25-0.25)×(8%-7%) = 0%.
# (b) Total allocation = +0.0525 - 0.1025 = -0.05%.
#     Total selection = +0.70 - 1.20 + 0.25 = -0.25%.
#     Total interaction = +0.10 + 0.15 = +0.25%.
#     Total attribution = -0.05 - 0.25 + 0.25 = -0.05%.
# (c) The sector weights and sector returns imply:
#     Portfolio return = 0.40(14)+0.35(10)+0.25(8) = 11.10%.
#     Benchmark return = 0.35(12)+0.40(13)+0.25(7) = 11.15%.
#     Implied active return = -0.05%, which matches total attribution.
#     However, the question reports 11.35% portfolio and 10.95% benchmark,
#     giving +0.40% active return. The supplied totals do not reconcile with
#     the sector data and should be checked before reporting performance.
# (d) Banking selection (+0.70%) is the strongest positive sector effect.
#     IT selection (-1.20%) is the strongest negative effect.
# (e) Investigate the IT holdings and security selection, as well as the
#     portfolio/benchmark total-return data. Reconcile source weights,
#     sector returns, cash, fees and calculation conventions.


# ---------------------------------------------------------------------------
# Q76. PORTFOLIO COMPARISON: EQUAL WEIGHT, MINIMUM VARIANCE, MAXIMUM SHARPE
# ---------------------------------------------------------------------------
#
# QUESTION
# Out-of-sample metrics:
# Equal Weight: return 13.0%; SD 16.0%; Sharpe 0.44; max drawdown -18%.
# Minimum Variance: return 10.5%; SD 11.0%; Sharpe 0.41; max drawdown -12%.
# Maximum Sharpe: return 14.2%; SD 15.0%; Sharpe 0.55; max drawdown -16%.
# Risk-free rate = 6%; NIFTY 50 return = 12%; target investment = ₹10 lakh.
#
# Required:
# (a) Rank portfolios by return, volatility, Sharpe and drawdown.
# (b) Calculate ending value for each portfolio.
# (c) Explain minimum-variance and maximum-Sharpe trade-off.
# (d) Recommend for conservative and higher risk-adjusted-return investors.
# (e) Identify three implementation/model-risk checks.
#
# ANSWER
# (a) Return, highest to lowest: Maximum Sharpe (14.2%), Equal Weight (13%),
#     Minimum Variance (10.5%).
#     Volatility, lowest to highest: Minimum Variance (11%), Maximum Sharpe
#     (15%), Equal Weight (16%).
#     Sharpe, highest to lowest: Maximum Sharpe (0.55), Equal Weight (0.44),
#     Minimum Variance (0.41).
#     Drawdown, best/smallest loss to worst: Minimum Variance (-12%),
#     Maximum Sharpe (-16%), Equal Weight (-18%).
# (b) On ₹10 lakh:
#     Equal Weight: 10 × 1.13 = ₹11.30 lakh.
#     Minimum Variance: 10 × 1.105 = ₹11.05 lakh.
#     Maximum Sharpe: 10 × 1.142 = ₹11.42 lakh.
# (c) Minimum Variance seeks to reduce portfolio volatility and drawdown,
#     often at the cost of lower return. Maximum Sharpe seeks the best
#     estimated excess return per unit of risk and may accept more volatility.
# (d) A conservative investor may prefer Minimum Variance. An investor
#     seeking higher risk-adjusted return may prefer Maximum Sharpe.
# (e) Check out-of-sample robustness, transaction costs/taxes and turnover.
#     Also examine concentration, constraints, sensitivity to input estimates
#     and whether results survive different market periods.


# ---------------------------------------------------------------------------
# Q77. RISK-ADJUSTED BENCHMARK COMPARISON AND M-SQUARED
# ---------------------------------------------------------------------------
#
# QUESTION
# Portfolio X: return 14%, SD 12%, beta 0.90, tracking error 4%.
# Portfolio Y: return 16%, SD 20%, beta 1.35, tracking error 8%.
# NIFTY 50: return 12%, SD 15%. Risk-free rate = 6%.
# Required:
# (a) Calculate Sharpe ratios.
# (b) Calculate M² return using M² = Rf + Sharpe×market SD.
# (c) Calculate active return and Information Ratio.
# (d) Compare absolute and risk-adjusted performance.
# (e) Recommend for a benchmark-aware moderate-risk mandate.
#
# ANSWER
# (a) Sharpe X = (14-6)/12 = 0.667.
#     Sharpe Y = (16-6)/20 = 0.50.
# (b) M² X = 6% + 0.667×15% = 16.0% approximately.
#     M² Y = 6% + 0.50×15% = 13.5%.
#     X has the higher risk-adjusted return after scaling to market volatility.
# (c) Active return X = 14%-12% = 2%; IR X = 2/4 = 0.50.
#     Active return Y = 16%-12% = 4%; IR Y = 4/8 = 0.50.
# (d) Y has the higher absolute return and active return, but also much
#     higher volatility and tracking error. X has the higher Sharpe and M².
#     Both have the same Information Ratio.
# (e) X is more suitable for a moderate-risk, benchmark-aware mandate because
#     it has lower volatility and higher Sharpe/M², while maintaining a
#     positive active return. Check consistency, fees and drawdown as well.


# ---------------------------------------------------------------------------
# Q78. STRESS SCENARIO: PORTFOLIO LOSS, CONCENTRATION AND RESPONSE
# ---------------------------------------------------------------------------
#
# QUESTION
# A ₹2 crore equity portfolio has Banking 45%, IT 30%, Energy 15%, Consumer 10%.
# Scenario 1 (rates rise): Banking -8%, IT -3%, Energy +2%, Consumer -2%.
# Scenario 2 (global risk-off): Banking -12%, IT -15%, Energy -10%,
# Consumer -7%.
# Scenario 3 (growth surprise): Banking +4%, IT +9%, Energy +6%, Consumer +5%.
# Daily 99% VaR = ₹6 lakh; ES = ₹9 lakh.
#
# Required:
# (a) Calculate portfolio return and rupee P&L under each scenario.
# (b) Identify largest sector loss contribution in Scenario 2.
# (c) Compare scenario losses with VaR and explain why they need not match.
# (d) Explain what ES adds to VaR.
# (e) Recommend three risk actions/investigations.
#
# ANSWER
# (a) Scenario 1:
#     0.45(-8%) + 0.30(-3%) + 0.15(2%) + 0.10(-2%)
#     = -3.60 - 0.90 + 0.30 - 0.20 = -4.40%.
#     P&L = -4.40% × ₹2 crore = -₹8.8 lakh.
#     Scenario 2:
#     0.45(-12%) + 0.30(-15%) + 0.15(-10%) + 0.10(-7%)
#     = -5.40 - 4.50 - 1.50 - 0.70 = -12.10%.
#     P&L = -12.10% × ₹2 crore = -₹24.2 lakh.
#     Scenario 3:
#     0.45(4%) + 0.30(9%) + 0.15(6%) + 0.10(5%)
#     = 1.80 + 2.70 + 0.90 + 0.50 = +5.90%.
#     P&L = +5.90% × ₹2 crore = +₹11.8 lakh.
# (b) Banking contributes -5.4 percentage points, equal to -₹10.8 lakh,
#     the largest sector loss contribution in Scenario 2.
# (c) Scenario 2 loss is ₹24.2 lakh, larger than the ₹6 lakh daily 99% VaR.
#     But the scenario may represent a different severity and horizon from
#     the one-day VaR. A stress scenario is not a probability quantile and
#     should be compared only after matching horizon and assumptions.
# (d) ES estimates the average loss in the tail beyond the VaR threshold,
#     providing information about the severity of extreme losses.
# (e) Review Banking and IT concentration, run additional stress scenarios,
#     monitor VaR/ES and liquidity, and assess hedging or exposure limits.


# ---------------------------------------------------------------------------
# Q79. INVESTMENT COMMITTEE CASE: INTEGRATED PORTFOLIO DECISION
# ---------------------------------------------------------------------------
#
# QUESTION
# ₹25 lakh investment alternatives:
# A (defensive): return 9.5%; volatility 8%; Sharpe .44; max drawdown -7%;
# beta .55.
# B (balanced): return 13%; volatility 13%; Sharpe .54; max drawdown -12%;
# beta .90.
# C (growth): return 18%; volatility 23%; Sharpe .52; max drawdown -21%;
# beta 1.40.
# Risk-free rate 6%; benchmark return 12%.
# Strategy C's top two holdings generated 70% of its positive contribution.
# Strategy B attribution: allocation +0.6%, selection -0.2%, interaction +0.1%.
#
# Required:
# (a) Compare strategies on return, risk, Sharpe, drawdown and beta.
# (b) Calculate one-year ending value on ₹25 lakh.
# (c) Interpret concentration and attribution information.
# (d) Recommend a strategy for moderate risk.
# (e) Outline three due-diligence questions covering risk, diversification
#     and performance reliability.
#
# ANSWER
# (a) C has the highest return (18%) but also the highest volatility (23%),
#     beta (1.40) and worst drawdown (-21%). A is the most defensive, with
#     lowest volatility, beta and drawdown. B has the highest Sharpe ratio
#     (0.54), indicating the best excess return per unit of total risk among
#     the three.
# (b) A: ₹25 lakh × 1.095 = ₹27.375 lakh.
#     B: ₹25 lakh × 1.13 = ₹28.25 lakh.
#     C: ₹25 lakh × 1.18 = ₹29.50 lakh.
# (c) C's top two holdings generating 70% of positive contribution indicates
#     concentration in a small number of holdings; performance may be
#     vulnerable if those holdings weaken. B's total attribution is
#     +0.6 - 0.2 + 0.1 = +0.5%. Allocation and interaction helped, while
#     security selection detracted.
# (d) B is a reasonable moderate-risk choice because it balances return and
#     risk and has the highest Sharpe ratio. Its drawdown and beta are between
#     A and C. A more conservative investor may prefer A.
# (e) Ask whether returns persist after fees and across market cycles; whether
#     holdings and sectors are diversified; and how drawdowns, liquidity,
#     factor exposures and stress losses compare with the investor's limits.


# ---------------------------------------------------------------------------
# Q80. PORTFOLIO RISK AND PERFORMANCE COMMITTEE
# ---------------------------------------------------------------------------
#
# QUESTION
# Annual return = 15%; benchmark = 12%; annual volatility = 19%;
# benchmark volatility = 14%; Sharpe = 0.47; Information Ratio = 0.30;
# beta = 1.35; Jensen alpha = 0.8% (p=.22); max drawdown = -24%;
# 95% VaR = 2.5% daily; 95% ES = 4.0% daily.
# CIO says fund is successful because it outperformed by 3 percentage points.
#
# Required:
# (a) Identify positive indicators and calculate active return.
# (b) Explain Sharpe, IR and beta together.
# (c) Interpret alpha and p-value.
# (d) Evaluate drawdown and tail risk.
# (e) Recommend continue, reduce or investigate, with at least three reasons.
#
# ANSWER
# (a) Active return = 15% - 12% = +3 percentage points. The portfolio
#     outperformed the benchmark over the stated period.
# (b) Sharpe 0.47 describes excess return per unit of total volatility.
#     IR 0.30 indicates positive but relatively modest active return per
#     unit of tracking error. Beta 1.35 indicates above-market systematic
#     sensitivity. Together they suggest outperformance was achieved with
#     meaningful additional risk.
# (c) Alpha is positive at 0.8%, but p=.22 is not statistically significant
#     at 5%. There is insufficient evidence that the alpha is reliably
#     different from zero.
# (d) Maximum drawdown of -24% indicates a substantial peak-to-trough loss.
#     Daily 95% VaR of 2.5% estimates a one-day loss threshold exceeded in
#     about 5% of days under the model. ES of 4% estimates average loss in
#     that tail and shows losses beyond VaR may be materially larger.
# (e) Recommendation: investigate and consider reducing risk exposure rather
#     than judging success from outperformance alone. Reasons: volatility
#     exceeds benchmark volatility; beta is high; alpha is statistically
#     insignificant; drawdown is large; tail risk is material. Review
#     portfolio concentration, factor exposures, liquidity and consistency.


# ---------------------------------------------------------------------------
# Q81. PORTFOLIO CONSTRUCTION: WEIGHTS, DRIFT AND REBALANCING
# ---------------------------------------------------------------------------
#
# QUESTION
# An investor initially allocates ₹10 lakh equally across five stocks at
# 20% each. By 30 June, weights drift to A 26%, B 23%, C 19%, D 17%, E 15%.
# Next-quarter expected returns: A 4%, B 3%, C 5%, D 2%, E 6%.
# Expected volatilities: A 28%, B 22%, C 25%, D 18%, E 30%.
# Investor is considering quarterly equal-weight rebalancing.
#
# Required:
# (a) Explain why weights drift.
# (b) Calculate expected next-quarter return using drifted weights.
# (c) Calculate expected return using equal weights and compare.
# (d) Discuss two benefits and two costs/risks of quarterly rebalancing.
# (e) Recommend a practical rebalancing rule and identify additional risk data.
#
# ANSWER
# (a) Weights drift because assets earn different returns. Assets that rise
#     faster become a larger proportion of the portfolio; weaker performers
#     become a smaller proportion, even if no trades are made.
# (b) Drifted-weight expected return:
#     A: 0.26×4% = 1.04%.
#     B: 0.23×3% = 0.69%.
#     C: 0.19×5% = 0.95%.
#     D: 0.17×2% = 0.34%.
#     E: 0.15×6% = 0.90%.
#     Total expected return = 1.04 + 0.69 + 0.95 + 0.34 + 0.90 = 3.92%.
# (c) Equal-weight expected return = (4%+3%+5%+2%+6%)/5 = 4.00%.
#     Equal weights have a slightly higher expected return by 0.08 percentage
#     point based on these supplied forecasts.
# (d) Benefits: restores the intended risk allocation and controls unintended
#     concentration; creates a disciplined process of trimming assets that
#     have grown and adding to those that have fallen.
#     Costs/risks: transaction costs and taxes; rebalancing may sell winners
#     that continue to rise or add to assets that continue to fall.
# (e) A practical rule could be quarterly review with trades only when an
#     asset deviates more than a set threshold (for example, 5 percentage
#     points) from its target weight. Also review covariance/correlation,
#     volatility, liquidity, drawdown, tax and transaction costs before
#     deciding. The supplied individual volatilities alone are not enough
#     to calculate total portfolio risk; correlations/covariances are needed.
# =============================================================================
# Q82
# =============================================================================
# QUESTION
# A fund outperformed its benchmark by 0.8 percentage point. Its Brinson
# attribution report shows:
# Sector 1: allocation +0.45%, selection -0.10%, interaction +0.05%.
# Sector 2: allocation -0.20%, selection +0.35%, interaction +0.05%.
# Sector 3: allocation +0.10%, selection -0.15%, interaction +0.05%.
# Total reported effects: allocation +0.35%, selection +0.10%,
# interaction +0.15%.
# The manager also reports annual portfolio return 13.8% and benchmark
# return 13.0%.
#
# Required:
# (a) Calculate total attribution from the reported effects. (1)
# (b) Reconcile it with the stated active return. (1)
# (c) Identify the strongest positive and negative sector-level effects. (2)
# (d) Explain the difference between allocation and selection skill. (2)
# (e) Prepare a manager review plan with at least two follow-up questions
#     and one data-quality check. (4)
#
# ANSWER
# (a) Total attribution = 0.35 + 0.10 + 0.15 = +0.60%.
# (b) Active return = 13.8 - 13.0 = 0.80%. The report explains only 0.60%, so
#     it does not reconcile. The residual is 0.20% (20 bps), possibly due to
#     cash, trading, fees, return linking or a data error.
# (c) Strongest positive: Sector 1 allocation (+0.45%). Strongest negative:
#     Sector 2 allocation (-0.20%), followed by Sector 3 selection (-0.15%).
#     On a net basis, Sector 1 is the best (+0.40%) and Sector 3 the weakest
#     (0.00%).
# (d) Allocation skill is choosing sector weights well: overweighting sectors
#     that beat the benchmark and underweighting those that lag. Selection
#     skill is choosing securities that beat their own sector's benchmark.
#     Here allocation (+0.35%) added more than selection (+0.10%), and
#     selection was positive only in Sector 2.
# (e) Data-quality check: confirm portfolio and benchmark weights sum to 100%,
#     returns cover the same period, sector mapping is consistent, and total
#     effects reconcile to active return.
#     Question 1: What explains the 0.20% residual?
#     Question 2: Why did the Sector 1 position add value, and is it
#     repeatable?
#     Question 3: Why did Sector 2 allocation detract?
#     Question 4: Is security selection consistent across periods, given that
#     it was negative in Sectors 1 and 3?
#     Next step: review 3 to 5 years of attribution. Do not increase the
#     allocation until the residual is explained.
#
#
# =============================================================================
# Q83
# =============================================================================
# QUESTION
# A corporate treasury investment committee must choose between two liquid
# equity mandates for a 3-year strategic allocation.
# Mandate P: annualised return 11.5%; volatility 10%; downside deviation 7%;
# beta 0.75; tracking error 3%; max drawdown -13%.
# Mandate Q: annualised return 14.5%; volatility 17%; downside deviation 13%;
# beta 1.20; tracking error 6%; max drawdown -22%.
# Risk-free rate = 6%; benchmark return = 12%.
# Both mandates have the same fee and dealing liquidity. Mandate Q has
# outperformed over the latest 12 months; Mandate P has outperformed over the
# prior 24 months.
#
# Required:
# (a) Calculate Sharpe and Sortino ratios for both mandates. (2)
# (b) Calculate Treynor ratios for both mandates. (2)
# (c) Compare drawdown, beta and tracking error and explain the risk
#     trade-off. (2)
# (d) Explain why the latest 12-month ranking should not determine the 3-year
#     decision. (2)
# (e) Recommend a mandate for a moderate-risk strategic allocation and specify
#     two monitoring triggers. (2)
#
# ANSWER
# (a) Sharpe = (Return - Rf) / Volatility
#     P: (11.5 - 6) / 10 = 0.55.   Q: (14.5 - 6) / 17 = 0.50.
#     Sortino = (Return - Rf) / Downside deviation
#     P: 5.5 / 7 = 0.786.          Q: 8.5 / 13 = 0.654.
#     P is better on both ratios.
# (b) Treynor = (Return - Rf) / Beta
#     P: 5.5 / 0.75 = 7.33%.       Q: 8.5 / 1.20 = 7.08%.
#     P is slightly ahead; both beat the benchmark's 6% (12 - 6).
# (c) Q has a deeper drawdown (-22% vs -13%), higher beta (1.20 vs 0.75) and
#     double the tracking error (6% vs 3%). Q offers 3% more return a year,
#     but with larger losses in falling markets and less predictable results
#     against the benchmark. P gives up some upside for better protection.
# (d) Performance depends on the period chosen. Twelve months is only
#     one-third of the 3-year horizon, and P led over the prior 24 months. Q's
#     recent lead may reflect market regime, luck or its high beta, not skill.
#     The committee should evaluate full 3-year and rolling returns,
#     consistency, attribution and stress performance.
# (e) Recommend P. It has higher Sharpe, Sortino and Treynor ratios, a smaller
#     drawdown and a defensive beta, which suit moderate risk. Its limitation
#     is that it trailed the 12% benchmark by 0.5% and may lag in bull markets.
#     Trigger 1: review if drawdown exceeds -15%.
#     Trigger 2: review if rolling 12-month tracking error rises above 4.5% or
#     rolling Sharpe falls below 0.40.
#     Also review exposures and mandate drift, such as beta above 0.90.

#===================================================================================================

# Q82. `mean(returns, na.rm = FALSE)` returns NA because the vector contains missing values. Correct the call.
# Ans: mean(returns, na.rm = TRUE)

# Q83. `median(x, na.rm = 'TRUE')` uses the wrong argument type. Correct it.
# Ans: median(x, na.rm = TRUE); na.rm needs logical TRUE, not text.

# Q84. `sd(x, na.rm = TRUE)^2` calculates standard deviation squared. What statistic does it equal?
# Ans: Sample variance, the same as var(x, na.rm = TRUE).

# Q85. `cor(x, y, method = 'pearson', use = 'everything')` returns NA because of missing values. Give a suitable alternative.
# Ans: cor(x, y, method = "pearson", use = "complete.obs"), or use = "pairwise.complete.obs"

# Q86. `lm(loan_amnt = annual_inc, data = loan_data)` uses an invalid formula argument. Correct it.
# Ans: lm(loan_amnt ~ annual_inc, data = loan_data)

# Q87. `glm(default ~ dti, data = d, family = gaussian())` is used for a binary default outcome. Correct the family.
# Ans: glm(default ~ dti, data = d, family = binomial())

# Q88. `exp(model)` is used to obtain logistic odds ratios. Correct the expression.
# Ans: exp(coef(model)), with confidence intervals from exp(confint(model))

# Q89. `predict(model, newdata = test, type = 'response')` is used for an lm model. What is the appropriate type?
# Ans: predict(model, newdata = test); lm already predicts the response by default, and interval = "prediction" or "confidence" adds intervals.

# Q90. `summary(model)$r.squared` is used to compare multiple regression models with different numbers of predictors. Name the adjusted measure.
# Ans: Adjusted R-squared: summary(model)$adj.r.squared

# Q91. `vif(model)` is called without loading the car package. What package should be loaded?
# Ans: library(car), then vif(model); or call car::vif(model) directly.

# Q92. `Return.calculate(prices, method = 'log')` is described as a simple return calculation. Correct the method.
# Ans: Return.calculate(prices, method = "discrete")

# Q93. `Return.portfolio(R, weights = w, contribution = FALSE)` is expected to return asset-level contribution details. Correct the argument.
# Ans: Return.portfolio(R, weights = w, contribution = TRUE)

# Q94. `StdDev(R, portfolio_method = 'single', weights = w)` is intended to calculate component risk contribution. Correct it.
# Ans: StdDev(R, portfolio_method = "component", weights = w)

# Q95. `VaR(R, p = 95, method = 'historical')` requests 95% confidence. Correct p.
# Ans: VaR(R, p = 0.95, method = "historical"); p is a probability, not a percentage.

# Q96. `ETL(R, p = 0.95, method = 'historical')` is intended to calculate expected shortfall. Is ETL appropriate?
# Ans: Yes, ETL (Expected Tail Loss) is another name for Expected Shortfall and gives the same result as ES().

# Q97. `SharpeRatio.annualized(R, Rf = 0.06)` passes an annual risk-free rate to daily returns without checking periodicity. State the issue.
# Ans: The annual 6% is treated as a daily rate, overstating Rf about 252 times; use SharpeRatio.annualized(R, Rf = 0.06/252, scale = 252).

# Q98. `TrackingError(Rp)` is calculated without benchmark returns. What series is required?
# Ans: The benchmark return series for the same dates: TrackingError(Rp, Rb)

# Q99. `beta <- cov(Rp, Rb) / var(Rp)` uses portfolio variance in the denominator. Correct it.
# Ans: beta <- cov(Rp, Rb) / var(Rb)

# Q100. `weights <- c(20,20,20,20,20)` is passed to a portfolio function expecting weights summing to one. Correct it.
# Ans: weights <- c(0.20, 0.20, 0.20, 0.20, 0.20), or rep(1/5, 5)

# Q101. `portfolio_return <- sum(weights + asset_returns)` is intended to calculate a weighted portfolio return. Correct it.
# Ans: portfolio_return <- sum(weights * asset_returns)

# Q102. `cumprod(1 + returns) - 1` is used to calculate drawdown. What is missing?
# Ans: The running peak is missing: wealth <- cumprod(1 + returns); drawdown <- wealth / cummax(wealth) - 1, or use Drawdowns() / maxDrawdown().

# Q103. `R2 <- 1 - SSE/SSE` is used for coefficient of determination. Correct the denominator.
# Ans: R2 <- 1 - SSE/SST, where SST = sum((y - mean(y))^2)

# Q104. `confusionMatrix(predicted, actual)` is called with reversed arguments in caret. State the conventional order.
# Ans: Predicted first, actual second: confusionMatrix(data = predicted, reference = actual); both must be factors with the same levels.

# Q105. `brinson$Allocation <- (Wp-Wb) * (Rp - Rb)` is labelled Brinson-Fachler allocation effect. Correct the benchmark term.
# Ans: brinson$Allocation <- (Wp - Wb) * (Rb - Rb_total), where Rb_total is the total benchmark return.

# Q106. `brinson$Selection <- Wp * (Rp - Rb)` is labelled Brinson-Fachler selection effect. Correct the weight.
# Ans: brinson$Selection <- Wb * (Rp - Rb); using Wp would mix in the interaction effect.

#=============================================================================================
# =============================================================================
# SECTION 1: SHORT NOTES (Q1 to Q30)
# =============================================================================

# Q1. Explain the difference between mean and median. Why may median be more
#     representative for highly skewed loan amounts?
# Ans: The mean is the sum of all values divided by their count, while the
#      median is the middle value after sorting. The mean is pulled up by a few
#      very large loans, but the median is hardly affected. For example, for
#      loans of Rs 2, 3, 3, 4 and 50 lakh, the mean is Rs 12.4 lakh but the
#      median is Rs 3 lakh. The median therefore describes the typical borrower
#      better when loan amounts are highly skewed.

# Q2. Define standard deviation and explain its use as a measure of financial
#     risk.
# Ans: Standard deviation is the square root of variance and shows how far
#      values typically lie from their mean. In finance, the SD of returns is
#      called volatility, and a higher SD means less certain returns. Daily SD
#      is annualised by multiplying it by the square root of 252. One limitation
#      is that it treats gains and losses as equally risky.

# Q3. What do the 25th, 50th, 75th and 90th percentiles communicate in a
#     borrower or transaction portfolio?
# Ans: They show the values below which 25%, 50%, 75% and 90% of observations
#      fall. The 50th percentile is the typical (median) borrower, and the 25th
#      to 75th range covers the middle half of the portfolio. The 90th percentile
#      marks where the largest 10% of loans or transactions begin. A 90th
#      percentile far above the median signals a long right tail and possible
#      concentration risk.

# Q4. Explain positive skewness and negative skewness, with one financial
#     example of each.
# Ans: Positive skewness means a long right tail, where a few very large values
#      usually pull the mean above the median. An example is loan amounts or
#      customer incomes. Negative skewness means a long left tail, where a few
#      very low values usually pull the mean below the median. An example is
#      equity index returns, which have many small gains and occasional sharp
#      falls.

# Q5. Explain the IQR rule for identifying potential outliers. Why should an
#     outlier not be deleted automatically?
# Ans: IQR = Q3 - Q1, and values below Q1 - 1.5 x IQR or above Q3 + 1.5 x IQR
#      are flagged as potential outliers. A flagged value may be a data error,
#      but it may also be genuine, such as a large corporate loan or a
#      fraudulent transaction. Deleting it automatically can hide real risk and
#      bias the results. It should first be checked against the source and the
#      business context.

# Q6. Differentiate covariance and correlation.
# Ans: Covariance shows whether two variables move in the same or opposite
#      directions, but its size depends on their units. Correlation is
#      covariance divided by the product of the two standard deviations. It has
#      no units and always lies between -1 and +1, so it shows both direction
#      and strength. Covariance is used to calculate portfolio variance, while
#      correlation is easier to compare across asset pairs.

# Q7. What does a correlation coefficient close to -1 indicate? Explain one
#     possible portfolio implication.
# Ans: It indicates a strong negative linear relationship, so when one asset's
#      return is above its average, the other's tends to be below its average.
#      Combining two such assets can reduce portfolio risk sharply, because
#      losses in one are often offset by gains in the other. This makes the
#      second asset useful as a hedge. However, correlations can change,
#      especially during a market crisis.

# Q8. Explain why correlation does not establish causation.
# Ans: Correlation only shows that two variables move together, not that one
#      causes the other. The link may come from a third factor, reverse
#      causation or chance. For example, two bank stocks may rise together
#      because interest rates changed, not because one affects the other.
#      Causation needs economic logic and stronger evidence, such as controlled
#      analysis.

# Q9. Distinguish the dependent variable from an independent variable in a
#     regression model.
# Ans: The dependent variable (Y) is the outcome the model explains or predicts.
#      An independent variable (X) is a predictor used to explain changes in Y.
#      In lm(loan_amnt ~ annual_inc), loan amount is dependent and annual income
#      is independent. In R, Y is written to the left of ~ and X to the right.

# Q10. Explain the meaning of an intercept and a slope coefficient in simple
#      linear regression.
# Ans: The intercept is the predicted value of Y when X is zero. The slope is
#      the average change in Y linked to a one-unit increase in X. In
#      Loan = 50,000 + 0.28 x Income, the slope means each extra Re 1 of income
#      is associated with Re 0.28 more loan. The intercept may have no practical
#      meaning if X = 0 is unrealistic.

# Q11. What does R-squared measure? State one limitation of relying on it alone.
# Ans: R-squared measures the proportion of variation in the dependent variable
#      that the model explains. For example, an R-squared of 0.78 means 78% of
#      the variation is explained. Its main limitation is that it never falls
#      when a predictor is added, even an irrelevant one. It also does not prove
#      causation or good predictions on new data.

# Q12. Why is adjusted R-squared useful when comparing multiple regression
#      models?
# Ans: Adjusted R-squared penalises the model for each extra predictor. It rises
#      only if the new variable improves the fit by more than would be expected
#      by chance. This makes it fairer than R-squared when models have different
#      numbers of predictors. The models should have the same dependent variable
#      and the same data.

# Q13. Explain the meaning of a regression coefficient in a multiple regression
#      model, holding other predictors constant.
# Ans: It is the average change in Y linked to a one-unit increase in that
#      predictor while all other predictors stay the same. For example, an
#      income coefficient of 0.28 compares borrowers with the same DTI and
#      credit score but different incomes. This separates the effect of income
#      from the effects of the other variables in the model. It is still an
#      association, not proof of causation.

# Q14. What is multicollinearity? State two potential consequences for
#      regression interpretation.
# Ans: Multicollinearity occurs when two or more independent variables are
#      highly correlated with each other. First, it increases standard errors,
#      so an important variable may appear insignificant. Second, coefficients
#      become unstable and may change size or sign when a variable is added or
#      removed. It is checked using VIF, where values above 5 or 10 are commonly
#      treated as a concern.

# Q15. Explain the difference between a linear regression target and a logistic
#      regression target.
# Ans: Linear regression is used for a continuous numeric target, such as loan
#      amount or return. Logistic regression is used for a binary target, such
#      as default (1) or no default (0). Linear regression predicts the value
#      directly, while logistic regression predicts a probability between 0 and
#      1. In R, they use lm() and glm(..., family = binomial) respectively.

# Q16. What does an odds ratio greater than 1 indicate in a logistic default
#      model?
# Ans: It indicates that the odds of default rise as the predictor increases,
#      holding the other variables constant. For example, an odds ratio of 1.06
#      for DTI means each 1-unit rise in DTI raises the odds of default by 6%.
#      This is a change in odds, not in probability. The effect is significant
#      at 5% if the 95% confidence interval does not include 1.

# Q17. Explain the purpose of RSI and the conventional interpretation of
#      overbought and oversold zones.
# Ans: The Relative Strength Index is a momentum indicator from 0 to 100 that
#      compares the size of recent gains and losses, usually over 14 periods.
#      A reading above 70 is called overbought and one below 30 is called
#      oversold. These zones warn of a possible pullback or rebound, but they
#      are not automatic sell or buy signals. In a strong trend, RSI can stay
#      overbought or oversold for a long time.

# Q18. Explain how a trader may use SMA and EMA together. Include one limitation
#      of moving-average signals.
# Ans: SMA gives equal weight to all prices in the period, while EMA gives more
#      weight to recent prices and reacts faster. A trader may use a long SMA,
#      such as the 200-day, to identify the main trend and a short EMA, such as
#      the 20-day, to time entries. A short EMA crossing above a longer SMA is
#      read as bullish, and crossing below as bearish. The limitation is that
#      moving averages lag the price and give false signals in sideways markets.

# Q19. What do Bollinger Bands communicate about price volatility and relative
#      price position?
# Ans: Bollinger Bands usually have a 20-day SMA in the middle, with upper and
#      lower bands two standard deviations away. Wide bands show high volatility,
#      while narrow bands (a squeeze) show low volatility and may come before a
#      large move. A price near the upper band is relatively high and one near
#      the lower band is relatively low compared with recent prices. Touching a
#      band is not a reversal signal on its own.

# Q20. Explain how higher highs and higher lows identify an uptrend, and why a
#      single down day does not necessarily reverse it.
# Ans: Higher highs show that buyers keep pushing the price above earlier peaks,
#      and higher lows show that they step in earlier on each fall. Together,
#      they form an uptrend. A single down day is often a normal pullback or
#      profit booking within the trend. A reversal is suspected only when the
#      structure breaks, such as a fall below the last higher low followed by a
#      lower high.

# Q21. Explain the distinction between support and resistance levels.
# Ans: Support is a price zone below the current price where buying interest may
#      stop a fall. Resistance is a zone above the current price where selling
#      pressure may stop a rise. If the price breaks either level with strong
#      volume, the roles may switch, so old resistance can become new support.
#      Both are zones based on past behaviour, not guaranteed exact prices.

# Q22. Describe the accumulation, public participation and distribution phases
#      under Dow Theory.
# Ans: In accumulation, informed investors buy quietly while market sentiment is
#      still weak and prices move sideways. In public participation, the trend
#      becomes clear, more investors join, and prices and volume rise strongly.
#      This is usually the longest phase. In distribution, informed investors
#      sell to late buyers while optimism is high, and the uptrend loses
#      strength.

# Q23. Define holding-period return and distinguish it from CAGR.
# Ans: Holding-period return is the total return over the whole investment
#      period: (Ending value - Beginning value + Income) / Beginning value.
#      CAGR is the constant yearly rate that gives the same growth:
#      (Ending value / Beginning value)^(1/years) - 1. For example, Rs 100
#      growing to Rs 144 in 2 years is an HPR of 44% but a CAGR of 20%. CAGR is
#      better for comparing investments held for different periods.

# Q24. Explain why portfolio variance is not simply the weighted average of
#      individual asset variances.
# Ans: Portfolio variance depends on how assets move together as well as on
#      their own variances. For two assets, it is
#      w1^2 x Var1 + w2^2 x Var2 + 2 x w1 x w2 x Cov12. When correlation is below
#      1, some movements offset each other and portfolio risk falls below the
#      weighted average of the individual SDs. This is the benefit of
#      diversification.

# Q25. Differentiate Sharpe ratio, Sortino ratio and Treynor ratio.
# Ans: All three measure excess return per unit of risk, but each uses a
#      different risk measure. Sharpe = (Rp - Rf) / SD and uses total risk.
#      Sortino = (Rp - target) / Downside deviation and counts only returns
#      below the target, which is often Rf. Treynor = (Rp - Rf) / Beta and uses
#      only market risk, so it suits well-diversified portfolios.

# Q26. Explain Value at Risk (VaR) and Expected Shortfall (ES).
# Ans: VaR is the loss that should not be exceeded at a given confidence level
#      over a given period. For example, a one-day 95% VaR of 2% means the loss
#      should exceed 2% on only about 5% of days. ES is the average loss on those
#      worst 5% of days. ES is therefore at least as large as VaR and shows how
#      severe extreme losses can be, which VaR does not.

# Q27. What is tracking error? How does it differ from total portfolio
#      volatility?
# Ans: Tracking error is the standard deviation of the difference between
#      portfolio and benchmark returns. It measures active risk, meaning how
#      closely the portfolio follows its benchmark. Total volatility is the SD
#      of the portfolio's own returns, without reference to a benchmark. An
#      index fund can therefore have high volatility but a tracking error close
#      to zero.

# Q28. Explain Jensen's alpha and its relationship with CAPM.
# Ans: Jensen's alpha is the portfolio's actual return minus the return CAPM
#      requires for its beta: Alpha = Rp - [Rf + Beta x (Rm - Rf)]. A positive
#      alpha means the portfolio earned more than its market risk justified, and
#      a negative alpha means it earned less. For example, with Rp = 14%,
#      Rf = 6%, Beta = 1 and Rm = 12%, alpha is +2%. The result depends on the
#      benchmark and the beta estimate used.

# Q29. What is return contribution analysis? How does it help identify the
#      sources of portfolio performance?
# Ans: It breaks the portfolio return into the part earned by each asset or
#      sector, where Contribution = Weight x Return. For a single period, the
#      contributions add up to the total portfolio return. It shows which
#      holdings added value, which reduced it, and whether performance depended
#      on only a few positions. Unlike attribution, it does not compare the
#      portfolio with a benchmark.

# Q30. Explain allocation, selection and interaction effects in Brinson-Fachler
#      attribution.
# Ans: Allocation = (Wp - Wb) x (Rb_sector - Rb_total) and measures the value
#      added by sector weights. Selection = Wb x (Rp_sector - Rb_sector) and
#      measures the value added by choosing securities within a sector.
#      Interaction = (Wp - Wb) x (Rp_sector - Rb_sector) and is the combined
#      effect of both decisions. Added across all sectors, the three effects
#      equal the portfolio's active return.
