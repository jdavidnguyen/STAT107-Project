# 05_funct_Models.R
# Small helper functions used in 41_Analysis.Rmd.

# ---------------------------------------------------------------------------
# coef_row : results for one coefficient of a linear model, as one table row
#   Input : model      - fitted lm object
#           model_name - label for the row, e.g. "M1"
#           term       - coefficient name (default "edu_pct_gdp")
#   Output: data frame with one row: model, estimate, std_error, p_value,
#           r_squared, n
# ---------------------------------------------------------------------------
coef_row <- function(model, model_name, term = "edu_pct_gdp") {
  coefs <- summary(model)$coefficients
  data.frame(model     = model_name,
             estimate  = coefs[term, "Estimate"],
             std_error = coefs[term, "Std. Error"],
             p_value   = coefs[term, "Pr(>|t|)"],
             r_squared = summary(model)$r.squared,
             n         = nrow(model$model))
}

# ---------------------------------------------------------------------------
# coef_ci : confidence interval for one coefficient, using the T-distribution
#           CI = estimate +/- T(1 - alpha/2) x standard error
#   Input : model - fitted lm object; term - coefficient name
#           conf  - confidence level (default 0.95)
#   Output: numeric vector c(lower, upper)
# ---------------------------------------------------------------------------
coef_ci <- function(model, term = "edu_pct_gdp", conf = 0.95) {
  alpha <- 1 - conf
  est   <- summary(model)$coefficients[term, "Estimate"]
  se    <- summary(model)$coefficients[term, "Std. Error"]
  q     <- qt(p = 1 - alpha / 2, df = model$df.residual)
  est + c(-q, q) * se
}

# ---------------------------------------------------------------------------
# accuracy : share of observations a logistic model classifies correctly
#   Input : prob   - predicted probabilities (from predict(type = "response"))
#           actual - observed 0/1 values
#   Output: number between 0 and 1
# ---------------------------------------------------------------------------
accuracy <- function(prob, actual) {
  pred <- ifelse(prob > 0.5, 1, 0)
  mean(pred == actual)
}
