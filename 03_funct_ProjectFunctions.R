# 03_funct_ProjectFunctions.R
# Functions used to create variables and summarize models.

# annualized_growth: average yearly growth (%) from start to end over n_years.
#   Example: 100 -> 121 over 2 years gives 10 (% per year).
annualized_growth <- function(start, end, n_years) {
  growth <- 100 * ((end / start)^(1 / n_years) - 1)
  return(growth)
}

# edu_row: one row with the results for education spending in a linear model.
#   Education spending is always the first predictor, so it is row 2 of the
#   coefficient table (row 1 is the intercept).
#   Columns of the table: 1 = estimate, 2 = std. error, 4 = p-value.
edu_row <- function(model, name) {
  coefs <- summary(model)[["coefficients"]]
  row <- data.frame(model     = name,
                    estimate  = round(coefs[2, 1], 3),
                    std_error = round(coefs[2, 2], 3),
                    p_value   = round(coefs[2, 4], 3),
                    r_squared = round(summary(model)[["r.squared"]], 3))
  return(row)
}
