# 05_funct_Models.R
# Helper functions for fitting, comparing and checking the cross-country models
# in 41_Analysis.Rmd. Base R only (plus MASS::rlm called with ::).

# ---------------------------------------------------------------------------
# term_table : one row per model with the estimate of a chosen coefficient
#   Input : models - named list of fitted lm or glm objects
#           term   - coefficient name to report, e.g. "edu_pct_gdp"
#   Output: data frame with columns model, estimate, std_error, p_value, n,
#           r_squared (NA for glm models)
# ---------------------------------------------------------------------------
term_table <- function(models, term) {
  rows <- lapply(names(models), function(name) {
    m  <- models[[name]]
    cf <- summary(m)[["coefficients"]]
    r2 <- if (inherits(m, "glm")) NA else summary(m)[["r.squared"]]
    data.frame(model     = name,
               estimate  = cf[term, 1],
               std_error = cf[term, 2],
               p_value   = cf[term, 4],
               n         = nobs(m),
               r_squared = r2)
  })
  do.call(rbind, rows)
}

# ---------------------------------------------------------------------------
# vif_values : variance inflation factor of each predictor in a linear model
#   Input : model - fitted lm object with numeric predictors only
#   Output: named numeric vector; VIF_j = 1 / (1 - R^2_j), where R^2_j comes
#           from regressing predictor j on the other predictors. Values above
#           about 5 indicate strong collinearity.
# ---------------------------------------------------------------------------
vif_values <- function(model) {
  X <- model.matrix(model)[, -1, drop = FALSE]   # drop the intercept
  sapply(colnames(X), function(j) {
    r2 <- summary(lm(X[, j] ~ X[, colnames(X) != j]))[["r.squared"]]
    1 / (1 - r2)
  })
}

# ---------------------------------------------------------------------------
# top_influence : the most influential observations by Cook's distance
#   Input : model - fitted lm object; data - data frame used to fit it
#           id_col - column with labels (e.g. "country"); k - how many to show
#   Output: data frame with columns label and cooks_d, largest first
# ---------------------------------------------------------------------------
top_influence <- function(model, data, id_col, k = 5) {
  cd  <- cooks.distance(model)
  ord <- order(cd, decreasing = TRUE)[1:k]
  data.frame(label = data[[id_col]][ord], cooks_d = cd[ord], row.names = NULL)
}

# ---------------------------------------------------------------------------
# confusion_table : classification results of a logistic model
#   Input : prob   - fitted probabilities; actual - 0/1 outcomes
#           cutoff - predict 1 when prob > cutoff (default 0.5)
#   Output: list with table (2x2 counts) and accuracy (proportion correct)
# ---------------------------------------------------------------------------
confusion_table <- function(prob, actual, cutoff = 0.5) {
  predicted <- as.integer(prob > cutoff)
  tab <- table(Predicted = predicted, Actual = actual)
  list(table = tab, accuracy = mean(predicted == actual))
}
