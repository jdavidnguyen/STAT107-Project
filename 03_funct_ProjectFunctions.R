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

#' Compute row-wise mean across a range of year columns
#'
#' Looks for year columns matching `years` (supporting both `XYYYY` and `YYYY`
#' column names), coerces values to numeric, and calculates the mean per row.
#'
#' @param df A data.frame with year columns (e.g., `X2000:X2009`).
#' @param years Integer/numeric vector of years to average (e.g., `2000:2009`).
#' @param na.rm Logical; whether to ignore NA values when averaging (default TRUE).
#'
#' @return Numeric vector of row means (with `NaN` converted to `NA`).
average_years <- function(df, years, na.rm = TRUE) {
  x_cols <- paste0("X", years)
  plain_cols <- as.character(years)
  
  cols <- if (all(x_cols %in% names(df))) {
    x_cols
  } else if (all(plain_cols %in% names(df))) {
    plain_cols
  } else {
    stop("Could not find all requested year columns in data.frame.")
  }
  
  num_mat <- sapply(df[, cols, drop = FALSE], function(col) {
    suppressWarnings(as.numeric(col))
  })
  num_mat <- as.matrix(num_mat)
  
  means <- rowMeans(num_mat, na.rm = na.rm)
  means[is.nan(means)] <- NA_real_
  return(means)
}

#' Count non-missing year observations per row across a range of years
#'
#' @param df A data.frame with year columns (e.g., `X2000:X2009`).
#' @param years Integer/numeric vector of years to check (e.g., `2000:2009`).
#'
#' @return Integer vector of non-missing observation counts per row.
count_years <- function(df, years) {
  x_cols <- paste0("X", years)
  plain_cols <- as.character(years)
  
  cols <- if (all(x_cols %in% names(df))) {
    x_cols
  } else if (all(plain_cols %in% names(df))) {
    plain_cols
  } else {
    stop("Could not find all requested year columns in data.frame.")
  }
  
  num_mat <- sapply(df[, cols, drop = FALSE], function(col) {
    suppressWarnings(as.numeric(col))
  })
  num_mat <- as.matrix(num_mat)
  
  as.integer(rowSums(!is.na(num_mat)))
}

average_years <- function(df, years, na.rm = TRUE) {
  n <- nrow(df)
  if (n == 0) {
    stop("Input data.frame has 0 rows.")
  }
  
  x_cols <- paste0("X", years)
  plain_cols <- as.character(years)
  
  if (all(x_cols %in% names(df))) {
    cols <- x_cols
  } else if (all(plain_cols %in% names(df))) {
    cols <- plain_cols
  } else {
    stop("Could not find all requested year columns in data.frame.")
  }
  
  num_df <- as.data.frame(lapply(df[, cols, drop = FALSE], function(col) {
    suppressWarnings(as.numeric(col))
  }))
  num_mat <- as.matrix(num_df)
  
  means <- rowMeans(num_mat, na.rm = na.rm)
  means[is.nan(means)] <- NA_real_
  as.numeric(means)
}

count_years <- function(df, years) {
  n <- nrow(df)
  if (n == 0) {
    stop("Input data.frame has 0 rows.")
  }
  
  x_cols <- paste0("X", years)
  plain_cols <- as.character(years)
  
  if (all(x_cols %in% names(df))) {
    cols <- x_cols
  } else if (all(plain_cols %in% names(df))) {
    cols <- plain_cols
  } else {
    stop("Could not find all requested year columns in data.frame.")
  }
  
  num_df <- as.data.frame(lapply(df[, cols, drop = FALSE], function(col) {
    suppressWarnings(as.numeric(col))
  }))
  num_mat <- as.matrix(num_df)
  
  as.integer(rowSums(!is.na(num_mat)))
}

average_years <- function(df, years, na.rm = TRUE) {
  n <- nrow(df)
  if (n == 0) {
    stop("Input data.frame has 0 rows.")
  }
  
  x_cols <- paste0("X", years)
  plain_cols <- as.character(years)
  
  cols <- intersect(x_cols, names(df))
  if (length(cols) == 0) {
    cols <- intersect(plain_cols, names(df))
  }
  if (length(cols) == 0) {
    stop("None of the requested year columns were found in data.frame.")
  }
  
  num_df <- as.data.frame(lapply(df[, cols, drop = FALSE], function(col) {
    suppressWarnings(as.numeric(col))
  }))
  num_mat <- as.matrix(num_df)
  
  means <- rowMeans(num_mat, na.rm = na.rm)
  means[is.nan(means)] <- NA_real_
  as.numeric(means)
}

count_years <- function(df, years) {
  n <- nrow(df)
  if (n == 0) {
    stop("Input data.frame has 0 rows.")
  }
  
  x_cols <- paste0("X", years)
  plain_cols <- as.character(years)
  
  cols <- intersect(x_cols, names(df))
  if (length(cols) == 0) {
    cols <- intersect(plain_cols, names(df))
  }
  if (length(cols) == 0) {
    stop("None of the requested year columns were found in data.frame.")
  }
  
  num_df <- as.data.frame(lapply(df[, cols, drop = FALSE], function(col) {
    suppressWarnings(as.numeric(col))
  }))
  num_mat <- as.matrix(num_df)
  
  as.integer(rowSums(!is.na(num_mat)))
}
