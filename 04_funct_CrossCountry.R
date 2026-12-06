# 04_funct_CrossCountry.R
# Functions for the cross-country part of the project.
# All World Bank files are "wide": one row per country and one column per year
# (columns named "2000", "2001", ...).

# ---------------------------------------------------------------------------
# read_wdi : read a World Bank indicator file (API_*.csv format)
#   Input : path - path to the csv file
#   Output: data frame, one row per country, one column per year
#   Notes : the first 4 lines of these files are notes, so we skip them.
#           check.names = FALSE keeps the year columns named "2000", not "X2000".
#           Each line ends with an extra comma, which creates an empty last
#           column with no name; we remove it.
# ---------------------------------------------------------------------------
read_wdi <- function(path) {
  df <- read.csv(path, skip = 4, check.names = FALSE)
  df[, names(df) != ""]
}

# ---------------------------------------------------------------------------
# average_years : average of each row over a range of year columns
#   Input : df - wide data frame with year columns; first_year, last_year
#   Output: numeric vector, one average per row (missing years are ignored;
#           NaN if a country has no data at all in the period)
# ---------------------------------------------------------------------------
average_years <- function(df, first_year, last_year) {
  year_cols <- as.character(first_year:last_year)
  rowMeans(df[, year_cols], na.rm = TRUE)
}

# ---------------------------------------------------------------------------
# count_years : number of years with data for each row
#   Input : df - wide data frame with year columns; first_year, last_year
#   Output: numeric vector, one count per row
# ---------------------------------------------------------------------------
count_years <- function(df, first_year, last_year) {
  year_cols <- as.character(first_year:last_year)
  rowSums(!is.na(df[, year_cols]))
}

# ---------------------------------------------------------------------------
# annualized_growth : average yearly growth rate (%) between two values
#   Input : start, end - numeric vectors (e.g. GDP per capita in 2010 and 2019)
#           n_years    - number of years between them
#   Output: numeric vector, average yearly growth in percent
#   Example: 100 -> 121 over 2 years gives 10 (% per year)
# ---------------------------------------------------------------------------
annualized_growth <- function(start, end, n_years) {
  100 * ((end / start)^(1 / n_years) - 1)
}

# ---------------------------------------------------------------------------
# describe_variable : summary statistics of one variable
#   Input : x - numeric vector
#   Output: named numeric vector with n, mean, sd, min, median, max
# ---------------------------------------------------------------------------
describe_variable <- function(x) {
  c(n      = sum(!is.na(x)),
    mean   = mean(x, na.rm = TRUE),
    sd     = sd(x, na.rm = TRUE),
    min    = min(x, na.rm = TRUE),
    median = median(x, na.rm = TRUE),
    max    = max(x, na.rm = TRUE))
}
