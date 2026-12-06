# 04_funct_CrossCountry.R
# Functions for the cross-country part of the project: reading World Bank
# indicator files, removing regional/income aggregates, and summarising each
# country over a period. Uses dplyr/tidyr from 00_requirements.R.

# ---------------------------------------------------------------------------
# read_wdi_indicator : read a World Bank WDI indicator file (API_*.csv format)
#   Input : path       - path to the csv (4 header lines, then one row per
#                        country, one column per year)
#           value_name - name to give the value column, e.g. "gdp_pc"
#   Output: long data frame with columns code, year (integer) and value_name;
#           missing values are dropped
# ---------------------------------------------------------------------------
read_wdi_indicator <- function(path, value_name) {
  raw <- read.csv(path, skip = 4, check.names = FALSE)
  year_cols <- grep("^[0-9]{4}$", names(raw), value = TRUE)
  long <- raw %>%
    select(code = `Country Code`, all_of(year_cols)) %>%
    pivot_longer(cols = all_of(year_cols), names_to = "year", values_to = "value") %>%
    mutate(year = as.integer(year), value = as.numeric(value)) %>%
    filter(!is.na(value))
  names(long)[names(long) == "value"] <- value_name
  return(long)
}

# ---------------------------------------------------------------------------
# read_country_metadata : read the World Bank country list and keep only real
#                         countries (aggregates such as "World" or "Euro area"
#                         have an empty Region)
#   Input : path - path to WB_country_metadata.csv
#   Output: data frame with columns code, country, region, income_group
# ---------------------------------------------------------------------------
read_country_metadata <- function(path) {
  meta <- read.csv(path, check.names = FALSE)
  meta <- meta[meta[["Region"]] != "", ]
  data.frame(code         = meta[["Country Code"]],
             country      = meta[["TableName"]],
             region       = meta[["Region"]],
             income_group = meta[["IncomeGroup"]])
}

# ---------------------------------------------------------------------------
# period_mean : average of a variable for each country over a range of years
#   Input : long_df    - long data frame with columns code, year and value_col
#           value_col  - name of the column to average (string)
#           first_year, last_year - the period (inclusive)
#           min_years  - countries with fewer non-missing years are dropped
#   Output: data frame with columns code and value_col (the period average)
# ---------------------------------------------------------------------------
period_mean <- function(long_df, value_col, first_year, last_year, min_years) {
  in_period <- long_df[long_df[["year"]] >= first_year &
                         long_df[["year"]] <= last_year, ]
  out <- in_period %>%
    group_by(code) %>%
    summarise(n_years = n(), avg = mean(.data[[value_col]]), .groups = "drop") %>%
    filter(n_years >= min_years) %>%
    select(code, avg)
  names(out)[2] <- value_col
  return(as.data.frame(out))
}

# ---------------------------------------------------------------------------
# value_in_year : value of a variable for each country in one year
#   Input : long_df - long data frame with columns code, year and value_col
#           value_col - column name (string); yr - the year
#           new_name  - name for the output column
#   Output: data frame with columns code and new_name
# ---------------------------------------------------------------------------
value_in_year <- function(long_df, value_col, yr, new_name) {
  out <- long_df[long_df[["year"]] == yr, c("code", value_col)]
  names(out)[2] <- new_name
  return(as.data.frame(out))
}

# ---------------------------------------------------------------------------
# annualized_growth : average yearly growth rate (%) between two values
#   Input : start, end - numeric vectors (e.g. GDP per capita in 2010 and 2019)
#           n_years    - number of years between them
#   Output: numeric vector, compound annual growth rate in percent
# ---------------------------------------------------------------------------
annualized_growth <- function(start, end, n_years) {
  100 * ((end / start)^(1 / n_years) - 1)
}
