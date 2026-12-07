select_country_years <- function(raw_df) {
  # Select country name, code, and columns from 1970 to 2025
  clean_df <- raw_df %>%
    select(Country = REF_AREA_LABEL, Code = REF_AREA, `1970`:`2025`)
  
  return(clean_df)
}


make_data_long <- function(wide_df) {
  long_df <- wide_df %>%
    pivot_longer(
      cols = `1970`:`2025`,
      names_to = "Year",
      values_to = "Edu_Expenditure_Pct_GDP"
    ) %>%
    mutate(
      Year = as.integer(Year),
      Edu_Expenditure_Pct_GDP = as.numeric(Edu_Expenditure_Pct_GDP)
    ) %>%
    filter(!is.na(Edu_Expenditure_Pct_GDP))
  
  return(long_df)
}

#' Load and standardize a single dataset file
#'
#' Reads a CSV or Excel file using a relative path, attaches a dataset label,
#' optionally keeps selected columns, and removes rows with missing values in
#' key variables.
#'
#' @param file_path Character string giving the relative path to the data file
#'   (for example, "data/dataset_1.csv").
#' @param dataset_label Character string identifying which dataset the rows
#'   came from (for example, "dataset_1").
#' @param keep_cols Optional character vector of column names to keep. If NULL,
#'   all columns are kept.
#' @param drop_na_cols Optional character vector of column names checked for
#'   missing values (NA). Rows with NA in these columns are removed.
#' @param sheet Optional sheet name or index when reading an .xlsx file.
#'
#' @return A cleaned data.frame with a `source_dataset` column.
load_and_clean_dataset <- function(file_path,
                                   dataset_label,
                                   keep_cols = NULL,
                                   drop_na_cols = NULL,
                                   sheet = 1) {
  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }
  
  ext <- tolower(tools::file_ext(file_path))
  
  # Read data based on file extension
  df <- if (ext == "csv") {
    utils::read.csv(file_path, stringsAsFactors = FALSE)
  } else if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Package 'readxl' is required to read Excel files.")
    }
    as.data.frame(readxl::read_excel(file_path, sheet = sheet))
  } else {
    stop("Unsupported file extension '", ext, "' for file: ", file_path)
  }
  
  # Optionally restrict to columns needed for the analysis
  if (!is.null(keep_cols)) {
    missing_cols <- setdiff(keep_cols, names(df))
    if (length(missing_cols) > 0) {
      stop(
        "Missing expected columns in ", file_path, ": ",
        paste(missing_cols, collapse = ", ")
      )
    }
    df <- df[, keep_cols, drop = FALSE]
  }
  
  # Optionally drop rows with missing values in specified columns
  if (!is.null(drop_na_cols)) {
    missing_na_cols <- setdiff(drop_na_cols, names(df))
    if (length(missing_na_cols) > 0) {
      stop(
        "Missing drop_na_cols in ", file_path, ": ",
        paste(missing_na_cols, collapse = ", ")
      )
    }
    complete_rows <- stats::complete.cases(df[, drop_na_cols, drop = FALSE])
    df <- df[complete_rows, , drop = FALSE]
  }
  
  # Tag each row with its dataset source
  df$source_dataset <- dataset_label
  rownames(df) <- NULL
  
  return(df)
}

#' Load and standardize a single dataset file
#'
#' Reads a CSV or Excel file using a relative path, attaches a dataset label,
#' optionally keeps selected columns, and removes rows with missing values in
#' key variables.
#'
#' @param file_path Character string giving the relative path to the data file
#'   (for example, "data/dataset_1.csv").
#' @param dataset_label Character string identifying which dataset the rows
#'   came from (for example, "dataset_1").
#' @param keep_cols Optional character vector of column names to keep. If NULL,
#'   all columns are kept.
#' @param drop_na_cols Optional character vector of column names checked for
#'   missing values (NA). Rows with NA in these columns are removed.
#' @param sheet Optional sheet name or index when reading an .xlsx file.
#'
#' @return A cleaned data.frame with a `source_dataset` column.
load_and_clean_dataset <- function(file_path,
                                   dataset_label,
                                   keep_cols = NULL,
                                   drop_na_cols = NULL,
                                   sheet = 1) {
  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }
  
  ext <- tolower(tools::file_ext(file_path))
  
  # Read data based on file extension
  df <- if (ext == "csv") {
    utils::read.csv(file_path, stringsAsFactors = FALSE)
  } else if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Package 'readxl' is required to read Excel files.")
    }
    as.data.frame(readxl::read_excel(file_path, sheet = sheet))
  } else {
    stop("Unsupported file extension '", ext, "' for file: ", file_path)
  }
  
  # Optionally restrict to columns needed for the analysis
  if (!is.null(keep_cols)) {
    missing_cols <- setdiff(keep_cols, names(df))
    if (length(missing_cols) > 0) {
      stop(
        "Missing expected columns in ", file_path, ": ",
        paste(missing_cols, collapse = ", ")
      )
    }
    df <- df[, keep_cols, drop = FALSE]
  }
  
  # Optionally drop rows with missing values in specified columns
  if (!is.null(drop_na_cols)) {
    missing_na_cols <- setdiff(drop_na_cols, names(df))
    if (length(missing_na_cols) > 0) {
      stop(
        "Missing drop_na_cols in ", file_path, ": ",
        paste(missing_na_cols, collapse = ", ")
      )
    }
    complete_rows <- stats::complete.cases(df[, drop_na_cols, drop = FALSE])
    df <- df[complete_rows, , drop = FALSE]
  }
  
  # Tag each row with its dataset source
  df$source_dataset <- dataset_label
  rownames(df) <- NULL
  
  return(df)
}

# Load and clean multiple datasets at once
#
# Applies `load_and_clean_dataset()` across a named character vector of file
# paths and returns a named list of cleaned data.frames.
#
# @param file_map Named character vector where names are dataset labels and
#   values are relative file paths.
# @param keep_cols Optional character vector of column names to keep.
# @param drop_na_cols Optional character vector of column names checked for NA.
#
# @return A named list of cleaned data.frame objects.
clean_multiple_datasets <- function(file_map,
                                    keep_cols = NULL,
                                    drop_na_cols = NULL) {
  if (is.null(names(file_map)) || any(names(file_map) == "")) {
    stop("`file_map` must be a named character vector (e.g., c(ds1 = 'data/a.csv')).")
  }
  
  cleaned_list <- lapply(names(file_map), function(label) {
    load_and_clean_dataset(
      file_path = file_map[[label]],
      dataset_label = label,
      keep_cols = keep_cols,
      drop_na_cols = drop_na_cols
    )
  })
  
  names(cleaned_list) <- names(file_map)
  return(cleaned_list)
}