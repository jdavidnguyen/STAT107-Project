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

#' Load and clean a single CSV dataset
#'
#' Reads a CSV file via a relative path, checks optional column filtering and
#' missing-value removal, and attaches a `source_dataset` column.
#'
#' @param file_path Character string with the relative path to the CSV file.
#' @param dataset_label Character string used in `source_dataset` and list names.
#' @param keep_cols Optional character vector of column names to keep.
#' @param drop_na_cols Optional character vector of columns checked for NA.
#'
#' @return A cleaned data.frame with a `source_dataset` column.
load_clean_csv <- function(file_path,
                           dataset_label,
                           keep_cols = NULL,
                           drop_na_cols = NULL) {
  if (!file.exists(file_path)) {
    stop("CSV file not found: ", file_path)
  }
  
  # Standard CSV read using a relative project path
  df <- utils::read.csv(file_path, stringsAsFactors = FALSE)
  
  # Keep only requested columns if specified
  if (!is.null(keep_cols)) {
    missing_cols <- setdiff(keep_cols, names(df))
    if (length(missing_cols) > 0) {
      stop(
        "Missing columns in ", file_path, ": ",
        paste(missing_cols, collapse = ", ")
      )
    }
    df <- df[, keep_cols, drop = FALSE]
  }
  
  # Remove rows with NA in key columns if specified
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
  
  df$source_dataset <- dataset_label
  rownames(df) <- NULL
  
  return(df)
}

#' Clean a batch of new CSV datasets into a named list
#'
#' @param csv_paths Named character vector of relative CSV file paths.
#' @param keep_cols Optional character vector of column names to keep.
#' @param drop_na_cols Optional character vector of columns checked for NA.
#'
#' @return A named list of cleaned data.frame objects.
clean_new_csv_batch <- function(csv_paths,
                                keep_cols = NULL,
                                drop_na_cols = NULL) {
  if (is.null(names(csv_paths)) || any(names(csv_paths) == "")) {
    stop("`csv_paths` must be a named character vector.")
  }
  
  cleaned_batch <- lapply(names(csv_paths), function(label) {
    load_clean_csv(
      file_path = csv_paths[[label]],
      dataset_label = label,
      keep_cols = keep_cols,
      drop_na_cols = drop_na_cols
    )
  })
  
  names(cleaned_batch) <- names(csv_paths)
  return(cleaned_batch)
}