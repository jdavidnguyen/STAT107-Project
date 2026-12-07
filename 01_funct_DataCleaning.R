select_country_years <- function(raw_df) {
  # Select country name, code, and columns from 1970 to 2025
  clean_df <- raw_df %>%
    select(Country = REF_AREA_LABEL, Code = REF_AREA, `1970`:`2025`)
  
  return(clean_df)
}

#' Load and clean a single CSV or Excel dataset
#'
#' Reads a .csv file via read.csv() or a .xlsx file via readxl::read_excel(),
#' checks optional column selection and missing-value filtering, and attaches a
#' `source_dataset` label.
#'
#' @param file_path Relative path to a .csv or .xlsx file.
#' @param dataset_label Dataset label stored in `source_dataset` and list names.
#' @param keep_cols Optional character vector of column names to keep.
#' @param drop_na_cols Optional character vector of column names checked for NA.
#' @param sheet Sheet name or number for .xlsx files (default 1).
#'
#' @return A data.frame with a `source_dataset` column.
load_clean_dataset <- function(file_path,
                               dataset_label,
                               keep_cols = NULL,
                               drop_na_cols = NULL,
                               sheet = 1) {
  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }
  
  ext <- tolower(tools::file_ext(file_path))
  
  # Read CSV files with read.csv() and Excel files with readxl::read_excel()
  if (ext == "csv") {
    df <- utils::read.csv(file_path, stringsAsFactors = FALSE)
  } else if (ext == "xlsx") {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Package 'readxl' is required to read .xlsx files. Add it to 00_requirements.R.")
    }
    df <- as.data.frame(readxl::read_excel(file_path, sheet = sheet))
  } else {
    stop("Unsupported file extension '.", ext, "' for file: ", file_path)
  }
  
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
  
  # Drop rows with missing values in specified columns if requested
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

#' Load and clean a named vector of CSV and/or Excel file paths
#'
#' @param file_paths Named character vector of relative file paths.
#' @param keep_cols Optional character vector of column names to keep.
#' @param drop_na_cols Optional character vector of columns checked for NA.
#'
#' @return A named list of cleaned data.frame objects.
clean_dataset_batch <- function(file_paths,
                                keep_cols = NULL,
                                drop_na_cols = NULL) {
  if (is.null(names(file_paths)) || any(names(file_paths) == "")) {
    stop("`file_paths` must be a named character vector.")
  }
  
  out <- lapply(names(file_paths), function(label) {
    load_clean_dataset(
      file_path = file_paths[[label]],
      dataset_label = label,
      keep_cols = keep_cols,
      drop_na_cols = drop_na_cols
    )
  })
  
  names(out) <- names(file_paths)
  return(out)
}

#' Select country identifier and a range of year columns from wide data
#'
#' @param df A data.frame containing `REF_AREA` and `X`-prefixed year columns.
#' @param start_year First year in the range (default 2010).
#' @param end_year Last year in the range (default 2025).
#' @param rename_ref_to_code Logical; if TRUE, renames `REF_AREA` to `Code`.
#'
#' @return A data.frame with `REF_AREA` (or `Code`) and requested year columns.
select_country_years <- function(df,
                                 start_year = 2010,
                                 end_year = 2025,
                                 rename_ref_to_code = FALSE) {
  years <- seq(start_year, end_year)
  x_cols <- paste0("X", years)
  
  missing_cols <- setdiff(x_cols, names(df))
  if (length(missing_cols) > 0) {
    stop("Missing expected year columns: ", paste(missing_cols, collapse = ", "))
  }
  
  out <- dplyr::select(df, REF_AREA, dplyr::all_of(x_cols))
  
  if (rename_ref_to_code) {
    names(out)[names(out) == "REF_AREA"] <- "Code"
  }
  
  return(out)
}
