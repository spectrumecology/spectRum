#' Check for Missing Data Frame Columns
#'
#' Checks whether a data frame contains a specified set of required
#' column names. Returns any missing column names and displays a message
#' identifying missing or present columns.
#'
#' Useful for validating input files before performing data processing
#' or analysis.
#'
#' @param df A data frame to check.
#' @param col_names A character vector of required column names.
#' @param name Character. Optional name identifying the data frame or
#'   input file, used in the output message. Defaults to "".
#'
#' @return A character vector containing the names of missing columns.
#'   Returns NULL if all required columns are present.
#'
#' @examples
#' df <- data.frame(
#'   site_id = 1:5,
#'   site_name = letters[1:5]
#' )
#'
#' missing_cols_check(
#'   df,
#'   col_names = c("site_id", "site_name", "site_type"),
#'   name = "PDS"
#' )
#'
#' @export

missing_cols_check <- function(df, col_names, name = "") {
  
  # Check for missing column names
  missing_site_cols <- base::setdiff(col_names, base::colnames(df))
  
  # Remove NAs
  missing_site_cols <- missing_site_cols[!base::is.na(missing_site_cols)]
  
  if (base::length(missing_site_cols) > 0) {
    
    message(
      paste0(
        "The following columns are missing in the ",
        name, " file: ",
        base::paste(missing_site_cols, collapse = ", ")
      )
    )
    
    return(missing_site_cols)
    
  } else {
    
    message(
      "All required columns are present in the ",
      name, " file."
    )
    
    return(NULL)
    
  }
  
}