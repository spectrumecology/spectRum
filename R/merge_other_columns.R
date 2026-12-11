#' Merge Other Columns
#'
#' Identifies columns ending in "_other" and merges their values into
#' corresponding base columns with the matching name.
#'
#' If the base column is empty or NA, the value from the "_other"
#' column is used. If both columns contain values, they are combined
#' into a comma-separated character string.
#'
#' After merging, all columns ending in "_other" are removed from
#' the data frame.
#'
#' @param df A data frame containing columns to merge. Columns ending
#'   in "_other" are matched to existing columns with the suffix removed.
#'
#' @return A data frame with merged values and all "_other" columns removed.
#'
#' @examples
#' df <- data.frame(
#'   site_id = 1:3,
#'   species = c("Eucalyptus", "", "Melaleuca"),
#'   species_other = c("", "Acacia", "Eucalyptus"),
#'   stringsAsFactors = FALSE
#' )
#'
#' df <- merge_other_columns(df)
#'
#' @export

merge_other_columns <- function(df) {
  
  # Get columns with "_other" suffix
  other_cols <- base::grep(
    "_other$",
    base::colnames(df),
    value = TRUE
  )
  
  for (col in other_cols) {
    
    # Get the base column name
    base_col <- base::sub("_other$", "", col)
    
    if (base_col %in% base::colnames(df)) {
      
      # Merge the "_other" data into the base column
      df[[base_col]] <- base::ifelse(
        df[[base_col]] == "" | base::is.na(df[[base_col]]),
        df[[col]],
        base::ifelse(
          df[[col]] == "" | base::is.na(df[[col]]),
          df[[base_col]],
          base::paste(df[[base_col]], df[[col]], sep = ",")
        )
      )
    }
  }
  
  # Drop "_other" columns
  df <- df[, !(base::colnames(df) %in% other_cols), drop = FALSE]
  
  return(df)
  
}
