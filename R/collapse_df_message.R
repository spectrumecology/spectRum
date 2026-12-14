#' Collapse a Data Frame into a Message
#'
#' Converts a data frame into a message printed to the console. The function
#' supports two options: grouping by one column and collapsing the values
#' of another column, or printing the entire data frame as a message.
#'
#' @param x A data frame or tibble to convert into a message.
#' @param group_by Optional character string specifying the column to group by.
#'   If supplied, `paste_col` must also be specified.
#' @param paste_col Optional character string specifying the column containing
#'   the values to collapse within each group. Values are separated by commas.
#'
#' @return Prints a message to the console. Does not return an object.
#'
#' @details
#' When `group_by` and `paste_col` are supplied, the function groups the data
#' frame by `group_by`, collapses the corresponding `paste_col` values into
#' comma-separated strings, and prints each group on a separate line.
#'
#' When `group_by` is `NULL`, the entire data frame is printed as a message
#' using its standard printed representation.
#'
#' @examples
#' # Collapse tree IDs by plot
#' collapse_df_message(
#'   duplication_tree_id,
#'   group_by = "plot_id",
#'   paste_col = "tree_id"
#' )
#'
#' # Print the entire data frame as a message
#' collapse_df_message(duplication_tree_id)
#'
#' @export
collapse_df_message <- function(x, group_by = NULL, paste_col = NULL) {
  
  # Check input is a data frame
  if(!is.data.frame(x)) stop("x must be a data frame")
  
  # Group and collapse values from the specified columns
  if(!is.null(group_by)) {
    
    # Check that paste_col has been supplied
    if(is.null(paste_col)) stop("Specify paste_col when using group_by")
    
    # Collapse values within each group and format as a message
    message_text <- x |>
      dplyr::group_by(.data[[group_by]]) |>
      dplyr::summarise(
        value = paste(.data[[paste_col]], collapse = ", "),
        .groups = "drop"
      ) |>
      dplyr::transmute(
        message = paste0(.data[[group_by]], ": ", value)
      ) |>
      dplyr::pull(message) |>
      paste(collapse = "\n")
    
  } else {
    
    # Convert the entire data frame to its printed representation
    message_text <- paste(
      capture.output(print(x)),
      collapse = "\n"
    )
    
  }
  
  # Print the resulting message
  message(message_text)
}