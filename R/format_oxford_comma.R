#' Format a Vector Using Oxford Comma Style
#'
#' Combines a character vector into a single character string using
#' comma separation and an Oxford comma before the final element.
#'
#' The final separator can be customised using the `joiner` argument.
#'
#' Behaviour:
#' - Empty vector: returns an empty string.
#' - One element: returns the element unchanged.
#' - Two elements: joins using the specified joiner.
#' - Three or more elements: uses comma separation with an Oxford comma.
#'
#' @param vec A character vector of values to combine.
#' @param joiner Character string used to join the final two elements.
#'   Defaults to "and". Can also be set to "or" or another suitable word.
#'
#' @return A single character string formatted using Oxford comma style.
#'
#' @examples
#' format_oxford_comma(c("Apples", "Oranges", "Pears"))
#' # Returns: "Apples, Oranges, and Pears"
#'
#' format_oxford_comma(c("Apples", "Oranges"))
#' # Returns: "Apples and Oranges"
#'
#' format_oxford_comma(c("Apples", "Oranges", "Pears"), joiner = "or")
#' # Returns: "Apples, Oranges, or Pears"
#'
#' @export

format_oxford_comma <- function(vec, joiner = "and") {
  
  n <- base::length(vec)
  
  if (n == 0) {
    
    return("")
    
  } else if (n == 1) {
    
    return(vec)
    
  } else if (n == 2) {
    
    return(
      base::paste(vec, collapse = base::paste0(" ", joiner, " "))
    )
    
  } else {
    
    return(
      base::paste(
        base::paste(vec[-n], collapse = ", "),
        base::paste0(", ", joiner, " "),
        vec[n],
        sep = ""
      )
    )
    
  }
  
}
