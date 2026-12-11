#' Extract Numbers from a Character String
#'
#' Extracts all sequences of consecutive digits from a character string
#' using regular expressions and converts the extracted values to numeric.
#'
#' Numbers are extracted in the order they appear in the input string.
#' Only digits are extracted; decimal points, negative signs and other
#' characters are not retained.
#'
#' @param input_string A character string from which to extract numbers.
#'
#' @return A numeric vector containing all extracted numbers in the
#'   order they appear. Returns NULL if no numbers are found.
#'
#' @examples
#' extract_numbers("Site 123, Quadrat 4")
#' # Returns: c(123, 4)
#'
#' extract_numbers("Page 25 - Sample 102")
#' # Returns: c(25, 102)
#'
#' extract_numbers("No numbers here")
#' # Returns: NULL
#'
#' @export

extract_numbers <- function(input_string) {
  
  # Find all sequences of digits
  matches <- base::gregexpr("\\d+", input_string)
  numbers <- base::regmatches(input_string, matches)
  
  # Convert extracted numbers to numeric
  if (base::length(numbers[[1]]) > 0) {
    
    return(base::as.numeric(numbers[[1]]))
    
  } else {
    
    return(NULL)
    
  }
  
}
