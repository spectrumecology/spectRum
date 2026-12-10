#' Parse Mixed Date Formats
#'
#' Converts dates supplied in mixed formats into a consistent character
#' date format. Each value is parsed independently, allowing different
#' date formats within the same vector.
#'
#' Supports Excel numeric dates, numeric strings representing Excel dates,
#' and delimited dates using hyphens or forward slashes.
#'
#' Dates with a four-digit first component are interpreted as YYYY-MM-DD
#' or YYYY/MM/DD. Other delimited dates are interpreted as DD-MM-YYYY
#' or DD/MM/YYYY.
#'
#' Excel dates use the standard Excel origin of 1899-12-30.
#'
#' @param date_column A vector containing dates in mixed formats.
#'   Supports character, numeric, Date and factor vectors.
#' @param output_format Character. Output date format, using the
#'   conventions of [base::format.Date()]. Defaults to "%Y-%m-%d".
#'
#' @return A character vector of dates in the specified output format.
#'   Missing, blank or unrecognised dates are returned as NA.
#'
#' @seealso [base::as.Date()], [base::format.Date()]
#'
#' @examples
#' df <- data.frame(
#'   id = 1:5,
#'   raw_date = c(
#'     "2023-12-31",
#'     "31-12-2023",
#'     45123,
#'     "2023/01/15",
#'     "15/01/2023"
#'   )
#' )
#'
#' df$parsed_date <- parse_mixed_dates(
#'   df$raw_date,
#'   output_format = "%d/%m/%Y"
#' )
#' 
#' @export

parse_mixed_dates <- function(date_column, output_format = "%Y-%m-%d") {
  
  parsed_dates <- sapply(date_column, function(x) {
    
    x <- trimws(as.character(x))
    
    if (is.na(x) || x == "") return(NA_character_)
    
    # Numeric string treated as Excel date
    if (!is.na(suppressWarnings(as.numeric(x)))) {
      return(as.character(
        as.Date(as.numeric(x), origin = "1899-12-30")
      ))
    }
    
    # Delimited dates
    if (grepl("[-/]", x)) {
      
      delim <- if (grepl("-", x)) "-" else "/"
      parts <- unlist(strsplit(x, delim, fixed = TRUE))
      
      if (nchar(parts[1]) == 4) {
        fmt <- paste0("%Y", delim, "%m", delim, "%d")
      } else {
        fmt <- paste0("%d", delim, "%m", delim, "%Y")
      }
      
      parsed <- suppressWarnings(as.Date(x, format = fmt))
      
      return(as.character(parsed))
    }
    
    return(NA_character_)
    
  })
  
  # Return character dates in requested format
  formatted <- format(
    as.Date(parsed_dates, origin = "1970-01-01"),
    format = output_format
  )
  
  return(formatted)
  
}