#' Clean Slash-Separated Species Names
#'
#' Identifies and removes slash-separated species names where at least
#' one of the individual species names is already present in the data.
#'
#' For example, a record of "Eucalyptus camaldulensis/victrix" will be
#' removed if either "Eucalyptus camaldulensis" or
#' "Eucalyptus victrix" already exists in the data.
#'
#' Records containing numeric ratios (e.g. "1/2") are excluded from
#' the slash-separated species checks.
#'
#' The function retains all other records and returns the cleaned data
#' frame.
#'
#' @param df A data frame containing species names.
#' @param col Unquoted name of the column containing species names.
#'
#' @return A data frame with redundant slash-separated species records
#'   removed.
#'
#' @examples
#' df <- data.frame(
#'     species = c(
#'  "Eucalyptus camaldulensis",
#'  "Eucalyptus camaldulensis/victrix",
#'  "Eucalyptus camaldulensis/Eucalyptus victrix",
#'  "Eucalyptus rudis/victrix",
#'  "Eucalyptus rudis/marginata",
#'  "Eucalyptus victrix/rudis",
#'  "Eucalyptus marginata",
#'  "Melaleuca argentea",
#'  "Acacia/Grevillea"
#'   )
#' )
#'
#' clean_slash_species(df, species)
#'
#' @importFrom dplyr pull filter mutate
#' @importFrom stringr str_detect word str_remove
#' @importFrom rlang enquo
#'
#' @export

clean_slash_species <- function(df, col) {
  col <- rlang::enquo(col)
  names_all <- dplyr::pull(df, !!col)
  
  is_slash <- !is.na(names_all) &
    stringr::str_detect(names_all, "/") &
    !stringr::str_detect(names_all, "\\d+/\\d+")
  
  slash_names <- unique(names_all[is_slash])
  
  has_match <- function(x) {
    genus <- stringr::word(x, 1)
    rest  <- stringr::str_trim(stringr::str_remove(x, "^\\S+\\s+"))
    parts <- stringr::str_trim(stringr::str_split(rest, "/")[[1]])
    # drop a repeated genus, e.g. "Genus a/Genus b"
    parts <- stringr::str_remove(parts, paste0("^", genus, "\\s+"))
    parts <- parts[parts != ""]
    any(paste(genus, parts) %in% names_all)
  }
  
  names_to_remove <- slash_names[vapply(slash_names, has_match, logical(1))]
  
  df |>
    dplyr::filter(is.na(!!col) | !(!!col %in% names_to_remove))
}


df <- data.frame(
  species = c(
    "Eucalyptus camaldulensis",
    "Eucalyptus camaldulensis/victrix",
    "Eucalyptus camaldulensis/Eucalyptus victrix",
    "Eucalyptus rudis/victrix",
    "Eucalyptus rudis/marginata",
    "Eucalyptus victrix/rudis",
    "Eucalyptus marginata",
    "Melaleuca argentea",
    "Acacia/Grevillea"
  )
)

clean_slash_species(df, species)
