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
  x <- dplyr::pull(df, !!col)
  
  is_slash <- !is.na(x) &
    stringr::str_detect(x, "/") &
    !stringr::str_detect(x, "\\d+/\\d+")      # ignore dates
  
  slash_names <- unique(x[is_slash])
  
  # Expand a slash name into its full component names
  expand <- function(nm) {
    nm <- stringr::str_squish(nm)
    
    # Genus-level slash, e.g. "Acacia/Grevillea"
    if (!stringr::str_detect(nm, "\\s")) {
      return(stringr::str_trim(stringr::str_split(nm, "/")[[1]]))
    }
    
    genus <- stringr::word(nm, 1)
    rest  <- stringr::str_remove(nm, "^\\S+\\s+")
    parts <- stringr::str_trim(stringr::str_split(rest, "/")[[1]])
    parts <- stringr::str_remove(parts, paste0("^", genus, "\\s+"))  # "Genus a/Genus b"
    parts <- parts[parts != ""]
    paste(genus, parts)
  }
  
  expanded <- lapply(slash_names, expand)
  
  # Rule 1: a component already exists as its own name
  has_standalone <- vapply(expanded, function(f) any(f %in% x), logical(1))
  
  # Rule 2: same set of species in a different order -> keep first only
  key <- vapply(expanded, function(f) paste(sort(f), collapse = "|"), character(1))
  is_reordered_dup <- duplicated(key)
  
  names_to_remove <- slash_names[has_standalone | is_reordered_dup]
  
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
