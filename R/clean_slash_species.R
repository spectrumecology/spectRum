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
#'   species = c(
#'     "Eucalyptus camaldulensis",
#'     "Eucalyptus camaldulensis/victrix",
#'     "Melaleuca argentea",
#'     "Acacia/Grevillea"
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
  
  # Capture column name
  col <- rlang::enquo(col)
  
  species_vec <- dplyr::pull(df, !!col)
  
  # Step 1: Detect names with slashes
  slash_df <- df |>
    dplyr::filter(
      stringr::str_detect(!!col, "/"),
      !stringr::str_detect(!!col, "\\d+/\\d+")
    ) |>
    dplyr::mutate(
      genus = stringr::word(!!col, 1),
      species_part = stringr::str_remove(
        !!col,
        paste0("^", genus, " ")
      ),
      first_species = stringr::word(species_part, 1, sep = "/"),
      second_species = stringr::word(species_part, 2, sep = "/"),
      first_full = base::paste(
        base::trimws(genus),
        base::trimws(first_species)
      ),
      second_full = base::paste(
        base::trimws(genus),
        base::trimws(second_species)
      )
    )
  
  # Step 2: Find names to remove
  names_to_remove <- slash_df |>
    dplyr::filter(
      first_full %in% species_vec |
        second_full %in% species_vec
    ) |>
    dplyr::pull(!!col)
  
  # Step 3: Return cleaned data
  df |>
    dplyr::filter(
      !(!!col %in% names_to_remove)
    )
  
}
