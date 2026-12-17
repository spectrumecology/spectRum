
#' Load PDS Data Files
#'
#' Loads data from CSV, Excel or ESRI Shapefile formats.
#' Supports CSV (.csv), Excel (.xlsx) and shapefile (.shp) files.
#'
#' Excel files are read using readxl, with column names separated
#' by whitespace where applicable.
#'
#' Shapefiles are loaded as sf objects using sf::st_read().
#'
#' @param data_path Character. Path to the file to load.
#' @param sheet Character or numeric. Excel worksheet name or position.
#'   Defaults to 1. Ignored for CSV and shapefile inputs.
#'
#' @return A data frame, tibble or sf object, depending on the file type.
#'
#' @seealso [readxl::read_excel()], [sf::st_read()]
#'
#' @importFrom tools file_ext
#' @importFrom dplyr mutate across
#'
#' @export

load_file <- function(data_path, sheet = 1) {
  
  # Check file exists
  if (!file.exists(data_path)) {
    stop("File does not exist: ", data_path)
  }
  
  # Get file extension
  file_extension <- tolower(tools::file_ext(data_path))
  
  message("Loading file: ", data_path)
  
  # Load data based on file type
  data <- switch(
    file_extension,
    
    csv = {
      utils::read.csv(data_path)
    },
    
    xlsx = {
      if (!requireNamespace("readxl", quietly = TRUE)) {
        stop("Package 'readxl' is required to read Excel files. Please install it.")
      }
      
      readxl::read_excel(
        path = data_path,
        sheet = sheet,
        .name_repair = "unique"
      ) |>
        #remove embedded line breaks
        #trim white space as well
        dplyr::mutate(
          dplyr::across(
            where(is.character),
            ~ gsub("[\r\n]+", " ", .x) |> trimws()
          )
        )
    },
    
    shp = {
      if (!requireNamespace("sf", quietly = TRUE)) {
        stop("Package 'sf' is required to read shapefiles. Please install it.")
      }
      
      sf::st_read(
        dsn = data_path,
        quiet = TRUE
      )
    },
    
    {
      stop("Unsupported file type: ", file_extension)
    }
  )
  
  return(data)
  
}
