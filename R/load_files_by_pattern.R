
#' Load Files Matching a Pattern
#'
#' Searches the current working directory for files matching a specified
#' form and pattern, then loads the matching files based on their extensions.
#'
#' Supports CSV (.csv), RDS (.rds), text (.txt) and Excel (.xlsx) files.
#' Excel files are loaded using readxl.
#'
#' If a single file matches, the loaded data is returned directly.
#' If multiple files match, the loaded data are returned as a named list,
#' with file names used as list elements.
#'
#' @param form Character string used to filter file names by form.
#' @param pattern Character string used to identify matching files.
#' @param path Character string specifying the directory to search.
#'   Defaults to the current working directory.
#'
#' @return A data frame, tibble or other loaded object if one file matches;
#'   a named list of loaded objects if multiple files match; or NULL if
#'   no files match.
#'
#' @examples
#' # Load files containing "flora" and matching "site"
#' # from the current working directory
#' # load_files_by_pattern(form = "flora", pattern = "site")
#'
#' @seealso [base::list.files()], [readxl::read_excel()]
#'
#' @export

load_files_by_pattern <- function(form, pattern, path = ".") {
  
  # Get a list of files in the specified directory
  all_files <- base::list.files(path = path, recursive = TRUE)
  
  # Remove superseded folders
  all_files <- all_files[!grepl("[/\\\\]SS[/\\\\]", all_files)]
  
  # Filter for form
  all_files <- all_files[
    base::grepl(form, all_files)
  ]
  
  # Filter for pattern
  matching_files <- all_files[
    base::grepl(pattern, all_files)
  ]
  
  if (base::length(matching_files) == 0) {
    
    warning("No files matching the pattern were found.")
    return(NULL)
    
  }
  
  # Load individual file
  load_single_file <- function(file) {
    
    file_path <- base::file.path(path, file)
    
    file_extension <- base::tolower(
      tools::file_ext(file)
    )
    
    message("Loading file: ", file)
    
    switch(
      file_extension,
      
      csv = utils::read.csv(file_path),
      
      rds = base::readRDS(file_path),
      
      txt = utils::read.table(
        file_path,
        header = TRUE
      ),
      
      xlsx = {
        
        if (!requireNamespace("readxl", quietly = TRUE)) {
          stop(
            "Package 'readxl' is required to read xlsx files. ",
            "Please install it."
          )
        }
        
        readxl::read_excel(file_path)
        
      },
      
      {
        warning("Unsupported file type for: ", file)
        NULL
      }
      
    )
    
  }
  
  # Load matching files
  loaded_data <- base::lapply(
    matching_files,
    load_single_file
  )
  
  # Return single object if only one file matches
  if (base::length(loaded_data) == 1) {
    
    return(loaded_data[[1]])
    
  }
  
  # Return named list if multiple files match
  base::names(loaded_data) <- matching_files
  
  return(loaded_data)
  
}
