# HEADER ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#
# Script Name:        ~/spectRum/R/harmonize_datatypes.R
#
# Script Description:
#  
# Organisation:       Spectrum Ecology
# Author:             Christopher Shaw
# Position:           Senior Data Scientist
# Email:              chris.shaw@spectrumecology.com.au
#
# Date:               2026-12-10
#
# Copyright           Copyright 2026 - Spectrum Ecology
#
#
# TODO:               
#
#
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


#' Harmonize the data types (or classes) of two dataframes
#'
#' Takes two dataframes and returns a list with two dataframes that have the same data types.
#'
#' @param df1 A data frame 
#' @param df2 A second data frame
#'
#' @return A list containing df1 and df2 with the each field 
#' 
#' @export

harmonize_datatypes <- function(df1, df2) {
  # Get common column names
  common_cols <- intersect(names(df1), names(df2))
  
  # Create a copy of df2 to modify
  df1_harmonized <- df1
  df2_harmonized <- df2
  
  # Check each common column for data type differences
  for (col in common_cols) {
    type1 <- class(df1[[col]])[1]  # Get primary class
    type2 <- class(df2[[col]])[1]  # Get primary class
    
    #check to see if the column contains all nas
    type1_nas <- all(is.na(df1[[col]]))
    type2_nas <- all(is.na(df2[[col]]))
    
    # If types don't match, convert df2's column to match df1's type
    if (type1 != type2 && !type1_nas) {
      message(sprintf("Converting column '%s' from %s to %s", col, type2, type1))
      
      # Apply the appropriate conversion based on df1's data type
      if (type1 == "character") {
        df2_harmonized[[col]] <- as.character(df2[[col]])
      } else if (type1 == "numeric" || type1 == "double") {
        df2_harmonized[[col]] <- as.numeric(df2[[col]])
      } else if (type1 == "integer") {
        df2_harmonized[[col]] <- as.integer(df2[[col]])
      } else if (type1 == "logical") {
        df2_harmonized[[col]] <- as.logical(df2[[col]])
      } else if (type1 == "factor") {
        df2_harmonized[[col]] <- factor(df2[[col]], levels = levels(df1[[col]]))
      } else if (type1 == "Date") {
        df2_harmonized[[col]] <- as.Date(df2[[col]])
      } else {
        warning(sprintf("Conversion for type '%s' not implemented. Column '%s' not converted.", type1, col))
      }
    } else if (type1 != type2 && (type1_nas & !type2_nas)) {
      
      #apply the class to df1 otherwise it will turn df2 to logical and delete the data
      
      if (type2 == "character") {
        df1_harmonized[[col]] <- as.character(df1[[col]])
      } else if (type2 == "numeric" || type2 == "double") {
        df1_harmonized[[col]] <- as.numeric(df1[[col]])
      } else if (type2 == "integer") {
        df1_harmonized[[col]] <- as.integer(df1[[col]])
      } else if (type2 == "logical") {
        df1_harmonized[[col]] <- as.logical(df1[[col]])
      } else if (type2 == "factor") {
        df1_harmonized[[col]] <- factor(df1[[col]], levels = levels(df2[[col]]))
      } else if (type2 == "Date") {
        df1_harmonized[[col]] <- as.Date(df1[[col]])
      } else {
        warning(sprintf("Conversion for type '%s' not implemented. Column '%s' not converted.", type2, col))
      }
      
    } 
  }
  
  list(
    df1 = df1_harmonized,
    df2 = df2_harmonized
  )
}