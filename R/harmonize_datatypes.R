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
  
  convert_to_type <- function(x, type, template = NULL) {
    switch(type,
           character = as.character(x),
           numeric   = as.numeric(x),
           double    = as.numeric(x),
           integer   = as.integer(x),
           logical   = as.logical(x),
           factor    = factor(x, levels = if (!is.null(template)) levels(template) else NULL),
           Date      = as.Date(x),
           {
             warning(sprintf("Conversion for type '%s' not implemented.", type))
             x
           }
    )
  }
  
  # Get common column names
  common_cols <- intersect(names(df1), names(df2))
  
  # Create a copy of df2 to modify
  df1_harmonized <- df1
  df2_harmonized <- df2
  
  # Check each common column for data type differences
  for (col in common_cols) {
    type1 <- class(df1[[col]])[1]  # Get primary class
    type2 <- class(df2[[col]])[1]  # Get primary class
    if (type1 == type2) next
    
    #check to see if the column contains all nas
    type1_nas <- all(is.na(df1[[col]]))
    type2_nas <- all(is.na(df2[[col]]))
    
    # If types don't match, convert df2's column to match df1's type
    if (!type1_nas || (type1_nas & type2_nas)) {
      # df1 has real data: make df2 match df1
      message(sprintf("Converting df2 column '%s' from %s to %s", col, type2, type1))
      df2_harmonized[[col]] <- convert_to_type(df2[[col]], type1, df1[[col]])
    } else if (!type2_nas) {
      # df1 is all NA, df2 has data: make df1 match df2
      message(sprintf("Converting df1 column '%s' from %s to %s", col, type1, type2))
      df1_harmonized[[col]] <- convert_to_type(df1[[col]], type2, df2[[col]])
    }
    # if both are all NA, the type doesn't matter, so leave as is
  } 
  
  
  list(
    df1 = df1_harmonized,
    df2 = df2_harmonized
  )
}