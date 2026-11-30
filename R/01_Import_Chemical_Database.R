#' Import Environmental Chemical Data
#' Imports a CSV file containing environmental chemical information
#' @param file - A path to the input CSV file
#' @return - A dataframe containing the imported chemical data
#' @example see chemical_database.csv under "Data" 
#' @export

import_chemical_data <- function(file) {
  
  chemical_data <- read.csv(file, stringsAsFactors = FALSE)
  
  return(chemical_data)
  
}