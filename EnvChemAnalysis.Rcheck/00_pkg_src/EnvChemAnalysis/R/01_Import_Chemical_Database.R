#' Imports a CSV file containing environmental chemical information
#' 
#' @param file - A path to the input CSV file
#' 
#' @return - A dataframe containing the imported chemical data
#' 
#' @examples
#' # Example imports a built in R dataset
#' 
#' write.csv(iris, "example.csv")
#' imported_data <- import_chemical_data("example.csv")
#' head(imported_data)
#' 
#' @export

import_chemical_data <- function(file) {
  
  chemical_data <- read.csv(file, stringsAsFactors = FALSE)
  
  return(chemical_data)
  
}