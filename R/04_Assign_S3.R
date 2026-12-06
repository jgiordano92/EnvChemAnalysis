#' Converts the cleaned dataset into an S3 object.
#'
#' @param data The output of 03_standardize_crop_and_geography
#'
#' @return An S3 object of the residue data
#' 
#' @examples
#' # To show how class is changing when passed through function
#' 
#' x <- data.frame(Value = c(1, 2))
#' class(x)
#'
#' # Add S3 class and compare to original
#' x_2 <- Cleaned_standardized_data_as_s3(x)
#' class(x_2)
#' 
#' @export

Cleaned_standardized_data_as_s3 <- function(data) {
  required <- c("Crop.Standard", "Normalized.Residue", "Method", "TSite.Continent", "Form..Type", "Appl..Rate", "Rpt.Conc.SE", "Seasonal.Appl.Rate", "DAT..d")
  missing_cols <- setdiff(required, names(data))
  
  if (length(missing_cols) > 0) {
    stop(
      "Missing columns: ",
      paste(missing_cols, collapse = ", "),
      ". Run Clean_Chemical_Data and standardize_names() first."
    )
  }
  
  class(data) <- c("chemical_residue_data", class(data))
  
  return(data)
}