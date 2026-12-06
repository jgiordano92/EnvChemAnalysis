#' Converts the cleaned dataset into an S3 object.
#'
#' @param data The output of 03_standardize_crop_and_geography
#'
#' @return An S3 object of the residue data
#' 
#' @examples
#' @examples
#' # To show how class changes when passed through function
#' x <- data.frame(
#'   Crop.Standard = c("Wheat", "Corn"),
#'   Normalized.Residue = c(1, 2),
#'   Method = c("Foliar", "Soil"),
#'   TSite.Continent = c("Europe", "Asia"),
#'   Form..Type = c("EC", "SE"),
#'   Appl..Rate = c(1, 2),
#'   Rpt.Conc.SE = c(1, 2),
#'   Seasonal.Appl..Rate = c(1, 2),
#'   DAT..d = c(30, 45)
#' )
#' class(x)
#'
#' # Add S3 class and compare to original
#' x_2 <- cleaned_standardized_data_as_s3(x)
#' class(x_2)
#' 
#' @export

cleaned_standardized_data_as_s3 <- function(data) {
  # Ensure correct columns needed for downstream summary and visualization functions
  required <- c("Crop.Standard", "Normalized.Residue", "Method", "TSite.Continent", "Form..Type", "Appl..Rate", "Rpt.Conc.SE", "Seasonal.Appl..Rate", "DAT..d")
  missing_cols <- setdiff(required, names(data))
  
  # Error catching if the columns are not correct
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