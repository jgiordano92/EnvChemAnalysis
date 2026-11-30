#' Converts the cleaned dataset into an S3 object.
#'
#' @param data A clenaed chemical dataset
#'
#' @return An S3 object of the residue data for summary preparation
#'
#' @export

Cleaned_standardized_data_as_s3 <- function(data) {
  
  if (!is.data.frame(data)) {
    stop("Input must be a dataframe or tibble.")
  }
  
  # Required analytical columns
  required_columns <- c(
    "TSite.Continent",
    "Form..Type",
    "Analyte",
    "Trial.Trt.ID",
    "Crop.Standard",
    "Method",
    "Appl..Rate",
    "Appl..Rate.UOM",
    "No..of.Trt.s.",
    "Seasonal.Appl..Rate",
    "Rpt.Conc.SE",
    "Rpt.Conc.SE.Original",
    "Censored",
    "DAT..d",
    "Normalized.Residue"
  )
  
  # Check required columns
  missing_columns <- setdiff(
    required_columns,
    names(data)
  )
  
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
  
  # Validate numeric columns
  numeric_columns <- c(
    "Appl..Rate",
    "No..of.Trt.s.",
    "Seasonal.Appl..Rate",
    "Rpt.Conc.SE",
    "DAT..d",
    "Normalized.Residue"
  )
  
  for (col in numeric_columns) {
    if (!is.numeric(data[[col]])) {
      stop(col, " must be numeric.")
    }
  }
  
  # Validate logical column
  if (!is.logical(data$Censored)) {
    stop("Censored must be logical.")
  }
  
  # Assign S3 class
  class(data) <- unique(c(
    "chemical_residue_data",
    class(data)
  ))
  
  data
}