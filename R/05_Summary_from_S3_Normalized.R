#' Calculates summary statistics for each crop from cleaned standardized data as S3. Gives option to export to csv.
#'
#' @param object The output of 04_Assign_S3
#' @param file Optional CSV file to export
#'
#' @return A dataframe containing summary statistics (i.e., n, min, 25th percentile, 50th percentile, 75th percentile, max, and SD) for each crop based on a normalized application rate of 2.0 kg ai/ha.
#'
#' @examples
#' @examples
#' # To show summary statistics on a small dataset
#'
#' example_data <- data.frame(
#'   Crop.Standard = c("Wheat Grain", "Wheat Grain",
#'                     "Maize Grain", "Maize Grain"),
#'   Normalized.Residue = c(0.12, 0.18, 0.25, 0.30)
#' )
#'
#' example_s3 <- as_chemical_residue_data(example_data)
#'
#' summary(example_s3)
#' 
#' @export

summary.s3_data <- function(object, file = NULL, ...) {
  # Uses s3 data to filter relevant data
  stats_by_crop <- data.frame(Crop.Standard = object$Crop.Standard,
      Residue = object$Normalized.Residue) %>%
    dplyr::group_by(Crop.Standard) %>%
    dplyr::summarise(
      N = sum(!is.na(Residue)),
      Min = min(Residue, na.rm = TRUE),
      P25 = stats::quantile(Residue, 0.25, na.rm = TRUE),
      Median = stats::median(Residue, na.rm = TRUE),
      P75 = stats::quantile(Residue, 0.75, na.rm = TRUE),
      Max = max(Residue, na.rm = TRUE),
      SD = stats::sd(Residue, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(dplyr::across(Min:SD, ~ round(.x, 4)))
  
  # Write a file only when the user asks for one
  if (!is.null(file)) {
    utils::write.csv(stats_by_crop, file, row.names = FALSE)
    message("Saved to: ", file)
  }
  
  # If file = NULL, prints to screen
  return(stats_by_crop)
}
