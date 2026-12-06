#' Calculates summary statistics for each crop from cleaned normalized residue as S3. Exports to a CSV file.
#'
#' @param object The output of 04_Assign_S3
#' @param file CSV file to export.
#'
#' @return A dataframe containing summary statistics (i.e., n, min, 25th percentile, 50th percentile, 75th percentile, max, and SD) for each crop based on a normalized application rate of 2.0 kg ai/ha.
#'
#' @examples
#' # To show summary statistics on a small dataset
#' 
#' example_data <- data.frame(
#'   Crop.Standard = c("Wheat Grain", "Wheat Grain",
#'                    "Maize Grain", "Maize Grain"),
#'   Normalized.Residue = c(0.12, 0.18, 0.25, 0.30)
#' )
#'
#' summary_normalized_s3_data(
#'   example_data,
#'   file = tempfile(fileext = ".csv")
#' )
#' 
#' @export

summary.s3_data <- function(object, file = NULL, ...) {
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
  return(stats_by_crop)
}
