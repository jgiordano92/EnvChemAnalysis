#' Calculates summary statistics for each crop from cleaned normalized residue as S3. Exports to a CSV file.
#'
#' @param data The output of 04_Assign_S3
#' @param file Name or path of the CSV file to export.
#'
#' @return A dataframe containing summary statistics (n, min, 25th percentile, 50th percentile, 75th percentile, max, and SD) for each crop based on a normalized application rate of 2.0 kg ai/ha.
#'
#' @examples
#' # To show summary statistics on a small dataset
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

summary_normalized_s3_data <- function(
    object,
    file = "Residue_Summary_by_Crop_Normalized_App_Rate.csv",
    ...
) {

  summary_data <- object %>%
    dplyr::group_by(Crop.Standard) %>%
    dplyr::summarise(
      
      N = sum(!is.na(Normalized.Residue)),
      
      Min = round(
        min(Normalized.Residue, na.rm = TRUE),
        4
      ),
      
      P25 = round(
        stats::quantile(
          Normalized.Residue,
          probs = 0.25,
          na.rm = TRUE
        ),
        4
      ),
      
      Median = round(
        stats::median(
          Normalized.Residue,
          na.rm = TRUE
        ),
        4
      ),
      
      P75 = round(
        stats::quantile(
          Normalized.Residue,
          probs = 0.75,
          na.rm = TRUE
        ),
        4
      ),
      
      Max = round(
        max(Normalized.Residue, na.rm = TRUE),
        4
      ),
      
      SD = round(
        stats::sd(
          Normalized.Residue,
          na.rm = TRUE
        ),
        4
      ),
      
      .groups = "drop"
    )
  
  utils::write.csv(
    summary_data,
    file = file,
    row.names = FALSE
  )
  
  message(
    "Saved to: ",
    file
  )

  return(summary_data)
  }