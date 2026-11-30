#' Calculates summary statistics from cleaned normalized residue
#' Grouped by Crop.Standard and Analyte.
#' Exports to a CSV file.
#'
#' @param object A chemical_residue_data object.
#' @param file Name or path of the CSV file to export.
#' @param ... Additional arguments.
#'
#' @return A dataframe containing summary statistics.
#'
#' @export
#' @exportS3Method base::summary chemical_residue_data

summary_normalized_s3_data <- function(
    object,
    file = "S3_Normalized_Residue_Summary.csv",
    ...
) {

  summary_data <- object %>%
    dplyr::group_by(Crop.Standard, Analyte) %>%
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
    "Summary statistics saved to: ",
    file
  )

  return(summary_data)
  }