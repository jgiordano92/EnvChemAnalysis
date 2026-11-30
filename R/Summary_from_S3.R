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
  
  format_stat <- function(value, censored) {
    
    if (censored) {
      paste0(round(value, 4), "*")
    } else {
      as.character(round(value, 4))
    }
  }
  
  summary_data <- object %>%
    dplyr::group_by(Crop.Standard, Analyte) %>%
    dplyr::group_modify(~ {
      
      x <- .x$Normalized.Residue
      cens <- .x$Censored
      
      # Remove missing observations
      valid <- !is.na(x) & !is.na(cens)
      
      x <- x[valid]
      cens <- cens[valid]
      
      # Sort observations and censoring indicators
      ord <- order(x)
      
      x_sorted <- x[ord]
      cens_sorted <- cens[ord]
      
      n <- length(x_sorted)
      
      # Identify positions contributing to interpolated statistics
      get_positions <- function(prob) {
        
        h <- (n - 1) * prob + 1
        
        lower <- floor(h)
        upper <- ceiling(h)
        
        unique(c(lower, upper))
      }
      
      # Calculate percentiles
      p25 <- stats::quantile(
        x_sorted,
        probs = 0.25
      )
      
      p75 <- stats::quantile(
        x_sorted,
        probs = 0.75
      )
      
      # Identify censoring status
      p25_censored <- all(
        cens_sorted[get_positions(0.25)]
      )
      
      median_censored <- all(
        cens_sorted[get_positions(0.50)]
      )
      
      p75_censored <- all(
        cens_sorted[get_positions(0.75)]
      )
      
      # Return summary statistics
      tibble::tibble(
        
        N = n,
        
        Min = format_stat(
          min(x_sorted),
          cens_sorted[1]
        ),
        
        P25 = format_stat(
          p25,
          p25_censored
        ),
        
        Median = format_stat(
          stats::median(x_sorted),
          median_censored
        ),
        
        P75 = format_stat(
          p75,
          p75_censored
        ),
        
        Max = format_stat(
          max(x_sorted),
          cens_sorted[n]
        ),
        
        SD = round(
          stats::sd(x_sorted),
          4
        )
      )
      
    }) %>%
    dplyr::ungroup()
  
  # Export summary statistics
  utils::write.csv(
    summary_data,
    file = file,
    row.names = FALSE
  )
  
  message(
    "Summary statistics exported to: ",
    file
  )
  
  # Return summary dataframe
  return(summary_data)
}