#' Give several graphs for each crop from the cleaned, standardized, S3 dataframe
#'
#' @param data Output of 04_Assign_S3
#' @param output_dir Optional directory where visualizations are saved.
#' @param min_n Minimum observations required for a crop to be plotted.
#' @param chemical_name Optional if pdfs are created. The name of the chemical being assessed for file name
#' 
#' @return Various graphs. When sample size criteria are met, each crop will have:
#' -Single application rate vs residue scatter plot (not normalized residue)
#' -Seasonal application rate vs residue scatter plot (not normalized residue)
#' -Harvest interval vs residue scatter plot (normalized residue)
#' -Method of application vs residue box plot (normalized residue)
#' -Geography vs residue box plot (normalized residue)
#' -Formulation type vs residue box plot (normalized residue)
#' 
#' @import ggplot2
#' @import patchwork
#'
#'@examples
#' # Example shows visualization of scatter plot with application rate and residue 
#' 
#' example_df <- data.frame(
#'   Appl..Rate = c(0.5, 1.0, 1.5, 2.0),
#'   Rpt.Conc.SE = c(0.12, 0.28, 0.45, 0.61)
#' )
#'
#' ggplot2::ggplot(
#'   example_df,
#'   ggplot2::aes(
#'     x = Appl..Rate,
#'     y = Rpt.Conc.SE
#'   )
#' ) +
#'   ggplot2::geom_point(size = 3) +
#'   ggplot2::labs(
#'     x = "Application Rate (kg ae/ha)",
#'     y = "Residue (mg/kg)",
#'     title = "Example Application Rate vs Residue"
#'   ) +
#'   ggplot2::theme_bw()
#'
#' @export

generate_visualizations <- function(
    data,
    chemical_name = "Your_Chemical",
    output_dir = NULL,
    min_n = 5
) {

  # Sort by crop
  crops <- sort(unique(data$Crop.Standard))
  
  plot_list <- list()
  
  # Create directory, if user chooses
  if (!is.null(output_dir)) {
    if (!dir.exists(output_dir)) {
      dir.create(output_dir, recursive = TRUE)
    }
  }
  
  # Filter on crop
  for (crop in crops) {
    
    # Replace space with underscore for better file names
    crop_filename <- gsub(" ", "_", crop)
    
    crop_data <- data %>%
      dplyr::filter(Crop.Standard == crop)
    
    # Ensure we only use datasets with at least n datapoints (n defauls to 5 unless user changes min_n)
    if (nrow(crop_data) < min_n) {
      next
    }
    
    df <- crop_data
    
    title_text <- paste0(
      crop,
      " (n = ",
      nrow(df),
      ")"
    )
    
    # Define number of categories for method, continent, and form type (to be used later to ensure at least two populations are being compared in the box plots)
    n_method <- dplyr::n_distinct(df$Method)
    n_continent <- dplyr::n_distinct(df$TSite.Continent)
    n_form <- dplyr::n_distinct(df$Form..Type)
    
    # Make scatterplot for single app rate vs residue
    p1 <- ggplot(
      df,
      aes(
        x = Appl..Rate,
        y = Rpt.Conc.SE
      )
    ) +
      geom_point(alpha = 0.6) +
      scale_x_continuous(limits = c(0, NA)) +
      scale_y_continuous(limits = c(0, NA)) +
      labs(
        title = "Single Application Rate vs Residue",
        x = "Application Rate (kg ai/ha)",
        y = "Residue, Parent Equivalent (mg/kg)"
      ) +
      theme_bw()
    
    # Make scatterplot for seasonal app rate vs residue
    p2 <- ggplot(
      df,
      aes(
        x = Seasonal.Appl..Rate,
        y = Rpt.Conc.SE
      )
    ) +
      geom_point(alpha = 0.6) +
      scale_x_continuous(limits = c(0, NA)) +
      scale_y_continuous(limits = c(0, NA)) +
      labs(
        title = "Seasonal Application Rate vs Residue",
        x = "Seasonal Application Rate (kg ai/ha)",
        y = "Residue (Parent Equivalent) (mg/kg)"
      ) +
      theme_bw()
    
    # Make scatterplot for harvest interval vs norm. residue
    p3 <- ggplot(
      df,
      aes(
        x = DAT..d,
        y = Normalized.Residue
      )
    ) +
      geom_point(alpha = 0.6) +
      scale_x_continuous(limits = c(0, NA)) +
      scale_y_continuous(limits = c(0, NA)) +
      labs(
        title = "Harvest Interval (DAT) vs Normalized Residue",
        x = "DAT",
        y = "Residue Normalized to 2.0 kg ai/ha, Parent Equivalent (mg/kg)"
      ) +
      theme_bw()
    
    # Ensure at least two boxes of boxplot have datapoints, make boxplot for method of app vs residue
    if (n_method >= 2) {
      p4 <- ggplot(
        df,
        aes(
          x = Method,
          y = Normalized.Residue
        )
      ) +
        geom_boxplot(outlier.alpha = 0.6) +
        labs(
          title = "Method of Application (Foliar or Soil) vs Normalized Residue",
          x = "Application Method",
          y = "Residue Normalized to 2.0 kg ai/ha, Parent Equivalent (mg/kg)"
        ) +
        theme_bw()
    } else {
      p4 <- ggplot() + theme_void()
    }
    
    # Ensure at least two boxes of boxplot have datapoints, make boxplot for geography vs residue
    if (n_continent >= 2) {
      p5 <- ggplot(
        df,
        aes(
          x = TSite.Continent,
          y = Normalized.Residue
        )
      ) +
        geom_boxplot(outlier.alpha = 0.6) +
        labs(
          title = "Continent of Data Generation vs Normalized Residue",
          x = "Continent",
          y = "Residue Normalized to 2.0 kg ai/ha, Parent Equivalent (mg/kg)"
        ) +
        theme_bw()
    } else {
      p5 <- ggplot() + theme_void()
    }
    
    # Ensure at least two boxes of boxplot have datapoints, make boxplot for form type vs residue
    if (n_form >= 2) {
      p6 <- ggplot(
        df,
        aes(
          x = Form..Type,
          y = Normalized.Residue
        )
      ) +
        geom_boxplot(outlier.alpha = 0.6) +
        labs(
          title = "Formulation Type vs Normalized Residue",
          x = "Formulation Type",
          y = "Residue Normalized to 2.0 kg ai/ha, Parent Equivalent (mg/kg)"
        ) +
        theme_bw()
    } else {
      p6 <- ggplot() + theme_void()
    }
    
    # Desired 3 x 2 graph layout on each page
    combined_plot <-
      (p1 + p2) /
      (p3 + p4) /
      (p5 + p6) +
      patchwork::plot_annotation(
        title = title_text
      )
    
    plot_list[[crop]] <- combined_plot
    
    # Write out to pdf, if chosen by user
    if (!is.null(output_dir)) {
      pdf_file <- file.path(
        output_dir,
        paste0(crop_filename, ".pdf")
      )
    
    grDevices::pdf(
      pdf_file,
      width = 14,
      height = 10
    )
    
    print(combined_plot)
    
    grDevices::dev.off()
    
  }

}      
  
  # Print to screen (default)
  if (!is.null(output_dir)) {
    message("Reports saved as: ", output_dir)
  
  }
  
  return(plot_list)
}