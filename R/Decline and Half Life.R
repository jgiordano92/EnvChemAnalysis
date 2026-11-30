#' Generate decline plots and simple SFO degradation metrics
#'
#' Finds trials with multiple DAT observations and creates
#' decline curves for each analyte. For each curve, calculates:
#'   - SFO k
#'   - SFO DT50
#'   - SFO AIC
#'   - R²
#'
#' @param data Residue dataset, cleaned and standardized
#' @param chemical_name Chemical name for output folder
#' @param output_dir Output directory
#'
#' @import ggplot2
#' @import patchwork
#' @import gridExtra
#' @importFrom dplyr filter group_by summarise n_distinct pull
#'
#' @export

generate_decline_plots <- function(
    data,
    chemical_name = "Your Chemical",
    output_dir = paste0(chemical_name, " Decline Curves")
) {
  
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  crops <- sort(unique(data$Crop.Standard))
  
  for (crop in crops) {
    
    crop_data <- data %>%
      dplyr::filter(
        Crop.Standard == crop
      )
    
    qualifying_trials <- crop_data %>%
      dplyr::group_by(Trial.Trt.ID) %>%
      dplyr::summarise(
        n_DAT = dplyr::n_distinct(
          DAT..d,
          na.rm = TRUE
        ),
        all_censored = all(
          Censored,
          na.rm = FALSE
        ),
        has_early_DAT = any(
          DAT..d <= 5,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      dplyr::filter(
        n_DAT > 1,
        !all_censored,
        has_early_DAT
      ) %>%
      dplyr::pull(Trial.Trt.ID)
    
    if (length(qualifying_trials) == 0) {
      next
    }
    
    plots <- list()
    tables <- list()
    
    for (trial in qualifying_trials) {
      
      trial_data <- crop_data %>%
        dplyr::filter(
          Trial.Trt.ID == trial
        )
      
      analytes <- sort(
        unique(trial_data$Analyte)
      )
      
      analytes <- analytes[
        !is.na(analytes)
      ]
      
      for (analyte in analytes) {
        
        df <- trial_data %>%
          dplyr::filter(
            Analyte == analyte
          )
        
        if (
          dplyr::n_distinct(
            df$DAT..d,
            na.rm = TRUE
          ) < 3
        ) {
          next
        }
        
        df_model <- df %>%
          dplyr::filter(
            !is.na(DAT..d),
            !is.na(Rpt.Conc.SE),
            Rpt.Conc.SE > 0
          )
        
        if (nrow(df_model) < 3) {
          next
        }
        
        model <- lm(
          log(Rpt.Conc.SE) ~ DAT..d,
          data = df_model
        )
        
        slope <- coef(model)[["DAT..d"]]
        
        if (
          is.na(slope) ||
          slope >= 0
        ) {
          next
        }
        
        k_sfo <- -slope
        dt50_sfo <- log(2) / k_sfo
        aic_sfo <- AIC(model)
        r2_sfo <- summary(model)$r.squared
        
        df_pred <- data.frame(
          DAT..d = seq(
            min(df_model$DAT..d),
            max(df_model$DAT..d),
            length.out = 100
          )
        )
        
        df_pred$Predicted <- exp(
          predict(
            model,
            newdata = df_pred
          )
        )
        
        p <- ggplot2::ggplot(
          df,
          ggplot2::aes(
            x = DAT..d,
            y = Rpt.Conc.SE
          )
        ) +
          ggplot2::geom_point(
            size = 2,
            alpha = 0.7
          ) +
          ggplot2::geom_line(
            alpha = 0.5
          ) +
          ggplot2::geom_line(
            data = df_pred,
            ggplot2::aes(
              x = DAT..d,
              y = Predicted
            ),
            inherit.aes = FALSE,
            color = "red",
            linewidth = 1
          ) +
          ggplot2::scale_x_continuous(
            limits = c(0, NA)
          ) +
          ggplot2::scale_y_continuous(
            limits = c(0, NA)
          ) +
          ggplot2::labs(
            title = paste0(
              "Trial: ",
              trial,
              " | ",
              analyte
            ),
            x = "Days After Treatment (DAT)",
            y = "Residue Concentration (mg/kg)"
          ) +
          ggplot2::theme_bw()
        
        summary_table <- data.frame(
          Metric = c(
            "n",
            "k (day^-1)",
            "DT50 (days)",
            "AIC",
            "R²"
          ),
          Value = c(
            nrow(df_model),
            round(k_sfo, 4),
            round(dt50_sfo, 1),
            round(aic_sfo, 1),
            round(r2_sfo, 3)
          )
        )
        
        table_grob <- gridExtra::tableGrob(
          summary_table,
          rows = NULL
        )
        
        plots[[length(plots) + 1]] <- p
        
        tables[[length(tables) + 1]] <-
          patchwork::wrap_elements(
            table_grob
          )
        
      }
    }
    
    if (length(plots) == 0) {
      next
    }
    
    page_groups <- split(
      seq_along(plots),
      ceiling(
        seq_along(plots) / 3
      )
    )
    
    pdf_file <- file.path(
      output_dir,
      paste0(
        gsub(
          "[^A-Za-z0-9]",
          "_",
          crop
        ),
        ".pdf"
      )
    )
    
    grDevices::pdf(
      pdf_file,
      width = 16,
      height = 8
    )
    
    for (idx in page_groups) {
      
      plot_group <- plots[idx]
      table_group <- tables[idx]
      
      page <- (
        patchwork::wrap_plots(
          plot_group,
          ncol = 3
        ) /
          patchwork::wrap_plots(
            table_group,
            ncol = 3
          )
      ) +
        patchwork::plot_annotation(
          title = crop
        )
      
      print(page)
      
    }
    
    grDevices::dev.off()
    
    message(
      "Created PDF: ",
      crop
    )
    
  }
  
  message(
    "All crop reports saved to: ",
    output_dir
  )
  
  invisible(NULL)
  
}