#' Cleans the imported environmental chemical dataset
#' 
#' @param data The output of 01_Import_Chemical_Database
#'
#' @param chemical_name The name of the chemical
#' 
#' @return A new dataframe with the following changes:
#' 
#' Filters out rows with control data, rows with data on metabolites, and rows that don't have the necessary application rate or residue concentration data
#' Gives all application rate units in kg ai/ha, including unit conversion where necessary
#' Gives seasonal application rate by multiplying application rate by number of applications
#' Combines crop and commodity into new column (Crop.Fraction)
#' Combines Trial ID and Treatment number into new column (unique trial ID)
#' Simplifies application method into "Foliar" or "Soil"
#' Changes residue value of <xxx residue to xxx for calculation purposes. Changes residue values of "ND" (i.e., non-detectable) to the numerical value of the LOD (i.e., the limit of detection)
#' Adds normalized residue concentration to a seasonal application rate of 2.0 kg ai/ha
#' Filters out columns not needed for summary and visualization
#' 
#' @examples
#' # This example is specifically to demonstrate the unit conversion component of this cleaning step:
#' 
#' example_data <- data.frame(
#'   Appl..Rate = c(1500, 1400, 1.25),
#'   Appl..Rate.UOM = c("g ai/ha", "lb ai/acre", "kg ai/ha")
#' )
#'
#' example_data_cleaned <- dplyr::mutate(
#'    example_data,
#'      Appl..Rate = dplyr::case_when(
#'        Appl..Rate.UOM == "g ai/ha" ~ Appl..Rate / 1000,
#'        Appl..Rate.UOM == "lb ai/acre" ~ Appl..Rate * 1.12,
#'        TRUE ~ Appl..Rate
#'      ),
#'      Appl..Rate.UOM = "kg ai/ha"
#'    )
#'
#'example_data_cleaned
#'
#' @export

clean_chemical_data <- function(
    data,
    chemical_name = "Parent Chemical"
) {
  
  # Filter out unwanted rows
  data_subset <- data %>%
    dplyr::filter(
      tolower(trimws(Form..Type)) != "control",
      tolower(trimws(Analyte)) == tolower(chemical_name),
      Appl..Rate != "",
      Rpt.Conc.SE != ""
    ) %>%

    
    # Converts all units of application rate to kg ai/ha
    dplyr::mutate(
      Appl..Rate = dplyr::case_when(
        Appl..Rate.UOM == "g ai/ha" ~ Appl..Rate / 1000,
        Appl..Rate.UOM == "lb ai/acre" ~ Appl..Rate * 1.12,
        TRUE ~ Appl..Rate
      ),
      
      # Changes rate units. Note that in addition to the above, kg ae/ha is changed to kg ai/ha for consistency (as these are different ways to express the same unit measurement)
      Appl..Rate.UOM = dplyr::case_when(
        Appl..Rate.UOM == "g ai/ha" ~ "Kg ai/ha",
        Appl..Rate.UOM == "lb ai/acre" ~ "Kg ai/ha",
        Appl..Rate.UOM == "Kg ae/ha" ~ "Kg ai/ha",
        TRUE ~ Appl..Rate.UOM
      ),
      
    # Gives seasonal application rate
    Seasonal.Appl..Rate = Appl..Rate * No..of.Trt.s.
    ) %>%
    
    # Combines crop and commodity
    dplyr::mutate(
      Crop.Fraction = paste(Crop, Commodity, sep = " ")
    ) %>%
    
    # Combines Trial ID and Trt Num
    dplyr::mutate(
      Trial.Trt.ID = paste(Trial.ID, Trt.Num, sep = ".")
    ) %>%
    
    # Categorizes application method
    dplyr::mutate(
      Method = dplyr::case_when(
        grepl("Foliar", Method, ignore.case = TRUE) ~ "Foliar",
        grepl("Base|Floor|Soil", Method, ignore.case = TRUE) ~ "Soil",
        TRUE ~ Method
      )
    ) %>%
    
    # Replaces ND and <xxx with numeric values (ND = LOD; <xxx = xxx), using the "worst-case" highest possible concentration
    dplyr::mutate(
      Rpt.Conc.SE = dplyr::case_when(
        Rpt.Conc.SE == "ND" ~
          as.numeric(LOD),
        grepl("<", Rpt.Conc.SE) ~
          as.numeric(sub("<", "", Rpt.Conc.SE)),
        
        TRUE ~
          as.numeric(Rpt.Conc.SE)
      )
    ) %>%
    
    # Calculates residue normalized to 2.0 kg ai/ha
    dplyr::mutate(
      Normalized.Residue = round((2.0 / Seasonal.Appl..Rate) * Rpt.Conc.SE,3),
    ) %>%
    
    # Converts DAT to numeric
      dplyr::mutate(
        DAT..d = as.numeric(DAT..d)
      ) %>%
    
    # Retains only needed columns
    dplyr::select(
      TSite.Country,
      Form..Type,
      Analyte,
      Trial.Trt.ID,
      Crop.Fraction,
      Method,
      Appl..Rate,
      Appl..Rate.UOM,
      No..of.Trt.s.,
      Seasonal.Appl..Rate,
      Rpt.Conc.SE,
      DAT..d,
      Normalized.Residue
    )
}