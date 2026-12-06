pkgname <- "EnvChemAnalysis"
source(file.path(R.home("share"), "R", "examples-header.R"))
options(warn = 1)
library('EnvChemAnalysis')

base::assign(".oldSearch", base::search(), pos = 'CheckExEnv')
base::assign(".old_wd", base::getwd(), pos = 'CheckExEnv')
cleanEx()
nameEx("Clean_Chemical_Data")
### * Clean_Chemical_Data

flush(stderr()); flush(stdout())

### Name: Clean_Chemical_Data
### Title: Cleans the imported environmental chemical dataset
### Aliases: Clean_Chemical_Data

### ** Examples

# This example is specifically to demonstrate the unit conversion component of this cleaning step:

example_data <- data.frame(
  Appl..Rate = c(1500, 1400, 1.25),
  Appl..Rate.UOM = c("g ai/ha", "lb ai/acre", "kg ai/ha")
)

example_data_cleaned <- dplyr::mutate(
   example_data,
     Appl..Rate = dplyr::case_when(
       Appl..Rate.UOM == "g ai/ha" ~ Appl..Rate / 1000,
       Appl..Rate.UOM == "lb ai/acre" ~ Appl..Rate * 1.12,
       TRUE ~ Appl..Rate
     ),
     Appl..Rate.UOM = "kg ai/ha"
   )

example_data_cleaned




cleanEx()
nameEx("Cleaned_standardized_data_as_s3")
### * Cleaned_standardized_data_as_s3

flush(stderr()); flush(stdout())

### Name: Cleaned_standardized_data_as_s3
### Title: Converts the cleaned dataset into an S3 object.
### Aliases: Cleaned_standardized_data_as_s3

### ** Examples

# To show how class is changing when passed through function

x <- data.frame(Value = c(1, 2))
class(x)

# Add S3 class and compare to original
x_2 <- Cleaned_standardized_data_as_s3(x)
class(x_2)




cleanEx()
nameEx("generate_crop_pdf_reports")
### * generate_crop_pdf_reports

flush(stderr()); flush(stdout())

### Name: generate_crop_pdf_reports
### Title: Give several graphs for each crop from the cleaned,
###   standardized, S3 dataframe
### Aliases: generate_crop_pdf_reports

### ** Examples

# Example shows visualization of scatter plot with application rate and residue 

example_df <- data.frame(
  Appl..Rate = c(0.5, 1.0, 1.5, 2.0),
  Rpt.Conc.SE = c(0.12, 0.28, 0.45, 0.61)
)

ggplot2::ggplot(
  example_df,
  ggplot2::aes(
    x = Appl..Rate,
    y = Rpt.Conc.SE
  )
) +
  ggplot2::geom_point(size = 3) +
  ggplot2::labs(
    x = "Application Rate (kg ae/ha)",
    y = "Residue (mg/kg)",
    title = "Example Application Rate vs Residue"
  ) +
  ggplot2::theme_bw()




cleanEx()
nameEx("import_chemical_data")
### * import_chemical_data

flush(stderr()); flush(stdout())

### Name: import_chemical_data
### Title: Imports a CSV file containing environmental chemical information
### Aliases: import_chemical_data

### ** Examples

# Example imports a built in R dataset

write.csv(iris, "example.csv")
imported_data <- import_chemical_data("example.csv")
head(imported_data)




cleanEx()
nameEx("standardize_names")
### * standardize_names

flush(stderr()); flush(stdout())

### Name: standardize_names
### Title: Standardizes crop names and geography. NOTE: TO BE UPDATED FOR
###   ADDITIONAL CROP.FRACTION AND COUNTRIES, AS NEEDED
### Aliases: standardize_names

### ** Examples


# Example shows how data within a data frame is modified when passed through this function

example_data <- data.frame(
  TSite.Country = c("Brazil", "France"),
  Crop.Fraction = c("Maize Grain", "soya bean seed")
)

standardize_names(example_data)




cleanEx()
nameEx("summary_normalized_s3_data")
### * summary_normalized_s3_data

flush(stderr()); flush(stdout())

### Name: summary_normalized_s3_data
### Title: Calculates summary statistics for each crop from cleaned
###   normalized residue as S3. Exports to a CSV file.
### Aliases: summary_normalized_s3_data

### ** Examples

# To show summary statistics on a small dataset

example_data <- data.frame(
  Crop.Standard = c("Wheat Grain", "Wheat Grain",
                   "Maize Grain", "Maize Grain"),
  Normalized.Residue = c(0.12, 0.18, 0.25, 0.30)
)

summary_normalized_s3_data(
  example_data,
  file = tempfile(fileext = ".csv")
)




### * <FOOTER>
###
cleanEx()
options(digits = 7L)
base::cat("Time elapsed: ", proc.time() - base::get("ptime", pos = 'CheckExEnv'),"\n")
grDevices::dev.off()
###
### Local variables: ***
### mode: outline-minor ***
### outline-regexp: "\\(> \\)?### [*]+" ***
### End: ***
quit('no')
