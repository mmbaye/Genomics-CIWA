# Create a table from FAO output csv
# Will write the csv file to your location. 
# You need to edit the path to your input file and the path to where to write the output file. 

# Clear environment
rm(list=ls())

# Version, date
sessionInfo()
Sys.Date()

# Libraries
library(data.table)
library(rempsyc)
library(flextable)
library(dplyr)

# Edit path to file and load for region
path_csv_region <- "~/Desktop/Genomics-CIWA/datasets/03.FAO_Region_MilletsSep_AAWY_2023.csv"
millets_sep_region <- data.table::fread(path_csv_region)

# Make year a character, sort, and rename columns for table
millets_sep_region <- millets_sep_region |> 
  arrange(Crop, Prod_t, Area_ha, AAWY_t_per_ha) |>
  mutate(Year = as.character(Year)) |>
  setnames(c("Year", "Region", "Crop", "Area (ha)", "Production (t)", "Average yield (ha/t)"))

# Filter for most recent year 2022 and crop type, and sort data 
sorghum_2022_region <- millets_sep_region |>
  filter(Year == "2022" & Crop == "Sorghum") 

millet_sep_2022_region <- millets_sep_region |>
  filter(Year == "2022" & Crop == "Millet") 

# Make tables for publication
sorghum_2022_region |> 
  nice_table(title = c("Table 1", "Summary of 2022 sorghum production for the top 5 producing regions"),
  note = "Data sourced from FAOSTAT (FAO, 2023)"
  )

millet_sep_2022_region |> 
  nice_table(title = c("Table 2", "Summary of 2022 millet production, excluding sorghum, for the top 5 producing regions"),
  note = "Data sourced from FAOSTAT (FAO, 2023)"
  )

# Repeat to look at by country analysis
# Edit path to file and load
path_csv_country <- "~/Desktop/Genomics-CIWA/datasets/04.FAO_Country_MilletsSep_AAWY_2023.csv"
millets_sep_country <- data.table::fread(path_csv_country)

# Make year a character, sort, and rename columns for table
millets_sep_country <- millets_sep_country |> 
  arrange(Crop, Prod_t, Area_ha, AAWY_t_per_ha) |>
  mutate(Year = as.character(Year)) |>
  setnames(c("Year", "Country", "Crop", "Area (ha)", "Production (t)", "Average yield (ha/t)"))

# Filter for most recent year 2022 and crop type, and sort data 
sorghum_2022_country <- millets_sep_country |>
  filter(Year == "2022" & Crop == "Sorghum") 

millet_sep_2022_country <- millets_sep_country |>
  filter(Year == "2022" & Crop == "Millet") 

# Make tables for publication
sorghum_2022_country |> 
  nice_table(title = c("Table 3", "Summary of 2022 sorghum production for the top 5 producing countries"),
             note = "Data sourced from FAOSTAT (FAO, 2023)"
  )

millet_sep_2022_country |> 
  nice_table(title = c("Table 4", "Summary of 2022 millet production, excluding sorghum, for the top 5 producing countries"),
             note = "Data sourced from FAOSTAT (FAO, 2023)"
  )
