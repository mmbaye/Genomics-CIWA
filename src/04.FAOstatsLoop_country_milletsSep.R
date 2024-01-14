# Calculate AAWY by crop category and country. Will write the csv file to your location. 
# You need to edit the path to your input file and the path to where to write the output csv and figures. 

# Clear environment
rm(list=ls())

# Version, date
sessionInfo()
Sys.Date()

# Libraries
library(data.table)
library(dplyr)
library(ggplot2)

# Data
## Load FAO Stats data as a csv file. This example uses FAO Stats data downloaded November 28, 2023 from https://www.fao.org/faostat/en/#data/QCL using the "Bulk Download" feature for "all data". 
## The csv file used is: "Production_Crops_Livestock_E_All_Data_NOFLAG.csv". Website notes last update: March 24, 2023. Beware that some of the years are imputed and can be inaccurate (such as aphid/sorghum).

# Edit path to file!!
rawStatsPath <- "~/Desktop/Genomics-CIWA/raw_data/Production_Crops_Livestock_E_All_Data_NOFLAG.csv"
rawStats <- data.table::fread(rawStatsPath)

# Replace "Ethiopia PDR" with "Ethiopia" so all data can be combined under Ethiopia across all years
## First need to remove accents from country names in the Area column. "CÒte d'Ivoire" becomes "COte d'Ivoire", "RÈunion" becomes "REunion",  and "T\xfcrkiye" "Trkiye" 
rawStats$Area <- base::iconv(rawStats$Area, from = "", to = "ASCII", sub = "", mark = TRUE, toRaw = FALSE) 
rawStats$Area <- base::gsub("Cte d'Ivoire", "COte d'Ivoire", rawStats$Area)
rawStats$Area <- base::gsub("Runion", "REunion", rawStats$Area)

## Use gsub to replace all instances of "Ethiopia PDR" with "Ethiopia".
rawStats$Area <- base::gsub("Ethiopia PDR", "Ethiopia", rawStats$Area)

# Create data frame of unique countries 
countryList <- distinct(rawStats, Area) 

# Use loops to calculate AAWY for each crop category and country:

## 1. Millet
## Initialize result data frames
df_milletArea <- data.frame()
df_milletProd <- data.frame()

## Run loop
for (country in countryList$Area) {
  stats_area <- rawStats |> 
    dplyr::filter(Area == country)
  
  milletArea <- stats_area |>
    dplyr::filter(Item %in% c("Millet", "Fonio") & Element == "Area harvested") |>
    dplyr::summarise_at(vars(10:70), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")

  milletProd <- stats_area |>
    dplyr::filter(Item %in% c("Millet", "Fonio") & Element == "Production") |>
    summarise_at(vars(10:70), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")
  
  milletArea$Region <- milletProd$Region <- country
  
  df_milletArea <- bind_rows(df_milletArea, milletArea)
  df_milletProd <- bind_rows(df_milletProd, milletProd)
}

df_millet <- left_join(df_milletArea, df_milletProd, by = c("Year", "Region")) |>
  dplyr::rename(Area_ha = V1.x, Prod_t = V1.y) |> 
  mutate(Crop = "Millet")

## 2. Sorghum
## Initialize result data frames
df_sorghumArea <- data.frame()
df_sorghumProd <- data.frame()

## Run loop
for (country in countryList$Area) {
  stats_area <- rawStats |>
    dplyr::filter(`Area` == country) 

  sorghumArea <- stats_area |> 
    dplyr::filter(Item == "Sorghum" & Element == "Area harvested") |>
    dplyr::summarise_at(vars(10:70), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")
    
  sorghumProd <- stats_area |> 
    dplyr::filter(Item == "Sorghum" & Element == "Area harvested") |>
    dplyr::summarise_at(vars(10:70), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")

  sorghumArea$Region <- sorghumProd$Region <- country
  
  df_sorghumArea <- bind_rows(df_sorghumArea, sorghumArea)
  df_sorghumProd <- bind_rows(df_sorghumProd, sorghumProd)  
}

df_sorghum <- left_join(df_sorghumArea, df_sorghumProd, by = c("Year", "Region")) |>
  dplyr::rename(Area_ha = V1.x, Prod_t = V1.y) |>
  mutate(Crop = "Cereals, primary")

# Join crop specific data frames together
countryCrops <- rbind(df_millet, df_sorghum)

# Convert year to integer
countryCrops$Year <- gsub("Y", "", countryCrops$Year) |> as.integer()

# Calculate AAWY
countryCrops <- countryCrops |>
  dplyr::mutate(AAWY_t_per_ha = Prod_t/Area_ha) |>
  dplyr::relocate(Region, .after = Year) |> 
  dplyr::relocate(Crop, .after = Region) 

# Write files to csv. 
# Edit path to write file!!
write.csv(countryCrops, "~/Desktop/Genomics-CIWA/datasets/04.FAO_Country_MilletsSep_AAWY_2023.csv", row.names = FALSE)

# Visualize (example)
# Edit paths where pdfs should be saved, or comment out if you don't want them saved.

cbPalette <- c("#999999", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")

# For example, millet for China, Ethiopia, USA
# AAWY
milletAAWY_f <- countryCrops |> filter(Crop == "Millet" & Region %in% c("China", "Ethiopia", "United States of America")) |> 
  ggplot(aes(x = Year, y = AAWY_t_per_ha, color = Region)) +
  geom_point(size = .5) +
  geom_smooth(method = "lm", se = FALSE, linewidth=0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(title = "AAWY for millet by country",
       x = "Year",
       y = expression(paste("AAWY (t ", ha^{-1},")"))) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position=c(.13,.88)) +
  scale_x_continuous(breaks = seq(min(countryCrops$Year), max(countryCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)))
milletAAWY_f
pdf("~/Desktop/FAO_Stats2023/03_Output/12.country_milletSepAAWY.pdf")
print(milletAAWY_f)
dev.off()

# Area
milletArea_f <- countryCrops |> filter(Crop == "Millet" & Region %in% c("China", "Ethiopia", "United States of America")) |> 
  ggplot(aes(x = Year, y = Area_ha, color = Region)) +
  geom_line(size = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(title = "Area harvested for millet by country",
       x = "Year",
       y = "Area (ha)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position=c(.13,.88)) +
  scale_x_continuous(breaks = seq(min(countryCrops$Year), max(countryCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE))) 
milletArea_f
pdf("~/Desktop/FAO_Stats2023/03_Output/12.country_milletSepArea.pdf")
print(milletArea_f)
dev.off()

# Production
milletProd_f <- countryCrops |> filter(Crop == "Millet" & Region %in% c("China", "Ethiopia", "United States of America")) |> 
  ggplot(aes(x = Year, y = AAWY_t_per_ha, color = Region)) +
  geom_line(size = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(title = "Production for millet by country",
       x = "Year",
       y = "Production (t)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position=c(.13,.88)) +
  scale_x_continuous(breaks = seq(min(countryCrops$Year), max(countryCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE))) 
milletProd_f
pdf("~/Desktop/FAO_Stats2023/03_Output/12.country_milletSepProd.pdf")
print(milletProd_f)
dev.off()
