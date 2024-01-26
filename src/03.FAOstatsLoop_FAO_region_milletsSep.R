# Calculate AAWY by crop category and FAO predefined region. 
# Will write the csv file to your location. 
# You need to edit the path to your input file and the path to where to write the output file. 

# Clear environment
rm(list=ls())

# Version, date
sessionInfo()
Sys.Date()

# Libraries
library(data.table)
library(dplyr)
library(ggplot2)
library(cowplot)

# Data
## Load FAO Stats data as a csv file. This example uses FAO Stats data downloaded January 13, 2024 from https://www.fao.org/faostat/en/#data/QCL using the "Bulk Download" feature for "all data". 
## The csv file used is:  "Production_Crops_Livestock_E_All_Data_NOFLAG.csv". Website notes last update: Dec 27, 2023. Beware that some of the years are imputed and can be inaccurate (such as aphid/sorghum).
# Edit path to file
rawStatsPath <- "~/Desktop/Genomics-CIWA/raw_data/Production_Crops_Livestock_E_All_Data_NOFLAG_2022.csv"
rawStats <- data.table::fread(rawStatsPath)

# Replace Ethiopia PDR with Ethiopia so all data can be combined under Ethiopia across all years
## First need to remove accents from country names in the Area column. "CÒte d'Ivoire" becomes "COte d'Ivoire", "RÈunion" becomes "REunion",  and "T\xfcrkiye" "Trkiye" 
rawStats$Area <- base::iconv(rawStats$Area, from = "", to = "ASCII", sub = "", mark = TRUE, toRaw = FALSE) 
rawStats$Area <- base::gsub("Cte d'Ivoire", "COte d'Ivoire", rawStats$Area)
rawStats$Area <- base::gsub("Runion", "REunion", rawStats$Area)

## Can then use gsub to replace all instances of "Ethiopia PDR" with "Ethiopia".
rawStats$Area <- base::gsub("Ethiopia PDR", "Ethiopia", rawStats$Area)

# Create a list of FAO regions to calculate AAWY on a per region basis: 
  
list <- list("World", "Eastern Africa", "Middle Africa", "Northern Africa", "Southern Africa", "Western Africa", "Northern America", "Central America", "Caribbean", "South America", "Central Asia", "Eastern Asia", "South-eastern Asia", "Southern Asia", "Western Asia", "Europe")

# Use loops to calculate AAWY for each crop category and region:

## 1. Millet
## Initialize result data frames
df_milletArea <- data.frame()
df_milletProd <- data.frame()

## Run loop
for (region in list) {
  stats_area <- rawStats |> 
    dplyr::filter(Area == region)
  
  milletArea <- stats_area |>
    dplyr::filter(Item %in% c("Millet", "Fonio") & Element == "Area harvested") |>
    dplyr::summarise_at(vars(10:71), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")
  
  milletProd <- stats_area |>
    dplyr::filter(Item %in% c("Millet", "Fonio") & Element == "Production") |>
    summarise_at(vars(10:71), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")
  
  milletArea$Region <- milletProd$Region <- region
  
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
for (region in list) {
  stats_area <- rawStats |>
    dplyr::filter(`Area` == region) 
  
  sorghumArea <- stats_area |> 
    dplyr::filter(Item == "Sorghum" & Element == "Area harvested") |>
    dplyr::summarise_at(vars(10:71), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")
  
  sorghumProd <- stats_area |> 
    dplyr::filter(Item == "Sorghum" & Element == "Production") |>
    dplyr::summarise_at(vars(10:71), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")
  
  sorghumArea$Region <- sorghumProd$Region <- region
  
  df_sorghumArea <- bind_rows(df_sorghumArea, sorghumArea)
  df_sorghumProd <- bind_rows(df_sorghumProd, sorghumProd)  
}

df_sorghum <- left_join(df_sorghumArea, df_sorghumProd, by = c("Year", "Region")) |>
  dplyr::rename(Area_ha = V1.x, Prod_t = V1.y) |>
  mutate(Crop = "Sorghum")

# Join crop specific data frames together
regionCrops <- rbind(df_millet, df_sorghum)

# Convert year to integer
regionCrops$Year <- gsub("Y", "", regionCrops$Year) |> as.integer()

# Calculate AAWY
regionCrops <- regionCrops |>
  dplyr::mutate(AAWY_t_per_ha = Prod_t/Area_ha) |>
  dplyr::relocate(Region, .after = Year) |> 
  dplyr::relocate(Crop, .after = Region) 

# Convert NA to 0 in AAWY calculation
regionCrops$AAWY_t_per_ha[is.na(regionCrops$AAWY_t_per_ha)] <- 0

######################
# Write files to csv. Edit path to write file.
write.csv(regionCrops, "~/Desktop/Genomics-CIWA/datasets/03.FAO_Region_MilletsSep_AAWY_2023.csv", row.names = FALSE)

# Visualize (example)

cbPalette <- c("#999999", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")


## Millet
### AAWY
milletAAWY_region <- regionCrops |> filter(`Crop` == "Millet") |> filter(`Region` == "Southern Asia" | `Region` == "Western Africa" | `Region` == "Eastern Asia" | `Region` == "Eastern Africa" | `Region` == "Northern Africa") |> 
  ggplot(aes(x = Year, y = AAWY_t_per_ha, color = Region)) +
  geom_point(size = .5) +
  geom_smooth(method = "lm", se = FALSE, linewidth=0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(x = NULL,
       y = expression(paste("AAWY (t ", ha^{-1},")"))) +
  theme(axis.text.x = element_blank(),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.title = element_text(size = 0),
        legend.text = element_text(size = 8),
        legend.position=c(.1,.9)) +
  scale_x_continuous(breaks = seq(min(regionCrops$Year), max(regionCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.2, .05)))
milletAAWY_region

### Area
milletArea_region <- regionCrops |> filter(`Crop` == "Millet") |> filter(`Region` == "Southern Asia" | `Region` == "Western Africa" | `Region` == "Eastern Asia" | `Region` == "Eastern Africa" | `Region` == "Northern Africa") |> 
  ggplot(aes(x = Year, y = Area_ha, color = Region)) +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(x = "Year",
       y = "Area (ha)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position = "none") +
  scale_x_continuous(breaks = seq(min(regionCrops$Year), max(regionCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE)))
milletArea_region

### Production
milletProd_region <- regionCrops |> filter(`Crop` == "Millet") |> filter(`Region` == "Southern Asia" | `Region` == "Western Africa" | `Region` == "Eastern Asia" | `Region` == "Eastern Africa" | `Region` == "Northern Africa") |> 
  ggplot(aes(x = Year, y = Prod_t, color = Region)) +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(x = NULL,
       y = "Production (t)") +
  theme(axis.text.x = element_blank(),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position = "none") + 
  scale_x_continuous(breaks = seq(min(regionCrops$Year), max(regionCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE)))
milletProd_region

## Sorghum
### AAWY
sorghumAAWY_region <- regionCrops |> filter(`Crop` == "Sorghum") |> filter(`Region` == "Western Africa" | `Region` == "Eastern Africa" | `Region` == "South America" | `Region` == "Northern Africa" | `Region` == "Central America") |> 
  ggplot(aes(x = Year, y = AAWY_t_per_ha, color = Region)) +
  geom_point(size = .5) +
  geom_smooth(method = "lm", se = FALSE, linewidth=0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(x = NULL,
       y = expression(paste("AAWY (t ", ha^{-1},")"))) +
  theme(axis.text.x = element_blank(),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.title = element_text(size = 0),
        legend.text = element_text(size = 8),
        legend.position=c(.1,.90)) + 
  scale_x_continuous(breaks = seq(min(regionCrops$Year), max(regionCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)))
sorghumAAWY_region

### Area
sorghumArea_region <- regionCrops |> filter(`Crop` == "Sorghum") |> filter(`Region` == "Western Africa" | `Region` == "Eastern Africa" | `Region` == "South America" | `Region` == "Northern Africa" | `Region` == "Central America") |> 
  ggplot(aes(x = Year, y = Area_ha, color = Region)) +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(x = "Year",
       y = "Area (ha)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position = "none") +
  scale_x_continuous(breaks = seq(min(regionCrops$Year), max(regionCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE)))
sorghumArea_region

### Production
sorghumProd_region <- regionCrops |> filter(`Crop` == "Sorghum") |> filter(`Region` == "Western Africa" | `Region` == "Eastern Africa" | `Region` == "South America" | `Region` == "Northern Africa" | `Region` == "Central America") |> 
  ggplot(aes(x = Year, y = Prod_t, color = Region)) +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(x = NULL,
       y = "Production (t)") +
  theme(axis.text.x = element_blank(),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position = "none") +
  scale_x_continuous(breaks = seq(min(regionCrops$Year), max(regionCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE)))
sorghumProd_region

# Make multi-plot figures for publication

## sorghum
sorghum_combined <- plot_grid(sorghumAAWY_region, sorghumProd_region, sorghumArea_region, ncol = 1, labels = c("A", "B", "C"))
sorghum_title <- ggdraw() + 
  draw_label("Figure 1. Sorghum production from 1961-2022 for the top five sorghum producing regions", size = 12, hjust = 0.5)
sorghum_combined_title <- plot_grid(sorghum_title, sorghum_combined, nrow = 2, rel_heights = c(0.1, 0.87), align = 'v', axis = 't')  
sorghum_combined_title |> print()

## millets, excluding sorghum
millets_combined <- plot_grid(milletAAWY_region, milletProd_region, milletArea_region, ncol = 1, labels = c("A", "B", "C"))
millets_title <- ggdraw() + 
  draw_label("Figure 2. Millets production, excluding sorghum, from 1961-2022 for the top five millet producing regions", size = 12, hjust = 0.5)
millets_combined_title <- plot_grid(millets_title, millets_combined, nrow = 2, rel_heights = c(0.1, 0.87), align = 'v', axis = 't')  
millets_combined_title |> print()


# peak at south asia

sorghumProd_SAsia <- regionCrops |> filter(`Crop` == "Sorghum") |> filter(`Region` == "Southern Asia") |>
  ggplot(aes(x = Year, y = Prod_t, color = Region)) +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(x = "Year",
       y = "Production (t)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position = "none") +
  scale_x_continuous(breaks = seq(min(regionCrops$Year), max(regionCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE)))
sorghumProd_SAsia

sorghumArea_SAsia <- regionCrops |> filter(`Crop` == "Sorghum") |> filter(`Region` == "Southern Asia") |>
  ggplot(aes(x = Year, y = Area_ha, color = Region)) +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(x = "Year",
       y = "Area (ha)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position = "none") +
  scale_x_continuous(breaks = seq(min(regionCrops$Year), max(regionCrops$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE)))
sorghumArea_SAsia