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

# Data
## Load FAO Stats data as a csv file. This example uses FAO Stats data downloaded November 28, 2023 from https://www.fao.org/faostat/en/#data/QCL using the "Bulk Download" feature for "all data". 
## The csv file used is:  "Production_Crops_Livestock_E_All_Data_NOFLAG.csv". Website notes last update: March 24, 2023. Beware that some of the years are imputed and can be inaccurate (such as aphid/sorghum).

# Edit path to file
rawStatsPath <- "~/Desktop/Genomics-CIWA/raw_data/Production_Crops_Livestock_E_All_Data_NOFLAG.csv"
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

## 1. Millets
## Initialize result data frames
df_milletsArea <- data.frame()
df_milletsProd <- data.frame()

## Run loop
for (region in list) {
  stats_area <- rawStats |> 
    dplyr::filter(Area == region)
  
  milletsArea <- stats_area |>
    dplyr::filter(Item %in% c("Millet", "Sorghum", "Fonio") & Element == "Area harvested") |>
    dplyr::summarise_at(vars(10:70), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")
  
  milletsProd <- stats_area |>
    dplyr::filter(Item %in% c("Millet", "Sorghum", "Fonio") & Element == "Production") |>
    summarise_at(vars(10:70), sum, na.rm = TRUE) |>
    t() |>
    as.data.frame() |>
    tibble::rownames_to_column(var = "Year")
  
  milletsArea$Region <- milletsProd$Region <- region
  
  df_milletsArea <- bind_rows(df_milletsArea, milletsArea)
  df_milletsProd <- bind_rows(df_milletsProd, milletsProd)
}

df_millets <- left_join(df_milletsArea, df_milletsProd, by = c("Year", "Region")) |>
  dplyr::rename(Area_ha = V1.x, Prod_t = V1.y) |> 
  mutate(Crop = "Millets")

# Convert year to integer
df_millets$Year <- gsub("Y", "", df_millets$Year) |> as.integer()

# Calculate AAWY
df_millets <- df_millets |>
  dplyr::mutate(AAWY_t_per_ha = Prod_t/Area_ha) |>
  dplyr::relocate(Region, .after = Year) |> 
  dplyr::relocate(Crop, .after = Region) 
######################
# Write files to csv. Edit path to write file.
write.csv(df_millets, "~/Desktop/Genomics-CIWA/datasets/01.FAO_Region_MilletsAAWY_2023.csv", row.names = FALSE)

# Visualize (example)

cbPalette <- c("#999999", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")


## Millets
### AAWY
f1 <- df_millets |> filter(`Crop` == "Millets") |> filter(`Region` == "Western Africa" | `Region` == "Eastern Africa" | `Region` == "Central America" | `Region` == "South America" | `Region` == "Southern Asia") |> 
  ggplot(aes(x = Year, y = AAWY_t_per_ha, color = Region)) +
  geom_point(size = .5) +
  geom_smooth(method = "lm", se = FALSE, linewidth=0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(title = "AAWY for millets by region",
       x = "Year",
       y = expression(paste("AAWY (t ", ha^{-1},")"))) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position=c(.13,.88)) +
  scale_x_continuous(breaks = seq(min(df_millets$Year), max(df_millets$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.2, .05)))
f1
pdf("~/Desktop/FAO_Stats2023/03_Output/12.faoRegion_AAWY_millets.pdf")
print(f1)
dev.off()

### Area
f2 <- df_millets |> filter(`Crop` == "Millets") |> filter(`Region` == "Western Africa" | `Region` == "Eastern Africa" | `Region` == "Central America" | `Region` == "South America" | `Region` == "Southern Asia") |> 
  ggplot(aes(x = Year, y = Area_ha, color = Region)) +
  geom_line(size = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(title = "Area harvested for millets by region",
       x = "Year",
       y = "Area (ha)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position=c(.13,.88)) +
  scale_x_continuous(breaks = seq(min(df_millets$Year), max(df_millets$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE)))
f2
pdf("~/Desktop/FAO_Stats2023/03_Output/12.faoRegion_area_millets.pdf")
print(f2)
dev.off()

### Production
f3 <- df_millets |> filter(`Crop` == "Millets") |> filter(`Region` == "Western Africa" | `Region` == "Eastern Africa" | `Region` == "Central America" | `Region` == "South America" | `Region` == "Southern Asia") |> 
  ggplot(aes(x = Year, y = Prod_t, color = Region)) +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(title = "Millet production by region",
       x = "Year",
       y = "Production (t)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position=c(.13,.88)) + 
  scale_x_continuous(breaks = seq(min(df_millets$Year), max(df_millets$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE)))
f3
pdf("~/Desktop/FAO_Stats2023/03_Output/12.faoRegion_production_millets.pdf")
print(f3)
dev.off()


# Look at different regions
### Production
## Millets
f7 <- df_millets |> 
  filter(Crop == "Millets" & Region %in% c("Eastern Asia", "Southern Asia", "Western Africa", "Eastern Africa", "Northern America")) |> 
  ggplot(aes(x = Year, y = Prod_t, color = Region)) +
  geom_line(linewidth = 0.5) +
  scale_colour_manual(values=cbPalette) +
  labs(title = "Millet production by region",
       x = "Year",
       y = "Production (t)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.background = element_rect(fill = "white"),
        panel.grid.major = element_line(color = "grey", linewidth = 0.2),
        axis.line = element_line(color="black", linewidth = 0.5),
        legend.position=c(.13,.88)) + 
  scale_x_continuous(breaks = seq(min(df_millets$Year), max(df_millets$Year), by = 5)) +
  scale_y_continuous(expand = expansion(mult = c(.15, .05)), labels = scales::label_number(scale_cut = scales::cut_long_scale(space = FALSE)))
f7
pdf("~/Desktop/FAO_Stats2023/03_Output/12.faoRegion_production_millet_asia.pdf")
print(f7)
dev.off()

