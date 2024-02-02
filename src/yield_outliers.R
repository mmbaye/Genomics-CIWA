# Yield distribution for FAO data

# Clear environment
rm(list=ls())

# Version, date
sessionInfo()
Sys.Date()

# Libraries
library(data.table)
library(ggplot2)

# Data
countryYield_path <- "~/Desktop/Genomics-CIWA/datasets/02.FAO_Country_MilletsAAWY_2023.csv"
countryYield <- data.table::fread(countryYield_path)
countryYield |> head()

# Filter for 2022 data

countryYield_2022 <- countryYield |>
  dplyr::filter(Year == 2022)
countryYield_2022 |> head()

# Plot histogram of yield 
countryYield_2022 |> ggplot(aes(x = AAWY_t_per_ha)) +
  geom_histogram(binwidth = 2, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "AAWY distribution for millet 2022 by country",
       x = "AAWY (t/ha)",
       y = "Frequency")

# Calculate Z-scores using scale() (But data is not normally distributed)
mean_value <- mean(countryYield_2022$AAWY_t_per_ha, na.rm = TRUE)
sd_value <- sd(countryYield_2022$AAWY_t_per_ha, na.rm = TRUE)
z_scores <- scale(countryYield_2022$AAWY_t_per_ha, center = mean_value, scale = sd_value)
z_scores |> summary()

# QR (Interquartile Range) Method:
#Calculate the IQR, which is the range between the 75th and 25th percentiles.
#Define a threshold (commonly 1.5 times the IQR), and points beyond this range are considered outliers.
iqr_value <- IQR(countryYield_2022$AAWY_t_per_ha, na.rm = TRUE)
iqr_value |> print()
# IQR = 1.870832
1.870832 * 1.5
# 2.806248
1.870832 * 3
# 5.612496

q1 <- quantile(countryYield_2022$AAWY_t_per_ha, 0.25, na.rm = TRUE)
q3 <- quantile(countryYield_2022$AAWY_t_per_ha, 0.75, na.rm = TRUE)
# q1 = 0.946
# q3 = 2.82

# Lower values (don't really matter because it is 0)
0.946 - 2.806248
# -1.860248
0.946 - 5.612496
# -4.666496

# Upper values
0.946 + 2.806248
# 3.752248
0.946 + 5.612496
# 6.558496

# (0, 3.752248), (0, 6.558496)
# using the outer limit we would exclude Algeria, Austria, Azerbaijan, Israel, Jordan, Oman

# Austria

countryYield_Austria <- countryYield |>
  dplyr::filter(Region == 'Austria')
countryYield_Austria |> head()

# Algeria 
countryYield_Algeria <- countryYield |>
  dplyr::filter(Region == 'Algeria')

# Algeria's yield estimates are all over the place, plus they have very small area of production.
countryYield_Algeria |> head()