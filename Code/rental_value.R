
# Land value approach to calculate the per-acre rental value of water
# Subtracts non-irrigated cropland rent from irrigated cropland rent

library(tidyverse)
library(sf)

# ==== LOAD ====================================================================

# Load 2025 Utah county cash rents
# Quick Stats: Survey -> Economics -> Expenses -> Rent -> County -> Utah -> 2025-2008
cash_rents_raw = read_csv("Data/Raw/cash_rents.csv")

gsl_basin = st_read("../../Jacobs Method/Data/Raw/GSL Basin/GSLSubbasins.shp") |> 
  st_make_valid() |> 
  st_transform(crs = 26912)

counties = st_read("../../Jacobs Method/Data/Raw/Counties/Counties.shp") |> 
  st_make_valid() |> 
  st_transform(crs = 26912) |> 
  st_filter(gsl_basin, .predicate = st_intersects)

gsl_counties = unique(counties$NAME)

# ==== CLEAN ===================================================================

cash_rents = cash_rents_raw |> 
  # Select and rename needed variables
  select(
    year = Year,
    ag_district = `Ag District`,
    county = County,
    data_item = `Data Item`,
    value = Value,
    year_change = `CV (%)`
  ) |> 
  filter(county %in% gsl_counties) |> 
  # Pivot to wide format
  pivot_wider(
    id_cols = c(year, ag_district, county),
    names_from = data_item,
    values_from = value
  ) |> 
  # Rename pivoted columns
  rename(
    irrigated_rent = `RENT, CASH, CROPLAND, IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`,
    nonirrigated_rent = `RENT, CASH, CROPLAND, NON-IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`
  ) |> 
  # Calculate rental value of water in ag
  mutate(water_value = irrigated_rent - nonirrigated_rent)

cache_box_elder = cash_rents |> 
  filter(county %in% c("CACHE", "BOX ELDER"))

library(ggplot2)

cache_box_elder |>
  ggplot(aes(x = year, y = water_value, color = county)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  scale_color_manual(values = c("CACHE" = "blue", "BOX ELDER" = "red")) +
  labs(
    title = "Water Value in Cache and Box Elder Counties",
    x = "Year",
    y = "Water Value ($/acre)",
    color = "County"
  ) +
  theme_minimal(base_size = 14)


ggplot(cash_rents, aes(x = year, y = water_value)) +
  geom_line() +
  geom_point() +
  facet_wrap(~county)
