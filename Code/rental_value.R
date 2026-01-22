
# Land value approach to calculate the per-acre rental value of water
# Subtracts non-irrigated cropland rent from irrigated cropland rent

library(tidyverse)
library(sf)

# ==== LOAD ====================================================================

# Load 2025 Utah county cash rents
# Quick Stats: Survey -> Economics -> Expenses -> Rent -> County -> Utah -> (choose GSL Basin counties) -> 2025-2008
cash_rents_raw = read_csv("Data/Raw/cash_rents.csv")

# Load GSL subbasins
gsl_basin = st_read("Data/Raw/GSL Basin/GSLSubbasins.shp") |>
  st_make_valid() |> 
  st_transform(crs = 26912) |> 
  filter(Name != "Strawberry")

# Load GSL Basin counties
counties = st_read("Data/Raw/Counties/Counties.shp") |> 
  st_make_valid() |> 
  st_transform(crs = 26912) |> 
  st_filter(gsl_basin, .predicate = st_intersects)

# ==== CLEAN ===================================================================

# Calculate rental value of water per acre for each county and year
rental_value = cash_rents_raw |> 
  # Filter to GSL Basin counties
  filter(County %in% counties$NAME) |> 
  # Pivot to wide format
  pivot_wider(
    id_cols = c(Year, `Ag District`, County),
    names_from = `Data Item`,
    values_from = Value
  ) |> 
  # Select and rename needed variables
  select(
    year = Year, 
    ag_distict = `Ag District`, 
    county = County,
    irrigated_rent = `RENT, CASH, CROPLAND, IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`,
    nonirrigated_rent = `RENT, CASH, CROPLAND, NON-IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`
  ) |> 
  # Calculate rental value of water in ag
  mutate(rental_value = irrigated_rent - nonirrigated_rent)

# ==== SAVE ====================================================================

save(rental_value, file = "Data/Clean/rental_value.rda")







cache_box_elder = cash_rents |> 
  filter(county %in% c("CACHE", "BOX ELDER"))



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
