
# Land value approach to calculate the per-acre rental value of water
# Subtracts non-irrigated cropland rent from irrigated cropland rent
# Divide by depletion to get value per AF of depletion

library(tidyverse)
library(sf)

# ==== LOAD ====================================================================

# Load 2025 Utah county cash rents
# QuickStats: Survey -> Economics -> Expenses -> Rent -> County -> Utah -> -> 2025-2018
cash_rents_raw = read_csv("Data/Raw/cash_rents.csv")

mt_cash_rents_raw = read_csv("Data/Raw/mt_cash_rents.csv")

# Load GSL subbasins
gsl_basin = st_read("Data/Raw/GSL Basin/GSLSubbasins.shp") |>
  st_make_valid() |> 
  st_transform(crs = 26912) |> 
  filter(Name != "Strawberry")

# Load GSL Basin counties
counties = st_read("Data/Raw/Counties/Counties.shp") |> 
  st_make_valid() |> 
  st_transform(crs = 26912) |> 
  st_filter(gsl_basin, .predicate = st_intersects) |> 
  st_drop_geometry() |> 
  mutate(county = str_to_title(NAME)) |> 
  select(county)

# Load GSL Basin fields
fields = st_read("../Jacobs Method/Data/Clean/fields_panel.gpkg") |> 
  filter(year == 2024) |> 
  st_filter(gsl_basin, .predicate = st_intersects)

# Load annual depletion data
load("../Jacobs Method/Data/Clean/depletion_annual.rda")

# ==== CLEAN ===================================================================

# Annual depletion of GSL Basin fields
depletion_base = depletion_annual |>
  filter(id %in% fields$id)

# 1) County-year medians for counties that exist in depletion data (2018–2024)
county_depletion_18_24 = depletion_base |>
  group_by(county, year) |>
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop")

# County 2025 = median of that county's 2018–2024 annual medians
county_depletion = county_depletion_18_24 |>
  group_by(county) |>
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop") |>
  mutate(year = 2025) |> 
  bind_rows(county_depletion_18_24)

# 2) Fallback (overall) yearly medians (2018–2024)
basin_depletion = depletion_base |>
  group_by(year) |>
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop") |> 
  bind_rows(tibble(
    year = 2025,
    depletion_ft = median(basin_depletion_18_24$depletion_ft, na.rm = TRUE)
  ))

# 3) Full county-year grid, then fill: county-specific if available else overall fallback
depletion = expand_grid(
  year = 2018:2025,
  county = unique(counties$county)
) |>
  left_join(county_depletion, by = c("year", "county")) |>
  left_join(basin_depletion |> rename(depletion_ft_fallback = depletion_ft), by = "year") |>
  mutate(depletion_ft = coalesce(depletion_ft, depletion_ft_fallback)) |>
  select(year, county, depletion_ft) |>
  arrange(county, year)

# Expand to all combos of counties and years
combos = expand_grid(
  year = 2017:2025,
  county = unique(counties$county)
)

# Calculate rental value of water per acre for each county and year
rental_value = cash_rents_raw |> 
  mutate(County = str_to_title(County)) |> 
  # Filter to GSL Basin counties
  filter(County %in% counties$county) |>
  # Merge with county-year depletion
  left_join(depletion, by = c("Year" = "year", "County" = "county")) |> 
  # Pivot to wide format
  pivot_wider(
    id_cols = c(Year, County, depletion_ft),
    names_from = `Data Item`,
    values_from = Value
  ) |> 
  # Select and rename needed variables
  select(
    year = Year, 
    county = County,
    depletion_ft,
    irrigated_rent = `RENT, CASH, CROPLAND, IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`,
    nonirrigated_rent = `RENT, CASH, CROPLAND, NON-IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`
  ) |> 
  # Calculate rental value of water in ag
  mutate(
    rental_value = irrigated_rent - nonirrigated_rent,
    rental_value_depletion = rental_value / depletion_ft
  ) |> 
  right_join(combos, by = c("year", "county"))

# Calculate rental value of water per acre for each county and year
mt_rental_value = mt_cash_rents_raw |> 
  mutate(County = str_to_title(County), Value = as.character(Value)) |> 
  # Pivot to wide format
  pivot_wider(
    id_cols = c(Year, County),
    names_from = `Data Item`,
    values_from = Value
  ) |> 
  # Select and rename needed variables
  select(
    year = Year, 
    county = County,
    irrigated_rent = `RENT, CASH, CROPLAND, IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`,
    nonirrigated_rent = `RENT, CASH, CROPLAND, NON-IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`
  ) |> 
  # Calculate rental value of water in ag
  mutate(
    irrigated_rent = as.character(irrigated_rent),
    nonirrigated_rent = as.character(nonirrigated_rent),
    irrigated_rent = if_else(irrigated_rent == "NULL", NA, irrigated_rent) |> as.numeric(),
    nonirrigated_rent = if_else(nonirrigated_rent == "NULL", NA, nonirrigated_rent) |> as.numeric(),
    rental_value = irrigated_rent - nonirrigated_rent
  )

# ==== SAVE ====================================================================

save(rental_value, file = "Data/Clean/rental_value.rda")
