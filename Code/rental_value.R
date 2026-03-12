
# Land value approach to calculate the per-acre rental value of water
# Subtracts non-irrigated cropland rent from irrigated cropland rent
# Divide by depletion to get value per AF of depletion

library(tidyverse)
library(sf)
library(rnassqs)

# NASS QuickStats API key
nassqs_api = readLines("Data/Raw/nassqs_api")
nassqs_auth(key = nassqs_api)

# ==== LOAD ====================================================================

# Load GSL subbasins
gsl_basin = st_read("Data/Raw/GSL Basin/GSLSubbasins.shp") |>
  filter(Name != "Strawberry") |> 
  st_make_valid() |> 
  st_transform(crs = 26912)

# Load GSL Basin counties
counties = st_read("Data/Raw/Counties/Counties.shp") |> 
  st_make_valid() |> 
  st_transform(crs = 26912) |> 
  st_filter(gsl_basin, .predicate = st_intersects) |> 
  st_drop_geometry() |> 
  filter(!NAME %in% c("CARBON", "DUCHESNE"))

cash_rents_raw = nassqs(
  short_desc = c(
    "RENT, CASH, CROPLAND, IRRIGATED - EXPENSE, MEASURED IN $ / ACRE",
    "RENT, CASH, CROPLAND, NON-IRRIGATED - EXPENSE, MEASURED IN $ / ACRE"
  ),
  state_name = "UTAH",
  county_name = c(counties$NAME),
  freq_desc = "ANNUAL",
  year = c(2017:2024),
  as = "data.frame"
)

# Load GSL Basin fields
fields = st_read("../Jacobs Method/Data/Clean/fields_panel.gpkg") |> 
  filter(year == 2024) |> 
  st_filter(gsl_basin, .predicate = st_intersects)

# Load annual depletion data
load("../Jacobs Method/Data/Clean/depletion_annual.rda")

# ==== CLEAN ===================================================================

# Annual depletion of GSL Basin fields
depletion_base = depletion_annual |>
  filter(
    id %in% fields$id, 
    crop != "Fallow/Idle",
    land_use_group %in% c("Active IR", "SubIRR", NA)
  )

# Expand to all combos of counties and years
combos = expand_grid(
  year = 2017:2024,
  county = c(unique(counties$NAME) |> str_to_title(), "GSL Basin")
)

county_depletion = depletion_base |> 
  group_by(county, year) |> 
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop")

basin_depletion = depletion_base |> 
  group_by(year) |> 
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop") |> 
  mutate(county = "GSL Basin")

depletion = rbind(county_depletion, basin_depletion) |> 
  right_join(combos, by = c("year", "county"))

county_cash_rents = cash_rents_raw |> 
  mutate(year = as.numeric(year), county = str_to_title(county_name)) |> 
  select(county, year, value_type = short_desc, value = Value)

basin_cash_rents = cash_rents_raw |> 
  mutate(year = as.numeric(year)) |> 
  group_by(year, value_type = short_desc) |> 
  summarize(value = mean(Value, na.rm = TRUE), .groups = "drop") |> 
  mutate(county = "GSL Basin")

cash_rents = rbind(county_cash_rents, basin_cash_rents) |> 
  right_join(combos, by = c("year", "county"))

# ==== CALCULATE RENTAL VALUE OF WATER =========================================

rental_value = cash_rents |> 
  left_join(depletion, by = c("year", "county")) |> 
  # Pivot to wide format
  pivot_wider(
    id_cols = c(year, county, depletion_ft),
    names_from = value_type,
    values_from = value
  ) |> 
  select(
    year,
    county,
    irrigated_rent = `RENT, CASH, CROPLAND, IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`,
    nonirrigated_rent = `RENT, CASH, CROPLAND, NON-IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`,
    depletion_ft
  ) |> 
  mutate(
    rental_value = irrigated_rent - nonirrigated_rent,
    rental_value_af = rental_value / depletion_ft
  )

# ==== SAVE ====================================================================

save(rental_value, file = "Data/Clean/rental_value.rda")
