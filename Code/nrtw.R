
# Net Returns to Water = Gross Revenue - Variables Costs (excluding water costs) / Depletion
# 2021 is last year with alfalfa crop budget data (pg. 82): https://ag.utah.gov/wp-content/uploads/2022/01/UDAF-2021-Annual-Report.pdf
# Can use producer prices paid indices to bring to 2025 dollars

library(tidyverse)
library(sf)
library(readxl)

# ==== LOAD ====================================================================

# Load crop enterprise budget for alfalfa
# # 2021 is latest year available (pg. 80): https://ag.utah.gov/wp-content/uploads/2022/01/UDAF-2021-Annual-Report.pdf
alfalfa_budget = read_xlsx("Data/Raw/alfalfa_budget.xlsx")

# Load monthly alfalfa prices in Utah
# QuickStats: Survey -> Crops -> Field Crops -> Hay -> Price Received -> 
# Hay, Alfalfa - Price Received, Measured in $ / Ton -> Total -> State -> 
# Utah -> 2025-2018 -> Monthly
alfalfa_prices_raw = read_csv("Data/Raw/alfalfa_prices.csv")

# Load yearly alfalfa yields in Utah
# QuickStats: Survey -> Crops -> Field Crops -> Hay -> Yield -> 
# Hay, Alfalfa - Yield, Measured in Tons / Acre -> Total -> State -> Utah ->
# 2025-2018 -> Annual
alfalfa_yields_raw = read_csv("Data/Raw/alfalfa_yields.csv")

# Load PPITW indices
# QuickStats: Survey -> Economics -> Prices Paid -> Fuels; Herbicides;
# Insecticides; Interest; Labor; Potash & Phosphate; PPITW; Repairs ->
# Index for Price Paid, 2011 -> Fuels - Index for Price Paid, 2011; Herbicides -
# Index for Price Paid, 2011; Insecticides - Index for Price Paid, 2011; 
# Interest - Index for Price Paid, 2011; Labor, Wage Rates - Index for Price 
# Paid, 2011; Potash & Phosphate - Index for Price Paid, 2011; PPITW 
# (Commodities, Services, Interest, Taxes & Wage Rate) - Index for Price Paid,
# 2011; Repairs - Index for Price Paid, 2011 -> Total -> National ->
# US Total -> 2025-2018 -> Monthly
ppitw_raw = read_csv("Data/Raw/ppitw.csv")

# Load GSL subbasins
gsl_basin = st_read("Data/Raw/GSL Basin/GSLSubbasins.shp") |> 
  st_make_valid() |> 
  st_transform(crs = 26912) |> 
  filter(Name != "Strawberry")

# Load GSL Basin fields
fields = st_read("../Jacobs Method/Data/Clean/fields_panel.gpkg") |> 
  filter(year == 2024) |> 
  st_filter(gsl_basin, .predicate = st_intersects)

# Load annual depletion data
load("../Jacobs Method/Data/Clean/depletion_annual.rda")

# ==== PREP ====================================================================

# Calculate mean annual PPITW indices from monthly values
indices = ppitw_raw |> 
  group_by(year = Year, commodity = Commodity) |> 
  summarize(index = mean(Value), .groups = "drop") |> 
  pivot_wider(names_from = commodity, values_from = index)

# Extract 2021 index values
indices_2021 = indices |> filter(year == 2021) |> select(-year) |> as.list()

# Expand budget across 2018-2025
budget_expanded = alfalfa_budget |>
  select(-year) |> 
  mutate(ppitw_commodity = str_squish(ppitw_commodity)) |> 
  crossing(year = 2018:2025) |> 
  left_join(indices, by = "year") |> 
  rowwise() |> 
  mutate(
    base_cost_2021 = value,
    index_year = get(ppitw_commodity),
    index_base = indices_2021[[ppitw_commodity]],
    cost_adjusted = base_cost_2021 * (index_year / index_base)
  ) |> 
  ungroup() |> 
  select(year, name, cost_adjusted)

# Calculate total variable costs per year
variable_cost = budget_expanded |> 
  filter(!name %in% c("Irrigation Labor", "Irrigation Water Cost")) |> 
  group_by(year) |> 
  summarize(variable_cost = sum(cost_adjusted, na.rm = TRUE), .groups = "drop")

# Calculate mean annual alfalfa prices
prices = alfalfa_prices_raw |> 
  group_by(year = Year) |> 
  summarize(price = mean(Value, na.rm = TRUE), .groups = "drop")

# Clean annual alfalfa yields data
yields = alfalfa_yields_raw |> 
  select(year = Year, yield = Value)

# Calculate annual gross revenue
revenue = left_join(
  prices,
  yields,
  by = "year",
  relationship = "one-to-one"
) |> 
  mutate(gross_revenue = price * yield)

# Calculate median annual depletion for each year 2018-2024
depletion = depletion_annual |> 
  # Filter to GSL Basin fields growing alfalfa
  filter(id %in% fields$id, crop == "Alfalfa") |> 
  group_by(year) |> 
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop")

# ==== NRTW ====================================================================

# Calculate NRTW for each year
nrtw = revenue |> 
  left_join(variable_cost, by = "year") |> 
  left_join(depletion, by = "year") |>
  mutate(
    depletion_ft = replace_na(depletion_ft, median(depletion$depletion_ft)),
    nrtw = gross_revenue - variable_cost,
    nrtw_depletion = nrtw / depletion_ft
  )

# ==== SAVE ====================================================================

save(nrtw, file = "Data/Clean/nrtw.rda")
