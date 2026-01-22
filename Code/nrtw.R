
# Net Returns to Water = Gross Revenue - Variables Costs (excluding water costs) / Depletion
# 2021 is last year with alfalfa crop budget data (pg. 82): https://ag.utah.gov/wp-content/uploads/2022/01/UDAF-2021-Annual-Report.pdf
# Can use producer prices paid indices to bring to 2025 dollars

library(tidyverse)
library(sf)
library(readxl)

# ==== LOAD ====================================================================

cash_rents_raw = read_csv("Data/Raw/cash_rents.csv") # Cash rents
alfalfa_budget = read_xlsx("Data/Raw/alfalfa_budget.xlsx") # 2021 Alfalfa budget
alfalfa_price_raw = read_csv("Data/Raw/alfalfa_price.csv") # Alfalfa prices
alfalfa_yield_raw = read_csv("Data/Raw/alfalfa_yield.csv") # Alfalfa yields
indices_raw = read_csv("Data/Raw/ppitw.csv") # PPITW indices

# Load GSL subbasins
gsl_basin = st_read("../../Jacobs Method/Data/Raw/GSL Basin/GSLSubbasins.shp") |> 
  select(basin = Name) |> 
  st_make_valid() |> 
  st_transform(crs = 26912)

# Load GSL Basin alfalfa fields
fields = st_read("../../Jacobs Method/Data/Clean/Fields/Utah/fields_panel.gpkg") |> 
  filter(year == 2024, crop == "Alfalfa") |> 
  st_filter(gsl_basin, .predicate = st_intersects)

# Load annual depletion data
load("../../Jacobs Method/Data/Clean/Depletion/Utah/depletion_annual.rda")

# Filter depletioon to GSL Basin fields and 2018-2024
depletion_annual = depletion_annual |> 
  filter(id %in% fields$id, year > 2017, crop != "Fallow/Idle")

# ==== NRTW ====================================================================

# Clean PPITW indices data
indices = indices_raw |> 
  filter(Year != 2017) |> 
  select(year = Year, commodity = Commodity, index = Value) |> 
  mutate(commodity = str_squish(commodity)) |> 
  pivot_wider(names_from = commodity, values_from = index)

# Extract 2021 index values
indices_2021 = indices |> filter(year == 2021) |> select(-year) |> as.list()

# Expand budget across 2019-2025
budget_expanded = alfalfa_budget |>
  select(-year) |> 
  mutate(ppitw_commodity = str_squish(ppitw_commodity)) |> 
  crossing(year = 2018:2024) |> 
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

# Calculate 7-year mean for each variable cost
variable_cost_mean = budget_expanded |> 
  group_by(name) |> 
  summarize(mean_cost = mean(cost_adjusted), .groups = "drop")

# Calculate mean annual alfalfa prices
price = alfalfa_price_raw |> 
  filter(Year != 2017) |> 
  group_by(year = Year) |> 
  summarize(price = mean(Value, na.rm = TRUE), .groups = "drop")

# Clean annual alfalfa yields data
yield = alfalfa_yield_raw |> 
  filter(Year != 2017) |> 
  select(year = Year, yield = Value)

# Calculate annual gross revenue
revenue = left_join(
  price,
  yield,
  by = "year",
  relationship = "one-to-one"
) |> 
  mutate(gross_revenue = price * yield)

# Calculate median annual depletion for each year
depletion = depletion_annual |> 
  group_by(year) |> 
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop")
  
# Calculate NRTW for each year
nrtw = revenue |> 
  left_join(variable_cost, by = "year") |> 
  left_join(depletion, by = "year") |> 
  mutate(depletion_ft = replace_na(depletion_ft, 1.757468)) |> 
  mutate(
    nrtw = gross_revenue - variable_cost,
    nrtw_depletion = nrtw / depletion_ft
  )

mean_revenue = mean(nrtw$gross_revenue)
mean_costs = mean(nrtw$variable_cost)
median_depletion = median(depletion_annual$depletion_ft, na.rm = TRUE)

mean_nrtw = (mean_revenue - mean_costs) / median_depletion

# ==== RENTAL VALUE OF WATER ===================================================

county_depletion = depletion_annual |> 
  filter(county %in% c("Cache", "Box Elder")) |> 
  group_by(county, year) |> 
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop")

cash_rents = cash_rents_raw |> 
  select(
    year = Year,
    county = County,
    data_item = `Data Item`,
    value = Value
  ) |> 
  pivot_wider(
    id_cols = c(year, county),
    names_from = data_item,
    values_from = value
  ) |> 
  # Rename pivoted columns
  rename(
    irrigated_rent = `RENT, CASH, CROPLAND, IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`,
    nonirrigated_rent = `RENT, CASH, CROPLAND, NON-IRRIGATED - EXPENSE, MEASURED IN $ / ACRE`
  ) |> 
  mutate(county = str_to_title(county)) |> 
  left_join(county_depletion, by = c("county", "year")) |> 
  # Calculate rental value of water in ag
  mutate(
    value = (irrigated_rent - nonirrigated_rent) / depletion_ft,
    measure = case_when(
      county == "Cache" ~ "Cache Rental Value",
      county == "Box Elder" ~ "Box Elder Rental Value"
    )
  ) |> 
  select(year, value, measure) |> 
  filter(year != 2024)

# ==== PLOT ====================================================================

# Combine NRTW and rental value in one df
water_value = nrtw |> 
  select(year, value = nrtw_depletion, ) |> 
  mutate(measure = "Northern Utah Alfalfa NRTW") |> 
  rbind(cash_rents) |> 
  mutate(measure = factor(measure, levels = c(
    "Northern Utah Alfalfa NRTW",
    "Box Elder Rental Value",
    "Cache Rental Value")))
  
water_value_plot = ggplot(water_value, aes(x = year, y = value, color = measure)) +
  geom_line(size = 0.8) +
  geom_point(size = 0) +
  geom_label(
    aes(
      label = scales::dollar(round(value, 2))
      #vjust = vjust_val
    ),
    size = 5,
    color = "black",
    fill = "white",
    #label.size = 0
  ) +
  scale_y_continuous(
    limits = c(0, 500),
    breaks = seq(0, 500, 100),
    labels = scales::dollar_format(accuracy = 1),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_x_continuous(breaks = unique(nrtw$year)) +
  scale_color_manual(
    name = "Method",
    values = c(
      "Northern Utah Alfalfa NRTW" = "#0072B2",
      "Box Elder Rental Value" = "#D55E00",
      "Cache Rental Value" = "#009E73"
    )
  ) +
  labs(
    title = "Irrigation Water Value",
    x = "Year",
    y = "Value ($/AF)",
    color = "Method"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 17),
    axis.title = element_text(size = 15),
    axis.text.x = element_text(size = 15, color = "black"),
    axis.text.y = element_text(size = 15, color = "black"),
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(size = 15)
  )
water_value_plot

# Save plot
ggsave(
  "water_value_plot.png", 
  plot = water_value_plot,
  dpi = 500,
  width = 16.5,
  height = 10.3,
  bg = "white"
)
