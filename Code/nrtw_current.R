
library(tidyverse)
library(sf)
library(rnassqs)
library(readxl)
library(extrafont)
loadfonts()

# NASS QuickStats API key
nassqs_api = readLines("Data/Raw/nassqs_api")
nassqs_auth(key = nassqs_api)

# ==== LOAD ====================================================================

alfalfa_costs = read_xlsx("Data/Raw/alfalfa_costs.xlsx") |> 
  mutate(across(where(is.character), str_squish)) |> 
  select(county, crop, category, name, unit, ppi_item, base_year = year, value_base = value)

alfalfa_prices = nassqs(
  short_desc = "HAY, ALFALFA - PRICE RECEIVED, MEASURED IN $ / TON",
  location_desc = "UTAH",
  freq_desc = "MONTHLY",
  year = c(2011:2024),
  as = "data.frame"
) |> 
  group_by(year) |>
  summarize(price = mean(Value), .groups = "drop") |> 
  mutate(year = as.numeric(year))

alfalfa_yields = nassqs(
  short_desc = "HAY, ALFALFA - YIELD, MEASURED IN TONS / ACRE",
  location_desc = "UTAH",
  freq_desc = "ANNUAL",
  year = c(2011:2024),
  reference_period_desc = "YEAR",
  as = "data.frame"
) |> 
  select(year, yield = Value) |> 
  mutate(year = as.numeric(year))

ppi = nassqs(
  short_desc = c(
    "AG SERVICES - INDEX FOR PRICE PAID, 2011",
    "FUELS - INDEX FOR PRICE PAID, 2011",
    "HERBICIDES - INDEX FOR PRICE PAID, 2011",
    "INSECTICIDES - INDEX FOR PRICE PAID, 2011",
    "INTEREST - INDEX FOR PRICE PAID, 2011",
    "LABOR, WAGE RATES - INDEX FOR PRICE PAID, 2011",
    "PITW, (PRODUCTION ITEMS, INTEREST TAXES & WAGE RATES) - INDEX FOR PRICE PAID, 2011",
    "POTASH & PHOSPHATE - INDEX FOR PRICE PAID, 2011",
    "PRODUCTION ITEMS - INDEX FOR PRICE PAID, 2011",
    "REPAIRS - INDEX FOR PRICE PAID, 2011"
  ),
  freq_desc = "ANNUAL",
  year = c(2011:2024),
  reference_period_desc = "YEAR",
  as = "data.frame"
) |> 
  select(year, ppi_item = short_desc, index = Value) |> 
  mutate(year = as.numeric(year))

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

# Filter depletion to GSL Basin alfalfa fields
depletion = depletion_annual |> 
  filter(
    id %in% fields$id, 
    crop == "Alfalfa",
    land_use_group %in% c("Active IR", "SubIRR", NA)
  )

# ==== PREP ====================================================================

# Expand to county x year, inflate nominal costs to each year using PPI ratio
costs_panel =
  expand_grid(
    county = unique(alfalfa_costs$county),
    year = 2011:2024
  ) |>
  left_join(alfalfa_costs, by = "county") |>
  left_join(ppi |> rename(index_t = index), by = c("year", "ppi_item")) |>
  left_join(ppi |> rename(index_base = index), by = c("base_year" = "year", "ppi_item")) |>
  mutate(value = value_base * (index_t / index_base))

# Final panel (cost item rows)
alfalfa_panel = costs_panel |>
  left_join(alfalfa_prices, by = "year") |>
  left_join(alfalfa_yields, by = "year") |>
  mutate(gross_revenue = price * yield)

net_returns_panel = alfalfa_panel |>
  filter(category == "Variable Cost", name != "Irrigation Water Cost") |>
  group_by(county, year) |>
  summarise(
    price = first(price),
    yield = first(yield),
    gross_revenue = first(gross_revenue),
    variable_cost = sum(value, na.rm = TRUE),
    .groups = "drop"
  )

# ==== DEPLETION ===============================================================

depletion_northern_utah = depletion |> 
  group_by(year) |> 
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop") |> 
  mutate(county = "Northern Utah")

depletion_box_elder = depletion_annual |> 
  filter(
    county == "Box Elder",
    id %in% fields$id, 
    crop == "Alfalfa",
    land_use_group %in% c("Active IR", "SubIRR", NA)
  ) |> 
  group_by(year, county) |> 
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop")

depletion_cache = depletion_annual |> 
  filter(
    county == "Cache",
    id %in% fields$id, 
    crop == "Alfalfa",
    land_use_group %in% c("Active IR", "SubIRR", NA)
  ) |> 
  group_by(year, county) |> 
  summarize(depletion_ft = median(depletion_ft, na.rm = TRUE), .groups = "drop")

depletion_medians = rbind(depletion_northern_utah, depletion_box_elder, depletion_cache)

# ==== NRTW ====================================================================

nrtw = net_returns_panel |> 
  filter(year %in% 2017:2024) |> 
  left_join(depletion_medians, by = c("year", "county")) |> 
  mutate(nrtw = gross_revenue - variable_cost, nrtw_af = nrtw / depletion_ft) |> 
  relocate(year, .before = county)

nrtw_plot = ggplot(nrtw, aes(x = year, y = nrtw_af, color = county)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 0) +
  # geom_label(
  #   aes(
  #     label = scales::dollar(round(nrtw_af, 2))
  #     #vjust = vjust_val
  #   ),
  #   size = 5,
  #   color = "black",
  #   fill = "white",
  #   #label.size = 0
  # ) +
  scale_y_continuous(
    limits = c(0, max(nrtw$nrtw_af)),
    breaks = seq(0, 500, 100),
    labels = scales::dollar_format(accuracy = 1),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_x_continuous(breaks = unique(nrtw$year)) +
  scale_color_manual(
    name = "County",
    values = c(
      "Northern Utah" = "#0072B2",
      "Box Elder" = "#D55E00",
      "Cache" = "#009E73"
    )
  ) +
  labs(
    title = "Figure 1: Value of Water in Alfalfa Production",
    x = "Year",
    y = "Value ($/AF)",
    color = "Method"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 22),
    axis.title = element_text(size = 18),
    axis.text.x = element_text(size = 18, color = "black"),
    axis.text.y = element_text(size = 18, color = "black"),
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(size = 18),
    text = element_text(color = "black", family = "Lato"),
  )
nrtw_plot

# Save plot
ggsave(
  "Figures/nrtw_plot.png", 
  plot = nrtw_plot,
  dpi = 500,
  width = 16.5,
  height = 10.3,
  bg = "white"
)
