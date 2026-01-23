
library(tidyverse)

# ==== LOAD ====================================================================

load("Data/Clean/nrtw.rda")
load("Data/Clean/rental_value.rda")

# ==== PREP ====================================================================

rental_value_box_cache = rental_value |> 
  filter(county %in% c("BOX ELDER", "CACHE"))
  
# Combine NRTW and rental value in one df
water_value = nrtw |> 
  select(year, value = nrtw_depletion, ) |> 
  mutate(measure = "Northern Utah Alfalfa NRTW") |> 
  rbind(rental_value) |> 
  mutate(measure = factor(measure, levels = c(
    "Northern Utah Alfalfa NRTW",
    "Box Elder Rental Value",
    "Cache Rental Value")))

# ==== PLOT ====================================================================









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
