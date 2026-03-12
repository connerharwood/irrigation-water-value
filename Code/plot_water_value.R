
library(tidyverse)

# ==== LOAD ====================================================================

load("Data/Clean/alfalfa_nrtw.rda")
load("Data/Clean/rental_value.rda")

# ==== PREP ====================================================================

rental_value_box_cache = rental_value |> 
  filter(county %in% c("Box Elder", "Cache", "GSL Basin")) |> 
  mutate(measure = case_when(
    county == "Box Elder" ~ "Box Elder Rental Value",
    county == "Cache" ~ "Cache Rental Value",
    county == "GSL Basin" ~ "GSL Basin Rental Value"
  )) |> 
  select(year, measure, value = rental_value_af)
  
# Combine NRTW and rental value in one df
water_value = nrtw |> 
  filter(county %in% c("Box Elder", "Cache", "Northern Utah")) |> 
  mutate(measure = case_when(
    county == "Box Elder" ~ "Box Elder Alfalfa NRTW",
    county == "Cache" ~ "Cache Alfalfa NRTW",
    county == "Northern Utah" ~ "Northern Utah Alfalfa NRTW"
  )) |> 
  select(year, measure, value = nrtw_af) |> 
  rbind(rental_value_box_cache) |> 
  mutate(measure = factor(measure, levels = c(
    "Northern Utah Alfalfa NRTW",
    "Box Elder Alfalfa NRTW",
    "Cache Alfalfa NRTW",
    "GSL Basin Rental Value",
    "Box Elder Rental Value",
    "Cache Rental Value"
  )))

# ==== PLOT ====================================================================

water_value_plot = ggplot(water_value, aes(x = year, y = value, color = measure)) +
  geom_line(size = 0.8) +
  geom_point(size = 0) +
  # geom_label(
  #   aes(
  #     label = scales::dollar(round(value, 2))
  #     #vjust = vjust_val
  #   ),
  #   size = 5,
  #   color = "black",
  #   fill = "white",
  #   #label.size = 0
  # ) +
  scale_y_continuous(
    limits = c(0, max(water_value$value, na.rm = TRUE)),
    breaks = seq(0, 500, 100),
    labels = scales::dollar_format(accuracy = 1),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_x_continuous(breaks = unique(nrtw$year)) +
  # scale_color_manual(
  #   name = "Method",
  #   values = c(
  #     "Northern Utah Alfalfa NRTW" = "#0072B2",
  #     "Box Elder Rental Value" = "#D55E00",
  #     "Cache Rental Value" = "#009E73"
  #   )
  # ) +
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
  "Figures/water_value_plot.png", 
  plot = water_value_plot,
  dpi = 500,
  width = 16.5,
  height = 10.3,
  bg = "white"
)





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
    limits = c(0, max(nrtw$nrtw_af, na.rm = TRUE)),
    breaks = seq(0, 900, 100),
    labels = scales::dollar_format(accuracy = 1),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_x_continuous(breaks = unique(nrtw$year)) +
  # scale_color_manual(
  #   name = "County",
  #   values = c(
  #     "Northern Utah" = "#0072B2",
  #     "Box Elder" = "#D55E00",
  #     "Cache" = "#009E73"
  #   )
  # ) +
  # labs(
  #   title = "Figure 1: Value of Water in Alfalfa Production",
  #   x = "Year",
  #   y = "Value ($/AF)",
  #   color = "Method"
  # ) +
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
