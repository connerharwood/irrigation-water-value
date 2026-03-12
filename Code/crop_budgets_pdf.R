
library(tidyverse)
library(tabulapdf)
library(writexl)

# ==== EXTRACT TABLES ==========================================================

# Extract Box Elder County alfalfa operating costs
boxelder_alfalfa_2011 = extract_tables("Data/Raw/Crop Budgets/boxelder_2011.pdf", pages = 4) |> 
  as.data.frame() |> 
  select(operating_cost = GROSS.INCOME, value = ...9) |> 
  slice(4:14) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9.]+$"),
    value = parse_number(value),
    year = 2011,
    county = "Box Elder"
  )

# Extract Cache County alfalfa operating costs
cache_alfalfa_2011 = extract_tables("Data/Raw/Crop Budgets/cache_2011.pdf", pages = 4) |> 
  as.data.frame() |> 
  select(operating_cost = GROSS.INCOME, value = ...9) |> 
  slice(4:14) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9.]+$"),
    year = 2011,
    county = "Cache"
  )

# Extract Davis County alfalfa operating costs
davis_alfalfa_2012 = extract_tables("Data/Raw/Crop Budgets/davis_2012.pdf", pages = 4) |> 
  as.data.frame() |> 
  select(operating_cost = GROSS.INCOME, value = ...8) |> 
  slice(4:14) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9.]+$"),
    value = parse_number(value),
    year = 2012,
    county = "Davis"
  )

# Extract Juab County alfalfa operating costs
juab_alfalfa_2011 = extract_tables("Data/Raw/Crop Budgets/juab_2011.pdf", pages = 4) |> 
  as.data.frame() |> 
  select(operating_cost = GROSS.INCOME, value = ...9) |> 
  slice(4:14) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9.]+$"),
    year = 2011,
    county = "Juab"
  )

# Extract Morgan County alfalfa operating costs
morgan_alfalfa_2011 = extract_tables("Data/Raw/Crop Budgets/morgan_2011.pdf", pages = 4) |> 
  as.data.frame() |> 
  select(operating_cost = GROSS.INCOME, value = ...9) |> 
  slice(4:14) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9.]+$"),
    value = parse_number(value),
    year = 2011,
    county = "Morgan"
  )

# Extract Rich County alfalfa operating costs
rich_alfalfa_2006 = extract_tables("Data/Raw/Crop Budgets/rich_2006.pdf", pages = 1) |> 
  as.data.frame() |> 
  select(operating_cost = Economics, value = Modify.Colored.Columns) |> 
  slice(9:22) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9].*"),
    value = str_extract_all(value, "[0-9.]+") |> 
      map_chr(~ tail(.x, 1)) |> as.numeric(),
    year = 2006,
    county = "Rich",
    operating_cost = case_when(
      operating_cost == "Phosphate (11-52-0)" ~ "Phosphate",
      TRUE ~ operating_cost
    )
  )

# Extract Salt Lake County alfalfa operating costs
saltlake_alfalfa_2006 = extract_tables("Data/Raw/Crop Budgets/saltlake_2006.pdf", pages = 1) |> 
  as.data.frame() |> 
  select(operating_cost = Economics, value = Modify.Colored.Columns) |> 
  slice(9:25) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9].*"),
    value = str_extract_all(value, "[0-9.]+") |> 
      map_chr(~ tail(.x, 1)) |> as.numeric(),
    year = 2006,
    county = "Salt Lake",
    operating_cost = case_when(
      operating_cost == "Phosphate (11-52-0)" ~ "Phosphate",
      TRUE ~ operating_cost
    )
  )

# Extract Sanpete County alfalfa operating costs
sanpete_alfalfa_2006 = extract_tables("Data/Raw/Crop Budgets/sanpete_2006.pdf", pages = 1) |> 
  as.data.frame() |> 
  select(operating_cost = Economics.Modify.Colored.Columns) |> 
  slice(9:26) |> 
  mutate(
    value = str_extract_all(operating_cost, "\\$[0-9,]+\\.?[0-9]*") |>
      map_chr(\(x) if (length(x) == 0) NA_character_ else tail(x, 1)) |>
      readr::parse_number(),
    operating_cost = str_remove(operating_cost, "\\s*\\$.*"),
    operating_cost = str_remove(operating_cost, "\\s+[0-9]+\\.?[0-9]*\\s+.*$"),
    operating_cost = str_squish(operating_cost),
    operating_cost = case_when(
      operating_cost == "Phosphate (11-52-0)" ~ "Phosphate",
      operating_cost == "Crop insurance (75% Yield, 100% Price)" ~ "Crop insurance",
      operating_cost == "Interest on operating capital 7.61%" ~ "Interest on operating capital",
      TRUE ~ operating_cost
    ),
    year = 2006,
    county = "Sanpete"
  )

# Extract Summit County alfalfa operating costs
summit_alfalfa_2011 = extract_tables("Data/Raw/Crop Budgets/summit_2011.pdf", pages = 4) |> 
  as.data.frame() |> 
  select(operating_cost = GROSS.INCOME, value = ...9) |> 
  slice(4:16) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9.]+$"),
    value = parse_number(value),
    year = 2011,
    county = "Summit"
  )

# Extract Tooele County alfalfa operating costs
tooele_alfalfa_2006 = extract_tables("Data/Raw/Crop Budgets/tooele_2006.pdf", pages = 1) |> 
  as.data.frame() |> 
  select(operating_cost = Economics, value = Modify.Colored.Columns) |> 
  slice(9:26) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9].*"),
    value = str_extract_all(value, "[0-9.]+") |> 
      map_chr(~ tail(.x, 1)) |> as.numeric(),
    year = 2006,
    county = "Tooele",
    operating_cost = case_when(
      operating_cost == "Phosphate (11-50-2)" ~ "Phosphate",
      operating_cost == "Crop insurance (75% Yield," ~ "Crop Insurance",
      TRUE ~ operating_cost
    )
  )

# Extract Utah County alfalfa operating costs
utah_alfalfa_2006 = extract_tables("Data/Raw/Crop Budgets/utah_2006.pdf", pages = 1) |> 
  as.data.frame() |> 
  select(operating_cost = Economics, value = Modify.Colored.Columns) |> 
  slice(9:27) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9].*"),
    value = str_extract_all(value, "[0-9.]+") |> 
      map_chr(~ tail(.x, 1)) |> as.numeric(),
    year = 2006,
    county = "Utah",
    operating_cost = case_when(
      operating_cost == "Phosphate (11-52-0)" ~ "Phosphate",
      operating_cost == "Potash (0-0-60)" ~ "Potash",
      operating_cost == "Crop insurance (75% Yield," ~ "Crop insurance",
      TRUE ~ operating_cost
    )
  )

# Extract Weber County alfalfa operating costs
weber_alfalfa_2011 = extract_tables("Data/Raw/Crop Budgets/weber_2011.pdf", pages = 4) |> 
  as.data.frame() |> 
  select(operating_cost = GROSS.INCOME, value = ...9) |> 
  slice(4:14) |> 
  mutate(
    operating_cost = operating_cost |> str_squish() |> str_remove("\\s+[0-9.]+$"),
    value = parse_number(value),
    year = 2011,
    county = "Weber"
  )

# ==== COMBINE AND SAVE ========================================================

alfalfa_costs = rbind(
  boxelder_alfalfa_2011,
  cache_alfalfa_2011,
  davis_alfalfa_2012,
  juab_alfalfa_2011,
  morgan_alfalfa_2011,
  rich_alfalfa_2006,
  saltlake_alfalfa_2006,
  sanpete_alfalfa_2006,
  summit_alfalfa_2011,
  tooele_alfalfa_2006,
  utah_alfalfa_2006,
  weber_alfalfa_2011
) |> 
  select(county, year, operating_cost, value) |> 
  mutate(
    operating_cost = str_to_title(operating_cost),
    operating_cost = case_when(
      operating_cost == "Custom Chemical App" ~ "Custom Chemical Application",
      TRUE ~ operating_cost
    )
  )

# ==== SAVE ====================================================================

write_xlsx(alfalfa_costs, "Data/Raw/alfalfa_costs2.xlsx")

read = read_xlsx("Data/Raw/alfalfa_costs2.xlsx", sheet = "operating_costs")

cats = read |> distinct(operating_cost) |> 
  arrange(operating_cost)
write_xlsx(cats, "categories.xlsx")
