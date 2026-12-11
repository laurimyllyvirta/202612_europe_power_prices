suppressPackageStartupMessages(library(tidyverse))
prices <- read_csv("data/prices_monthly.csv", show_col_types = FALSE) |>
  rename(country = Country, iso3 = `ISO3 Code`, date = Date, price = `Price (EUR/MWhe)`)
gen_raw <- read_csv("data/generation_monthly.csv", guess_max = 1e6, show_col_types = FALSE) |>
  filter(`Area type` == "Country or economy", `ISO 3 code` %in% prices$iso3)
gen <- gen_raw |>
  filter(`Electricity source` %in% c("Wind", "Solar", "Nuclear", "Hydro", "Gas")) |>
  select(iso3 = `ISO 3 code`, date = Date, source = `Electricity source`, share = `Share of generation (%)`) |>
  pivot_wider(names_from = source, values_from = share)
d <- inner_join(prices, gen, by = c("iso3", "date")) |>
  mutate(country = factor(country), month = factor(date))
# a missing share means the source is not reported (reported sources sum to ~100%)
d <- d |> mutate(across(c(Wind, Solar, Nuclear, Hydro, Gas), ~replace_na(.x, 0)))
# generation as % of demand, to allow for imports/exports
dem <- gen_raw |> filter(`Electricity source` %in% c("Demand", "Total generation")) |>
  select(iso3 = `ISO 3 code`, date = Date, source = `Electricity source`, twh = `Generation (TWh)`) |>
  pivot_wider(names_from = source, values_from = twh)
d <- d |> left_join(dem, by = c("iso3", "date")) |> mutate(gen_to_demand = `Total generation` / Demand)
