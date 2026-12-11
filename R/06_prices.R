suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
co2 <- fromJSON("data/co2/instrat.json") |> as_tibble() |> mutate(date = as.Date(substr(date, 1, 10)))
fx <- read_csv("data/fx/eurusd.csv", show_col_types = FALSE) |>
  transmute(date = as.Date(paste0(TIME_PERIOD, "-01")), usd_per_eur = OBS_VALUE)
ttf <- read_csv("data/ttf/fred_PNGASEUUSDM.csv", show_col_types = FALSE) |>
  transmute(date = observation_date, usd_mwh = PNGASEUUSDM * 3.412142)   # USD/MMBtu -> USD/MWh
# The FRED/IMF series ended in October 2026 when this was run; November 2026 is the
# monthly average of Yahoo Finance TTF=F settlements (USD/MWh), used only if FRED lacks it
ttf <- bind_rows(ttf, filter(tibble(date = as.Date("2026-11-01"), usd_mwh = 96.847845892615), date > max(ttf$date)))
prices_fuel <- ttf |> inner_join(fx, by = "date") |> mutate(ttf = usd_mwh / usd_per_eur) |> select(date, ttf) |>
  inner_join(co2 |> filter(indeks == "t3pa") |> group_by(date = floor_date(date, "month")) |>
               summarise(co2 = mean(price)), by = "date")
write_csv(prices_fuel, "data/fuel_prices_monthly.csv")
