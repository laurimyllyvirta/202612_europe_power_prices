# Retail electricity prices from Eurostat (public dissemination API)
suppressPackageStartupMessages({library(tidyverse); library(jsonlite)})
dir.create("data/retail", recursive = TRUE, showWarnings = FALSE)
base <- "https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/"

# decode SDMX-JSON: values are indexed in row-major order over the dimensions
eurostat_get <- function(dataset, query) {
  j <- fromJSON(paste0(base, dataset, "?format=JSON&lang=EN&", query), simplifyVector = FALSE)
  ids <- unlist(j$id); sizes <- unlist(j$size)
  pos <- map(ids, \(d) { ix <- unlist(j$dimension[[d]]$category$index); names(ix)[order(ix)] })
  keys <- as.integer(names(j$value)); vals <- unlist(j$value)
  out <- map2(seq_along(ids), ids, \(i, d) {
    stride <- prod(sizes[-seq_len(i)]); pos[[i]][(keys %/% stride) %% sizes[i] + 1] }) |> set_names(ids)
  as_tibble(out) |> mutate(value = vals)
}

# household electricity prices, half-yearly, band DC (2,500 to 4,999 kWh/yr)
hh <- map_dfr(c("X_TAX", "I_TAX"), \(tx) eurostat_get("nrg_pc_204",
  paste0("siec=E7000&nrg_cons=KWH2500-4999&unit=KWH&tax=", tx, "&currency=EUR&sinceTimePeriod=2007-S1")))
# non-household electricity prices, half-yearly, band ID (2,000 to 19,999 MWh/yr)
ind <- map_dfr(c("X_TAX", "I_TAX"), \(tx) eurostat_get("nrg_pc_205",
  paste0("siec=E7000&nrg_cons=MWH2000-19999&unit=KWH&tax=", tx, "&currency=EUR&sinceTimePeriod=2007-S1")))
# household electricity consumer price index, monthly (2015 = 100)
hicp <- eurostat_get("prc_hicp_minr", "unit=I15&coicop18=CP0451&sinceTimePeriod=2007-01")
write_csv(hh, "data/retail/household_halfyearly.csv"); write_csv(ind, "data/retail/industry_halfyearly.csv")
write_csv(hicp, "data/retail/household_hicp_monthly.csv")
