# Inputs for the component analysis: Eurostat price components and solar capacity by plant size, Ember annual generation
source("R/15_retail_download.R")

# electricity price components (annual, 2017 on): household band DC, non-household band ID
get_c <- function(ds, band) eurostat_get(ds, paste0("nrg_cons=", band, "&currency=EUR&sinceTimePeriod=2017"))
comp <- bind_rows(get_c("nrg_pc_204_c", "KWH2500-4999") |> mutate(sector = "Household"),
                  get_c("nrg_pc_205_c", "MWH2000-19999") |> mutate(sector = "Industry"))
write_csv(comp, "data/retail/price_components.csv")

# solar capacity by plant size, 2024
pv <- eurostat_get("nrg_inf_epcrw", "plant_tec=CAP_NET_ELC&time=2024&siec=RA420KW_LT30&siec=RA420KW30-1000&siec=RA420MW_GT1")
write_csv(pv, "data/retail/solar_capacity_by_size.csv")

dir.create("data/annual", showWarnings = FALSE)
options(timeout = 600)
download.file("https://files.ember-energy.org/public-downloads/generation/outputs/release_generation_yearly_global.csv",
              "data/annual/generation_yearly.csv", mode = "wb", quiet = TRUE)
