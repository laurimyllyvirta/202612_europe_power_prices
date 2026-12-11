# Downloads the public input data into data/ (not kept in the repository)
for (d in c("data/daily", "data/ttf", "data/fx", "data/co2")) dir.create(d, recursive = TRUE, showWarnings = FALSE)
options(timeout = 600)
get <- function(url, file) download.file(url, file, mode = "wb", quiet = TRUE)
ember <- "https://files.ember-energy.org/public-downloads/"
get(paste0(ember, "price/outputs/european_wholesale_electricity_price_data_monthly.csv"), "data/prices_monthly.csv")
get(paste0(ember, "price/outputs/european_wholesale_electricity_price_data_daily.csv"), "data/daily/prices_daily.csv")
get(paste0(ember, "generation/outputs/release_generation_monthly_global.csv"), "data/generation_monthly.csv")
get("https://fred.stlouisfed.org/graph/fredgraph.csv?id=PNGASEUUSDM", "data/ttf/fred_PNGASEUUSDM.csv")
get("https://data-api.ecb.europa.eu/service/data/EXR/M.USD.EUR.SP00.A?format=csvdata&startPeriod=2015-01", "data/fx/eurusd.csv")
get(paste0("https://energy-api.instrat.pl/api/prices/co2?date_from=01-01-2015T00:00:00Z&date_to=",
           format(Sys.Date(), "%d-%m-%Y"), "T23:00:00Z&all=1"), "data/co2/instrat.json")
