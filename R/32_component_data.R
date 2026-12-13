# Data and estimator shared by the price component regressions:
#   change in component 2019-2025 (EUR/MWh) = share of source in the country's price zone in 2025 + starting price
#                                             + change in ln(demand), standard errors clustered by zone
source("R/10_zones.R")
suppressPackageStartupMessages({library(countrycode); library(rcrea)})
if (!"Source Sans Pro" %in% sysfonts::font_families())
  sysfonts::font_add_google("Source Sans 3", family = "Source Sans Pro", regular.wt = 400, bold.wt = 700)
pal <- unname(crea_palettes$CREA)
iso <- function(x) suppressWarnings(countrycode(x, "iso2c", "iso3c", custom_match = c(EL = "GRC", UK = "GBR", XK = "XKX")))
zmap <- zone_names(zonings$main) |> left_join(distinct(base, country, iso3), by = "country") |> select(zone, iso3)
srcs <- c("Wind", "Solar", "Nuclear", "Hydro"); groups <- c("Wind + solar", "Nuclear + hydro")
comps <- c("Total", "Energy and supply", "Network costs", "Renewable levies", "Other taxes and levies", "VAT")

# ---- generation mix of each price zone
ember <- read_csv("data/annual/generation_yearly.csv", guess_max = 1e6, show_col_types = FALSE) |> filter(`Area type` == "Country or economy")
mix <- ember |> filter(`Electricity source` %in% c(srcs, "Gas", "Clean", "Total generation", "Demand"), Year %in% c(2019, 2025)) |>
  select(iso3 = `ISO 3 code`, year = Year, source = `Electricity source`, twh = `Generation (TWh)`) |>
  pivot_wider(names_from = source, values_from = twh, values_fill = 0)
mix <- zmap |> inner_join(mix, by = "iso3", relationship = "many-to-many") |> group_by(zone, year) |>
  summarise(across(c(all_of(srcs), Gas, Clean, `Total generation`, Demand), sum), .groups = "drop")
demand <- mix |> select(zone, year, Demand) |> pivot_wider(names_from = year, values_from = Demand, names_prefix = "y") |>
  transmute(zone, dD = log(y2025) - log(y2019))
sh <- mix |> filter(year == 2025) |> mutate(across(c(all_of(srcs), Gas, Clean), ~ 100 * .x / `Total generation`),
                                           `Wind + solar` = Wind + Solar, `Nuclear + hydro` = Nuclear + Hydro) |>
  rename(clean = Clean) |> select(zone, all_of(c(srcs, groups)), Gas, clean)

# ---- price components by country, EUR/MWh
z <- \(v) coalesce(v, 0)
comp <- read_csv("data/retail/price_components.csv", show_col_types = FALSE) |>
  filter(time %in% c(2019, 2025)) |> select(sector, geo, year = time, nrg_prc, value) |> pivot_wider(names_from = nrg_prc, values_from = value) |>
  mutate(iso3 = iso(geo)) |> filter(!is.na(iso3), !is.na(NRG_SUP), !is.na(NETC), !is.na(TAX_FEE_LEV_CHRG), NRG_SUP > 0) |>
  mutate(tax = TAX_FEE_LEV_CHRG - z(VAT) * (sector == "Industry"),    # industry recovers VAT: remove it before VAT is zeroed
         VAT = ifelse(sector == "Industry", 0, z(VAT)), rnw = z(TAX_RNW) - z(TAX_RNW_ALLOW)) |>
  transmute(sector, iso3, year, `Energy and supply` = NRG_SUP, `Network costs` = NETC, `Renewable levies` = rnw,
            `Other taxes and levies` = tax - VAT - rnw, VAT, Total = NRG_SUP + NETC + tax) |>
  pivot_longer(-c(sector, iso3, year), names_to = "component", values_to = "p") |> mutate(p = 1000 * p) |>
  filter(!(sector == "Industry" & component == "VAT")) |>
  pivot_wider(names_from = year, values_from = p, names_prefix = "y") |> drop_na()
tot <- comp |> filter(component == "Total") |> select(sector, iso3, total0 = y2019)
# EU-27, Norway and Serbia, where data are available
eu <- c("AUT","BEL","BGR","HRV","CYP","CZE","DNK","EST","FIN","FRA","DEU","GRC","HUN","IRL","ITA","LVA","LTU","LUX","MLT","NLD","POL","PRT","ROU","SVK","SVN","ESP","SWE")
comp <- filter(comp, iso3 %in% c(eu, "NOR", "SRB"), iso3 %in% zmap$iso3)
d <- comp |> inner_join(tot, by = c("sector", "iso3")) |> inner_join(zmap, by = "iso3") |>
  inner_join(demand, by = "zone") |> inner_join(sh, by = "zone") |> mutate(dp = y2025 - y2019)

# the variables in vars enter one model together, with the controls in ctl and the change in ln(demand)
fit_terms <- function(dat, vars, ctl) {
  m <- lm(reformulate(c(sprintf("`%s`", vars), ctl, "dD"), "dp"), dat)
  X <- model.matrix(m); u <- resid(m); S <- rowsum(X * u, dat$zone); G <- nrow(S); N <- nrow(X); K <- ncol(X)
  B <- chol2inv(qr.R(qr(X))); V <- B %*% (crossprod(S) * G / (G - 1) * (N - 1) / (N - K)) %*% B
  i <- match(vars, gsub("`", "", names(coef(m)))); b <- coef(m)[i]; se <- suppressWarnings(sqrt(diag(V)))[i]; q <- qt(.975, G - 1)
  tibble(share = vars, effect = 10 * b, lo = 10 * (b - q * se), hi = 10 * (b + q * se), p = 2 * pt(-abs(b / se), G - 1), n = N)
}
