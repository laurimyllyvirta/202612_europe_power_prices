source("R/07_interactions.R")   # country-level data d, fit(), lc(), mk()
source("R/09_linkage.R")        # daily price matrix M, change_cor(), groups_at()
zonings <- list(
  countries = split(unique(as.character(d$country)), unique(as.character(d$country))),
  main      = groups_at(change_cor("2023-01-01"), .90, "complete"),  # every pair in a zone >= 0.90 since 2023
  broad     = groups_at(change_cor("2023-01-01"), .80, "complete"),
  full_period = groups_at(change_cor("2015-01-01"), .90, "complete"))
zone_names <- function(z) tibble(zone = map_chr(z, \(x) paste(sort(x), collapse = " + ")), country = z) |> unnest(country)
write_csv(bind_rows(map(zonings[-1], zone_names), .id = "grouping"), "output/price_zones.csv")

sources <- c("Wind", "Solar", "Nuclear", "Hydro", "Gas", "Clean", "Coal", "Total generation", "Demand")
twh <- gen_raw |> filter(`Electricity source` %in% sources) |>
  select(iso3 = `ISO 3 code`, date = Date, source = `Electricity source`, v = `Generation (TWh)`) |>
  pivot_wider(names_from = source, values_from = v, values_fill = 0) |>
  rename_with(~ paste0(.x, "_twh"), all_of(sources))
base <- d |> mutate(country = as.character(country)) |>
  select(country, iso3, date, price, month, ttf, co2) |> inner_join(twh, by = c("iso3", "date"))

# demand-weighted price; shares from summed generation
aggregate_zones <- function(z) {
  base |> inner_join(zone_names(z), by = "country") |>
    group_by(zone, date, month, ttf, co2) |>
    summarise(price = weighted.mean(price, Demand_twh), across(ends_with("_twh"), sum),
              members = n(), .groups = "drop") |>
    mutate(across(all_of(paste0(setdiff(sources, c("Total generation", "Demand")), "_twh")),
                  ~ 100 * .x / `Total generation_twh`, .names = "{sub('_twh', '', .col)}"),
           logD = log(Demand_twh), country = factor(zone))
}
run <- function(dz) {
  list(clean_month_only = fit(price ~ Clean + country + month, dz),
       clean_noint = fit(mk("Clean", int = FALSE), dz), clean_int = fit(mk("Clean"), dz),
       clean_month = fit(mk("Clean", month = TRUE), dz),
       five_month_only = fit(reformulate(c(five, "country", "month"), "price"), dz),
       five_noint = fit(mk(five, int = FALSE), dz), five_int = fit(mk(five), dz))
}
zdata <- map(zonings, aggregate_zones)
zfits <- map(zdata, run)

env <- tribble(~env, ~ttf_p, ~co2_p, "2019", 13.5, 25, "2022", 123, 80, "2026", 53, 80)
summ <- imap_dfr(zfits, \(m, g) {
  base_info <- tibble(grouping = g, zones = n_distinct(zdata[[g]]$zone), n = nrow(zdata[[g]]))
  simple <- bind_rows(
    lc(m$clean_month_only, c(Clean = 1)) |> mutate(measure = "Clean share, month effects"),
    lc(m$clean_noint, c(Clean = 1)) |> mutate(measure = "Clean share, fuel prices"),
    map_dfr(five, \(s) lc(m$five_month_only, setNames(1, s)) |> mutate(measure = paste(s, "month effects"))))
  ci <- m$clean_int
  inter <- bind_rows(
    pmap_dfr(env, \(env, ttf_p, co2_p) lc(ci, setNames(c(1, ttf_p, co2_p),
      c("Clean", "Clean:ttf", "Clean:co2"))) |> mutate(measure = paste("Clean share at", env, "fuel prices"))),
    expand_grid(fuel = c("ttf", "co2"), cl = c(20, 80)) |> pmap_dfr(\(fuel, cl)
      lc(ci, setNames(c(1, cl), c(fuel, paste0("Clean:", fuel)))) |>
        mutate(measure = paste0(toupper(fuel), " pass-through at ", cl, "% clean"))))
  bind_cols(base_info, bind_rows(simple, inter))
})
write_csv(summ, "output/zone_results.csv")
pass_z <- imap_dfr(zfits, \(m, g) expand_grid(fuel = c("ttf", "co2"), clean = seq(10, 90, 5)) |>
  mutate(r = pmap(list(fuel, clean), \(f, cl) lc(m$clean_int, setNames(c(1, cl), c(f, paste0("Clean:", f)))))) |>
  unnest(r) |> mutate(grouping = g))
write_csv(pass_z, "output/zone_passthrough.csv")
