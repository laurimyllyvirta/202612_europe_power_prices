# Same model as the wholesale analysis, with retail prices as the dependent variable.
# Prices are in logs, so effects are percentages. Each country is matched to its price zone's mix.
source("R/10_zones.R")
suppressPackageStartupMessages(library(countrycode))
iso <- function(x) suppressWarnings(countrycode(x, "iso2c", "iso3c", custom_match = c(EL = "GRC", UK = "GBR", XK = "XKX")))
mix <- c("Clean", five)

zmap <- zone_names(zonings$main) |> left_join(distinct(base, country, iso3), by = "country")
zm <- zdata$main |> select(zone, date, all_of(mix), ttf, co2, logD, Demand_twh, ends_with("_twh"))
wh <- base |> select(iso3, date, wholesale = price)

# monthly panel: wholesale and household CPI (country level, zone mix)
cm <- zmap |> select(zone, iso3) |> inner_join(zm, by = "zone", relationship = "many-to-many") |>
  inner_join(wh, by = c("iso3", "date"))
hicp <- read_csv("data/retail/household_hicp_monthly.csv", show_col_types = FALSE) |>
  transmute(iso3 = iso(geo), date = as.Date(paste0(time, "-01")), hicp = value) |> filter(!is.na(iso3))
monthly <- cm |> left_join(hicp, by = c("iso3", "date")) |> mutate(country = factor(iso3), period = factor(date))

# half-yearly panel: zone mix from summed generation, fuel prices as averages
half <- zdata$main |> mutate(half = paste0(format(date, "%Y"), "-S", ifelse(as.integer(format(date, "%m")) <= 6, 1, 2))) |>
  group_by(zone, half) |> filter(n() == 6) |>
  summarise(across(c(ends_with("_twh")), sum), ttf = mean(ttf), co2 = mean(co2), .groups = "drop") |>
  mutate(across(paste0(c("Wind", "Solar", "Nuclear", "Hydro", "Gas", "Clean"), "_twh"),
                ~ 100 * .x / `Total generation_twh`, .names = "{sub('_twh', '', .col)}"), logD = log(Demand_twh))
wh_half <- base |> mutate(half = paste0(format(date, "%Y"), "-S", ifelse(as.integer(format(date, "%m")) <= 6, 1, 2))) |>
  group_by(iso3, half) |> filter(n() == 6) |> summarise(wholesale = mean(price), .groups = "drop")
rd <- \(f, nm) read_csv(f, show_col_types = FALSE) |> transmute(iso3 = iso(geo), half = time, tax, !!nm := value) |> filter(!is.na(iso3))
hh <- rd("data/retail/household_halfyearly.csv", "hh") |> pivot_wider(names_from = tax, values_from = hh, names_prefix = "hh_")
ind <- rd("data/retail/industry_halfyearly.csv", "ind") |> pivot_wider(names_from = tax, values_from = ind, names_prefix = "ind_")
halfy <- zmap |> select(zone, iso3) |> inner_join(half, by = "zone", relationship = "many-to-many") |>
  inner_join(wh_half, by = c("iso3", "half")) |> left_join(hh, by = c("iso3", "half")) |> left_join(ind, by = c("iso3", "half")) |>
  mutate(country = factor(iso3), period = factor(half))

# two-way clustered OLS (zone, period)
fit2 <- function(f, data) {
  m <- lm(f, data = data); rows <- as.integer(rownames(model.frame(m)))
  keep <- !is.na(coef(m)); X <- model.matrix(m)[, keep]; u <- resid(m); d <- data[rows, ]
  bread <- chol2inv(qr.R(qr(X))); N <- nrow(X); K <- ncol(X)
  meat <- function(g) { S <- rowsum(X * u, g); G <- nrow(S); crossprod(S) * G / (G - 1) * (N - 1) / (N - K) }
  V <- bread %*% (meat(d$zone) + meat(d$period) - meat(interaction(d$zone, d$period, drop = TRUE))) %*% bread
  dimnames(V) <- list(colnames(X), colnames(X))
  list(m = m, b = coef(m)[keep], V = V, df = min(n_distinct(d$zone), n_distinct(d$period)) - 1, d = d)
}
outcomes <- list(
  "Wholesale, monthly"            = list(monthly, "wholesale"),
  "Household (CPI), monthly"       = list(monthly, "hicp"),
  "Wholesale, half-yearly"        = list(halfy, "wholesale"),
  "Household excl. tax, half-yearly" = list(halfy, "hh_X_TAX"),
  "Household incl. tax, half-yearly" = list(halfy, "hh_I_TAX"),
  "Industry excl. tax, half-yearly"  = list(halfy, "ind_X_TAX"))
fits <- imap(outcomes, \(o, nm) {
  dat <- o[[1]] |> filter(!is.na(.data[[o[[2]]]]), .data[[o[[2]]]] > 0)
  y <- paste0("log(", o[[2]], ")")
  list(n = nrow(dat), countries = n_distinct(dat$iso3),
       noint = fit2(reformulate(c("Clean", "ttf", "co2", "logD", "country"), y), dat),
       clean = fit2(reformulate(c("Clean", "ttf", "co2", "logD", "country", "Clean:ttf", "Clean:co2"), y), dat),
       five  = fit2(reformulate(c(five, "ttf", "co2", "logD", "country", paste0(five, ":ttf"), paste0(five, ":co2")), y), dat))
})
at <- c(ttf = 53, co2 = 80)
pct <- function(f, s, p = at) {
  n <- sapply(c("ttf", "co2"), \(x) intersect(c(paste0(s, ":", x), paste0(x, ":", s)), names(f$b)))
  e <- if (is.null(p)) lc(f, setNames(1, s)) else lc(f, setNames(c(1, p), c(s, n)))
  tibble(est = 100 * (exp(10 * e$est) - 1), lo = 100 * (exp(10 * e$lo) - 1), hi = 100 * (exp(10 * e$hi) - 1),
         p = 2 * pt(-abs(e$est / e$se), f$df))
}
res <- imap_dfr(fits, \(f, nm) bind_rows(
  pct(f$clean, "Clean") |> mutate(source = "Clean", model = "interactions"),
  pct(f$noint, "Clean", NULL) |> mutate(source = "Clean", model = "no interactions"),
  map_dfr(c("Wind", "Solar", "Hydro", "Nuclear", "Gas"), \(s) pct(f$five, s) |> mutate(source = s, model = "interactions")))
  |> mutate(outcome = nm, n = f$n, countries = f$countries))
write_csv(res, "output/retail_effects.csv")
if (sys.nframe() == 0) {
  print(as.data.frame(res |> filter(model == "interactions") |> mutate(across(c(est, lo, hi), ~round(.x, 1)), p = signif(p, 2)) |>
    select(outcome, source, est, lo, hi, p, n, countries)), row.names = FALSE)
  print(as.data.frame(res |> filter(model == "no interactions") |> mutate(across(c(est, lo, hi), ~round(.x, 1)), p = signif(p, 2))), row.names = FALSE)
}
