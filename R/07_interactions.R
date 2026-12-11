source("R/01_load.R")
source("R/06_prices.R")
shr <- gen_raw |> filter(`Electricity source` %in% c("Clean", "Coal")) |>
  select(iso3 = `ISO 3 code`, date = Date, source = `Electricity source`, s = `Share of generation (%)`) |>
  pivot_wider(names_from = source, values_from = s)
d <- d |> left_join(shr, by = c("iso3", "date")) |> mutate(Coal = replace_na(Coal, 0)) |>
  inner_join(prices_fuel, by = "date") |> filter(!is.na(Demand)) |> mutate(logD = log(Demand))
stopifnot(!anyNA(d[c("Clean", "ttf", "co2", "logD")]))

# OLS with standard errors clustered by country AND month (Cameron-Gelbach-Miller)
fit <- function(f, data) {
  m <- lm(f, data = data)
  keep <- !is.na(coef(m)); X <- model.matrix(m)[, keep]; u <- resid(m)
  bread <- chol2inv(qr.R(qr(X))); N <- nrow(X); K <- ncol(X)
  meat <- function(g) { S <- rowsum(X * u, g); G <- nrow(S); crossprod(S) * G / (G - 1) * (N - 1) / (N - K) }
  V <- bread %*% (meat(data$country) + meat(data$month) - meat(interaction(data$country, data$month, drop = TRUE))) %*% bread
  dimnames(V) <- list(colnames(X), colnames(X))
  list(m = m, b = coef(m)[keep], V = V, df = min(n_distinct(data$country), n_distinct(data$month)) - 1)
}
# linear combination of coefficients with its 95% interval
lc <- function(f, w) {
  w <- w[w != 0]; est <- sum(f$b[names(w)] * w); se <- sqrt(drop(t(w) %*% f$V[names(w), names(w)] %*% w))
  tibble(est = est, se = se, lo = est - qt(.975, f$df) * se, hi = est + qt(.975, f$df) * se)
}
five <- c("Wind", "Solar", "Nuclear", "Hydro", "Gas")
mk <- function(mix, extra = NULL, int = TRUE, month = FALSE) {
  rhs <- c(mix, if (!month) c("ttf", "co2"), "logD", "country", if (month) "month",
           if (int) c(paste0(mix, ":ttf"), paste0(mix, ":co2")), extra)
  reformulate(rhs, "price")
}
non_ets <- c("GBR", "SRB", "MNE", "MKD", "XKX", "MDA")
models <- list(
  clean_noint  = fit(mk("Clean", int = FALSE), d),
  clean_int    = fit(mk("Clean"), d),
  clean_month  = fit(mk("Clean", month = TRUE), d),
  five_noint   = fit(mk(five, int = FALSE), d),
  five_int     = fit(mk(five), d),
  five_month   = fit(mk(five, month = TRUE), d),
  six_int      = fit(mk(c(five, "Coal")), d),
  six_month    = fit(mk(c(five, "Coal"), month = TRUE), d),
  clean_int_ets = fit(mk("Clean"), droplevels(filter(d, !iso3 %in% non_ets))))

fits <- imap_dfr(models, \(f, n) tibble(model = n, n = nobs(f$m), r2 = summary(f$m)$r.squared))
coefs <- imap_dfr(models, \(f, n) tibble(model = n, term = names(f$b), est = f$b, se = sqrt(diag(f$V)),
  p = 2 * pt(-abs(est / se), f$df))) |> filter(!grepl("^country|^month|Intercept", term))
write_csv(coefs, "output/interaction_coefficients.csv"); write_csv(fits, "output/interaction_fit.csv")

int_name <- function(f, a, b) intersect(c(paste0(a, ":", b), paste0(b, ":", a)), names(f$b))
# effect of +1pp of a source at given TTF and CO2 prices
effect <- function(f, s, ttf, co2) lc(f, setNames(c(1, ttf, co2), c(s, int_name(f, s, "ttf"), int_name(f, s, "co2"))))
env <- tribble(~env, ~ttf, ~co2, "2019 (gas 14, CO2 25)", 13.5, 25, "2022 (gas 123, CO2 80)", 123, 80,
               "2026 (gas 53, CO2 80)", 53, 80)
eff <- bind_rows(
  expand_grid(model = c("clean_int", "clean_int_ets"), source = "Clean", env),
  expand_grid(model = c("five_int", "six_int"), source = five, env)) |>
  mutate(r = pmap(list(model, source, ttf, co2), \(m, s, t, c) effect(models[[m]], s, t, c))) |> unnest(r)
write_csv(eff, "output/share_effects_by_price_level.csv")
# pass-through of fuel prices into power prices by clean share
pass <- expand_grid(model = c("clean_int", "clean_int_ets"), fuel = c("ttf", "co2"), clean = seq(10, 90, 5)) |>
  mutate(r = pmap(list(model, fuel, clean), \(m, fu, cl)
    lc(models[[m]], setNames(c(1, cl), c(fu, int_name(models[[m]], "Clean", fu)))))) |> unnest(r)
write_csv(pass, "output/passthrough_by_clean_share.csv")

if (sys.nframe() == 0) {
  print(as.data.frame(fits), digits = 3)
  print(as.data.frame(coefs), digits = 2)
  print(as.data.frame(eff), digits = 2)
  print(as.data.frame(filter(pass, clean %in% c(20, 50, 80))), digits = 2)
  cat("clean share quantiles", quantile(d$Clean, c(.1, .5, .9)), "| cor ttf co2", cor(d$ttf, d$co2), "\n")
}
