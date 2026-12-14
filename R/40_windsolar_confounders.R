# Household, industry and average retail electricity prices in 2025 against the wind + solar share, adding confounders one at a time.
# Price: household (all taxes, band DC) and industry (excl. VAT, band ID) half-yearly prices, annual mean, weighted by
# each country's household and industry electricity consumption (same weights for 2015 and 2025).
source("R/32_component_data.R")

eu_get <- function(dataset, query) {
  j <- jsonlite::fromJSON(paste0("https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/", dataset, "?lang=en&", query))
  lv <- lapply(j$id, \(x) { i <- unlist(j$dimension[[x]]$category$index); names(sort(i)) }); names(lv) <- j$id
  g <- do.call(expand.grid, c(rev(lv), stringsAsFactors = FALSE)); v <- unlist(j$value)
  g <- g[as.integer(names(v)) + 1, ]; g$value <- as.numeric(v); as_tibble(g)
}
pf <- "data/retail/weighted_price_halfyearly.csv"
if (!file.exists(pf)) {
  q <- "siec=E7000&unit=KWH&currency=EUR&sinceTimePeriod=2015-S1"
  write_csv(bind_rows(eu_get("nrg_pc_204", paste0(q, "&nrg_cons=KWH2500-4999&tax=I_TAX")) |> mutate(sector = "Household"),
                      eu_get("nrg_pc_205", paste0(q, "&nrg_cons=MWH2000-19999&tax=X_VAT")) |> mutate(sector = "Industry")) |>
              select(sector, geo, time, value), pf)
}
cf <- "data/retail/electricity_consumption.csv"
if (!file.exists(cf)) write_csv(map_dfr(2024:2025, \(y) eu_get("nrg_bal_c", paste0("siec=E7000&unit=GWH&time=", y,
  "&nrg_bal=FC_OTH_HH_E&nrg_bal=FC_IND_E&nrg_bal=FC_OTH_CP_E")) |> transmute(geo, year = y, flow = nrg_bal, gwh = value)), cf)
gf <- "data/retail/gdp_per_capita_2025.csv"
if (!file.exists(gf)) write_csv(map_dfr(c("CP_EUR_HAB", "CP_PPS_EU27_2020_HAB"), \(u)
  eu_get("nama_10_pc", paste0("na_item=B1GQ&time=2025&unit=", u)) |> transmute(geo, unit = u, gdp = value)), gf)

series <- c("Household", "Industry", "Average")
price <- read_csv(pf, show_col_types = FALSE) |> mutate(iso3 = iso(geo), year = as.integer(substr(time, 1, 4))) |>
  filter(!is.na(iso3), year %in% c(2015, 2025)) |> group_by(sector, iso3, year) |> filter(n() == 2) |>
  summarise(p = 1000 * mean(value), .groups = "drop") |> pivot_wider(names_from = sector, values_from = p)
w <- read_csv(cf, show_col_types = FALSE) |> mutate(iso3 = iso(geo)) |> filter(!is.na(iso3)) |>
  pivot_wider(names_from = flow, values_from = gwh) |> filter(!is.na(FC_OTH_HH_E), !is.na(FC_IND_E)) |>
  group_by(iso3) |> slice_max(year, n = 1) |> ungroup() |> transmute(iso3, w_hh = FC_OTH_HH_E / (FC_OTH_HH_E + FC_IND_E))
price <- price |> inner_join(w, by = "iso3") |> mutate(Average = w_hh * Household + (1 - w_hh) * Industry) |>
  filter(!is.na(Average)) |> select(iso3, year, all_of(series)) |> pivot_longer(all_of(series), names_to = "series", values_to = "p") |>
  pivot_wider(names_from = year, values_from = p, names_prefix = "p")
gdp <- read_csv(gf, show_col_types = FALSE) |> filter(unit == "CP_EUR_HAB") |> transmute(iso3 = iso(geo), lgdp = log(gdp)) |> filter(!is.na(iso3))
own <- ember |> filter(`Electricity source` %in% c("Wind", "Solar", "Total generation"), Year == 2025) |>
  select(iso3 = `ISO 3 code`, year = Year, source = `Electricity source`, twh = `Generation (TWh)`) |>
  pivot_wider(names_from = source, values_from = twh, values_fill = 0)
own <- own |> transmute(iso3, ws_own = 100 * (Wind + Solar) / `Total generation`)

z15 <- ember |> filter(`Electricity source` %in% c("Wind", "Solar", "Total generation"), Year == 2015) |>
  select(iso3 = `ISO 3 code`, source = `Electricity source`, twh = `Generation (TWh)`) |> pivot_wider(names_from = source, values_from = twh, values_fill = 0)
ws15 <- zmap |> inner_join(z15, by = "iso3") |> group_by(zone) |> summarise(ws15 = 100 * sum(Wind + Solar) / sum(`Total generation`), .groups = "drop")

k <- price |> filter(iso3 %in% c(eu, "NOR", "SRB")) |> inner_join(zmap, by = "iso3") |>
  inner_join(sh |> transmute(zone, ws = `Wind + solar`), by = "zone") |> inner_join(own, by = "iso3") |>
  inner_join(gdp, by = "iso3") |> inner_join(ws15, by = "zone") |> drop_na()

# slope per 10 points of wind + solar, standard errors clustered by price zone
est <- function(x, ctl, share = "ws") {
  m <- lm(reformulate(c(share, ctl), "p2025"), x); X <- model.matrix(m); S <- rowsum(X * resid(m), x$zone); G <- nrow(S); N <- nrow(X); K <- ncol(X)
  B <- chol2inv(qr.R(qr(X))); V <- B %*% (crossprod(S) * G / (G - 1) * (N - 1) / (N - K)) %*% B
  b <- coef(m)[[share]]; se <- sqrt(V[2, 2]); q <- qt(.975, G - 1)
  tibble(effect = 10 * b, lo = 10 * (b - q * se), hi = 10 * (b + q * se), p = 2 * pt(-abs(b / se), G - 1), r2 = summary(m)$r.squared, n = N, zones = G)
}
steps <- list("Wind + solar only" = character(), "+ GDP per capita" = "lgdp", "+ 2015 price x 2015 share" = c("lgdp", "p2015:ws15"),
              "+ 2015 price" = c("lgdp", "p2015:ws15", "p2015"))
# a variant of the second step, not part of the cumulative sequence: GDP control only, without Norway
variant <- "GDP only, without Norway"
steps[[variant]] <- "lgdp"
smp <- \(x, nm) if (nm == variant) filter(x, iso3 != "NOR") else x
run <- \(x, share = "ws") map_dfr(series, \(s) imap_dfr(steps, \(ctl, nm) est(smp(filter(x, series == s), nm), ctl, share) |> mutate(model = nm)) |> mutate(series = s))
res <- run(k)
write_csv(res, "output/windsolar_confounders.csv")
write_csv(k, "output/windsolar_confounders_data.csv")

res <- res |> mutate(model = factor(model, rev(names(steps))), series = factor(series, c("Household", "Industry", "Average"), c("Household", "Industry", "Average retail")))
g <- ggplot(res, aes(effect, model)) + geom_vline(xintercept = 0, colour = "grey50") +
  geom_linerange(aes(xmin = lo, xmax = hi), colour = pal[1], linewidth = 1.1) + geom_point(aes(shape = p < .1), colour = pal[1], size = 3.5) +
  geom_text(aes(label = sprintf("%+.1f  (p = %.2f, R-squared %.2f)", effect, p, r2)), vjust = -1.1, size = 3.6) +
  scale_shape_manual(values = c(`FALSE` = 1, `TRUE` = 16), labels = c(`FALSE` = "p of 0.1 or more", `TRUE` = "p<0.1"), name = NULL) +
  scale_y_discrete(expand = expansion(add = c(.4, .8))) + facet_wrap(~series, ncol = 1) +
  labs(title = "Wind and solar share and retail electricity prices", subtitle = "Difference in the 2025 price in EUR/MWh for 10 points more wind and solar, with 95% confidence interval.\nControls are added one at a time from the top; the last line repeats the GDP model without Norway",
       x = "EUR/MWh", y = NULL, caption = str_wrap(paste0("Household prices include all taxes, industry prices exclude VAT; the average weights them by electricity consumption; ", n_distinct(k$iso3), " countries. Wind and solar share of the country's price zone in 2025. GDP per capita in 2025 (log). The 2015 price is that of the same series; the third step adds it multiplied by the zone's 2015 wind and solar share. The variant without Norway has 26 countries. Standard errors clustered by price zone. Correlations, not causal effects. Sources: Eurostat, Ember."), 105)) +
  theme_crea_new() + theme(legend.position = "bottom")
quicksave("output/windsolar_confounders.png", plot = g, preview = FALSE, width = 10, height = 13.5)

# scatter grid: price and share after removing what the controls of each model explain (added-variable plots).
# Sample means are added back, so the slope of each fitted line equals the estimate in the chart above.
av <- map_dfr(c("Household", "Industry", "Average"), \(s) imap_dfr(steps, \(ctl, nm) {
  x <- smp(filter(k, series == s), nm); part <- \(v) if (length(ctl)) resid(lm(reformulate(ctl, v), x)) + mean(x[[v]]) else x[[v]]
  tibble(series = s, model = nm, iso3 = x$iso3, ws = part("ws"), price = part("p2025")) }))
chk <- av |> group_by(series, model) |> summarise(slope = 10 * coef(lm(price ~ ws))[[2]], .groups = "drop") |> inner_join(run(k), by = c("series", "model"))
stopifnot(nrow(chk) == 15, max(abs(chk$slope - chk$effect)) < 1e-8)
write_csv(av, "output/windsolar_confounders_scatter.csv")
fac <- \(x) x |> mutate(model = factor(model, names(steps)), series = factor(series, c("Household", "Industry", "Average"), c("Household", "Industry", "Average retail")))
lab <- fac(res |> mutate(model = as.character(model), series = as.character(series) |> sub(pattern = " retail", replacement = ""))) |>
  mutate(txt = sprintf("%+.1f per 10 points\np = %.2f", effect, p))
s <- ggplot(fac(av), aes(ws, price)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, colour = "#E8602D", fill = "#E8602D", alpha = .12, linewidth = .9) +
  geom_point(colour = pal[1], size = 1.4) + geom_text(aes(label = iso3), size = 2.5, vjust = -.7, colour = "grey35", check_overlap = TRUE) +
  geom_text(data = lab, aes(x = -Inf, y = Inf, label = txt), hjust = -.07, vjust = 1.25, size = 3.2, lineheight = 1) +
  scale_y_continuous(expand = expansion(mult = c(.06, .3))) + facet_grid(series ~ model, scales = "free", labeller = labeller(model = label_wrap_gen(18))) +
  labs(title = "Wind and solar share against retail electricity prices", subtitle = "Each column removes from both axes what its controls explain, adding one control at a time from the left; the last column is the GDP model without Norway.\nThe slope of the line is the estimated effect",
       x = "Wind and solar share of generation in the price zone, 2025 (%), net of controls", y = "Retail price in 2025 (EUR/MWh), net of controls",
       caption = str_wrap("Added-variable plots; sample means are added back. Shaded bands are the simple 95% interval of the plotted line; the p-values use standard errors clustered by price zone. Household prices include all taxes, industry prices exclude VAT; the average weights them by electricity consumption. 27 countries (26 in the last column). Correlations, not causal effects. Sources: Eurostat, Ember.", 165)) +
  theme_crea_new() + theme(panel.spacing = unit(.8, "lines"))
quicksave("output/windsolar_confounders_scatter.png", plot = s, preview = FALSE, width = 17, height = 11)

# a cautionary example: a correlation between wind + solar and income that should not be read as cause and effect
gs <- k |> filter(series == "Average") |> transmute(iso3, ws_own, ws_zone = ws, gdp = exp(lgdp))
rr <- \(x, v) { m <- cor.test(x[[v]], log(x$gdp)); c(r = unname(m$estimate), p = m$p.value) }
r <- rr(gs, "ws_own")
write_csv(gs, "output/windsolar_gdp.csv")
h <- ggplot(gs, aes(ws_own, gdp)) + geom_smooth(method = "lm", formula = y ~ x, se = TRUE, colour = "#E8602D", fill = "#E8602D", alpha = .12) +
  geom_point(colour = pal[1], size = 2.6) + geom_text(aes(label = iso3), size = 3.3, vjust = -.8, colour = "grey30", check_overlap = TRUE) +
  scale_y_log10(labels = scales::label_number(big.mark = ",")) +
  labs(title = "Do wind and solar make countries richer?", subtitle = sprintf("They go together (correlation %.2f, p = %.2f), but that does not show that one causes the other", r[["r"]], r[["p"]]),
       x = "Wind and solar share of the country's generation, 2025 (%)", y = "GDP per capita, 2025 (EUR, log scale)",
       caption = str_wrap(paste0("An example of how not to read a correlation. Income could as well drive wind and solar, since richer countries could better afford early support, and both can follow from other things such as geography, resources and policy history. Data for ", nrow(gs), " countries. Sources: Eurostat, Ember."), 110)) +
  theme_crea_new()
quicksave("output/windsolar_gdp.png", plot = h, preview = FALSE, width = 10, height = 7)

if (sys.nframe() == 0) {
  f <- \(r) print(as.data.frame(r |> mutate(across(c(effect, lo, hi), ~round(.x, 1)), across(c(p, r2), ~round(.x, 2)))), row.names = FALSE)
  cat("countries:", n_distinct(k$iso3), "\n"); print(as.data.frame(count(k, series))); f(run(k))
  cat("\nown-country share:\n"); f(run(k, "ws_own"))
  cat("\nmeans:\n"); print(as.data.frame(k |> group_by(series) |> summarise(r_ws_p2025 = cor(ws, p2025), r_ws_p2015 = cor(ws, p2015), mean2015 = mean(p2015), mean2025 = mean(p2025))))
  cat("\nleave one zone out:\n")
  print(as.data.frame(map_dfr(series, \(s) { x <- filter(k, series == s); imap_dfr(steps, \(ctl, nm) { x <- smp(x, nm)
    l <- map_dfr(unique(x$zone), \(z) est(filter(x, zone != z), ctl))
    tibble(series = s, model = nm, min = round(min(l$effect), 1), max = round(max(l$effect), 1), p_max = round(max(l$p), 2)) }) })), row.names = FALSE)
}
if (sys.nframe() == 0) {
  cat("\nshare vs log GDP: r and p\n")
  print(round(rbind(own = rr(gs, "ws_own"), zone = rr(gs, "ws_zone"), own_no_NOR = rr(filter(gs, iso3 != "NOR"), "ws_own"),
                    own_no_NOR_LUX = rr(filter(gs, !iso3 %in% c("NOR", "LUX")), "ws_own")), 3))
}
