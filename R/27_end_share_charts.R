# 2019 to 2025 price change vs clean share in 2025, controlling for the starting price (and demand change)
source("R/16_retail_models.R")
suppressPackageStartupMessages({library(rcrea); library(ggrepel)})
if (!"Source Sans Pro" %in% sysfonts::font_families())
  sysfonts::font_add_google("Source Sans 3", family = "Source Sans Pro", regular.wt = 400, bold.wt = 700)
pal <- unname(crea_palettes$CREA)
outs <- c("Wholesale" = "wholesale", "Household excl. tax" = "hh_X_TAX", "Industry excl. tax" = "ind_X_TAX")
f <- \(h) halfy |> filter(half %in% h) |> group_by(iso3, zone) |>
  summarise(across(c(Clean, logD, all_of(unname(outs))), ~ if (any(is.na(.x))) NA_real_ else mean(.x)), .groups = "drop")
w <- inner_join(f(c("2019-S1", "2019-S2")), f(c("2025-S1", "2025-S2")), by = c("iso3", "zone"), suffix = c("0", "1"))
clse <- function(m, cl) {
  X <- model.matrix(m); u <- resid(m); S <- rowsum(X * u, cl[as.integer(rownames(X))]); G <- nrow(S); N <- nrow(X); K <- ncol(X)
  B <- chol2inv(qr.R(qr(X))); V <- B %*% (crossprod(S) * G / (G - 1) * (N - 1) / (N - K)) %*% B
  b <- coef(m); se <- sqrt(diag(V)); tibble(term = names(b), est = b, se = se, p = 2 * pt(-abs(b / se), G - 1))
}
pts <- list(); stats <- list()
for (o in names(outs)) {
  y <- outs[[o]]
  d <- w |> mutate(dy = log(.data[[paste0(y, "1")]]) - log(.data[[paste0(y, "0")]]), dD = logD1 - logD0, c1 = Clean1, lp0 = log(.data[[paste0(y, "0")]])) |> filter(is.finite(dy))
  m <- lm(dy ~ c1 + lp0 + dD, d); cs <- clse(m, d$zone); b <- coef(m)["c1"]
  s <- cs |> filter(term == "c1"); lo <- s$est - qt(.975, n_distinct(d$zone) - 1) * s$se; hi <- s$est + qt(.975, n_distinct(d$zone) - 1) * s$se
  stats[[o]] <- tibble(outcome = o, n = nrow(d), pct_per_10 = 100 * (exp(10 * s$est) - 1), lo = 100 * (exp(10 * lo) - 1), hi = 100 * (exp(10 * hi) - 1), p = s$p, r2 = summary(m)$r.squared,
                       start_price_elasticity = cs$est[cs$term == "lp0"], start_price_p = cs$p[cs$term == "lp0"])
  # component-plus-residual: price change adjusted for starting price and demand, shown against the 2025 clean share
  pts[[o]] <- d |> transmute(outcome = o, iso3, clean_2025 = c1, adj_change_pct = 100 * (exp(mean(dy) + b * (c1 - mean(c1)) + resid(m)) - 1),
                             change_pct = 100 * (exp(dy) - 1), slope = b, ybar = mean(dy), c1bar = mean(c1))
}
stats <- bind_rows(stats); pts <- bind_rows(pts) |> mutate(outcome = factor(outcome, names(outs)))
write_csv(stats, "output/end_share_stats.csv"); write_csv(select(pts, outcome, iso3, clean_2025, change_pct, adj_change_pct), "output/end_share_scatter.csv")
line <- pts |> group_by(outcome) |> reframe(clean_2025 = seq(min(clean_2025), max(clean_2025), length.out = 50),
                                              adj_change_pct = 100 * (exp(ybar[1] + slope[1] * (clean_2025 - c1bar[1])) - 1))
lab <- stats |> transmute(outcome = factor(outcome, names(outs)), lab = sprintf("%+.0f%% per +10 points\n(95%% CI %+.0f to %+.0f, p%s)", pct_per_10, lo, hi, ifelse(p < .01, "<0.01", sprintf("=%.2f", p))))
p1 <- ggplot(pts, aes(clean_2025, adj_change_pct)) +
  geom_line(data = line, colour = "#E8602D", linewidth = 1.2) +
  geom_point(colour = pal[1], size = 2) + geom_text_repel(aes(label = iso3), size = 2.9, colour = "grey30", max.overlaps = 30, segment.size = .2) +
  geom_text(data = lab, aes(x = Inf, y = Inf, label = lab), hjust = 1.05, vjust = 1.3, size = 3.5, colour = "#E8602D", fontface = "bold", lineheight = .95, inherit.aes = FALSE) +
  facet_wrap(~outcome, scales = "free_y") +
  scale_x_continuous(labels = \(x) paste0(x, "%")) + scale_y_continuous(labels = \(x) paste0(x, "%"), expand = expansion(mult = c(.05, .2))) +
  labs(title = "Countries with more clean power in 2025 saw smaller price rises since 2019",
       subtitle = "Change in electricity price, 2019 to 2025, adjusted for starting price and demand change, against clean share in 2025",
       x = "Clean share of generation, 2025", y = NULL,
       caption = str_wrap("Each dot is a country; clean share is that of its price zone. Dots show each country's price change adjusted to the average starting price and demand change (component-plus-residual); the line is the model fit: ln(price change) = clean share in 2025 + ln(starting price) + change in ln(demand), with standard errors clustered by price zone. Household and industry prices exclude taxes and levies. Correlations, not causal effects. Sources: Ember, Eurostat.", 150)) +
  theme_crea_new()
quicksave("output/end_share_scatter.png", plot = p1, preview = FALSE, width = 12, height = 6.5)

# ---- price paths by clean share group in 2025
hp <- halfy |> filter(half >= "2019-S1") |> select(iso3, half, Clean, hh_X_TAX, ind_X_TAX) |> group_by(iso3) |>
  filter(n() == 15, !anyNA(hh_X_TAX), !anyNA(ind_X_TAX)) |> ungroup()
st <- hp |> filter(substr(half, 1, 4) == "2019") |> group_by(iso3) |> summarise(b_hh = mean(hh_X_TAX), b_ind = mean(ind_X_TAX)) |>
  inner_join(hp |> filter(substr(half, 1, 4) == "2025") |> group_by(iso3) |> summarise(clean1 = mean(Clean)), by = "iso3")
q <- quantile(st$clean1, c(1/3, 2/3)); st <- st |> mutate(group = cut(clean1, c(-Inf, q, Inf), labels = c("low", "mid", "high")))
glab <- st |> group_by(group) |> summarise(lo = min(clean1), hi = max(clean1), n = n()) |>
  mutate(label = sprintf("%s: %.0f-%.0f%% clean in 2025 (%d countries)", c(low = "Low", mid = "Medium", high = "High")[as.character(group)], lo, hi, n))
lines <- hp |> inner_join(st, by = "iso3") |> pivot_longer(c(hh_X_TAX, ind_X_TAX), names_to = "type", values_to = "price") |>
  mutate(idx = 100 * price / ifelse(type == "hh_X_TAX", b_hh, b_ind),
         type = recode(type, hh_X_TAX = "Household (excl. tax)", ind_X_TAX = "Industry (excl. tax)"),
         x = as.numeric(substr(half, 1, 4)) + ifelse(substr(half, 7, 7) == "1", 0, .5)) |>
  group_by(type, group, half, x) |> summarise(idx = mean(idx), .groups = "drop") |> left_join(select(glab, group, label), by = "group")
write_csv(select(lines, type, group, label, half, idx), "output/end_share_paths.csv")
cols <- setNames(c("#E8602D", "#8CC9D0", pal[1]), glab$label[order(match(glab$group, c("low", "mid", "high")))])
p2 <- ggplot(lines, aes(x, idx, colour = label)) + geom_hline(yintercept = 100, colour = "grey60") + geom_line(linewidth = 1.3) + facet_wrap(~type) +
  scale_colour_manual(values = cols, breaks = names(cols), name = NULL) +
  scale_x_continuous(breaks = 2019:2026, labels = 2019:2026, expand = expansion(mult = c(.02, .04))) +
  labs(title = "Electricity prices rose less in countries with more clean power in 2025",
       subtitle = "Average price index by country group (average of 2019 = 100), half-yearly, 2019 to first half of 2026",
       x = NULL, y = NULL,
       caption = str_wrap("Countries are split into three groups (low, medium, high) by the clean share of generation in their price zone in 2025. Lines are simple averages of country indices and do not adjust for starting prices. Prices exclude taxes and levies. Each half-year is plotted at its start. Sources: Ember, Eurostat.", 150)) +
  theme_crea_new() + theme(legend.position = "bottom")
quicksave("output/end_share_paths.png", plot = p2, preview = FALSE, width = 12, height = 6.5)
print(as.data.frame(mutate(stats, across(where(is.numeric), ~round(.x, 2))))); print(glab)
print(lines |> filter(half %in% c("2022-S2", "2025-S2", "2026-S1")) |> mutate(idx = round(idx)) |> select(type, group, half, idx) |> pivot_wider(names_from = half, values_from = idx))
