# Charts: (1) 2019 clean share vs price change to 2025; (2) price paths from 2019 by starting clean share group
source("R/21_change_2019.R")
suppressPackageStartupMessages({library(rcrea); library(ggrepel)})
if (!"Source Sans Pro" %in% sysfonts::font_families())
  sysfonts::font_add_google("Source Sans 3", family = "Source Sans Pro", regular.wt = 400, bold.wt = 700)
pal <- unname(crea_palettes$CREA)

# ---- 1. scatter
w <- windows[["2019 to 2025"]]
sc <- map_dfr(c("Wholesale", "Household excl. tax", "Industry excl. tax"), \(o) {
  y <- outs[[o]]
  w |> transmute(outcome = o, iso3, zone, clean_2019 = Clean0, change_pct = 100 * (.data[[paste0(y, "1")]] / .data[[paste0(y, "0")]] - 1)) |> filter(is.finite(change_pct))
}) |> mutate(outcome = factor(outcome, c("Wholesale", "Household excl. tax", "Industry excl. tax")))
est <- res |> filter(window == "2019 to 2025", spec == "level + change", term == "c0", outcome %in% levels(sc$outcome)) |>
  transmute(outcome = factor(outcome, levels(sc$outcome)), lab = sprintf("%+.0f%% per +10 points (p=%.2f)", est, p))
sc_out <- sc |> left_join(est, by = "outcome"); write_csv(sc_out, "output/change_2019_scatter.csv")
p1 <- ggplot(sc_out, aes(clean_2019, change_pct)) +
  geom_smooth(method = "lm", se = TRUE, colour = "#E8602D", fill = "#E8602D", alpha = .15, linewidth = 1) +
  geom_point(colour = pal[1], size = 2) + geom_text_repel(aes(label = iso3), size = 2.9, colour = "grey30", max.overlaps = 30, segment.size = .2) +
  geom_text(data = distinct(sc_out, outcome, lab), aes(x = Inf, y = Inf, label = lab), hjust = 1.05, vjust = 1.6, size = 3.6, colour = "#E8602D", fontface = "bold", inherit.aes = FALSE) +
  facet_wrap(~outcome, scales = "free_y") +
  scale_x_continuous(labels = \(x) paste0(x, "%")) + scale_y_continuous(labels = \(x) paste0(x, "%")) +
  labs(title = "Countries that started with more clean power saw smaller price rises",
       subtitle = "Change in electricity price, 2019 to 2025, against clean share of generation in 2019",
       x = "Clean share of generation, 2019", y = NULL,
       caption = paste(str_wrap("Each dot is a country; clean share is that of its price zone. Line: simple linear fit with 95% confidence band. Figure in each panel: effect of +10 points of 2019 clean share from a model that also controls for the change in clean share and in demand (clustered by price zone). Household and industry prices exclude taxes and levies. Correlations, not causal effects. Sources: Ember, Eurostat.", 150))) +
  theme_crea_new()
quicksave("output/change_2019_scatter.png", plot = p1, preview = FALSE, width = 12, height = 6.5)

# ---- 2. price paths by starting clean share group
hp <- halfy |> filter(half >= "2019-S1") |>
  select(iso3, half, Clean, hh_X_TAX, ind_X_TAX) |> group_by(iso3) |> filter(n() == 15, !anyNA(hh_X_TAX), !anyNA(ind_X_TAX)) |> ungroup()
start <- hp |> filter(substr(half, 1, 4) == "2019") |> group_by(iso3) |> summarise(clean0 = mean(Clean), b_hh = mean(hh_X_TAX), b_ind = mean(ind_X_TAX))
q <- quantile(start$clean0, c(1/3, 2/3))
start <- start |> mutate(group = cut(clean0, c(-Inf, q, Inf), labels = c("low", "mid", "high")))
glab <- start |> group_by(group) |> summarise(lo = min(clean0), hi = max(clean0), n = n()) |>
  mutate(label = sprintf("%s: %.0f-%.0f%% clean in 2019 (%d countries)", c(low = "Low", mid = "Medium", high = "High")[as.character(group)], lo, hi, n))
lines <- hp |> inner_join(start, by = "iso3") |>
  pivot_longer(c(hh_X_TAX, ind_X_TAX), names_to = "type", values_to = "price") |>
  mutate(base = ifelse(type == "hh_X_TAX", b_hh, b_ind), idx = 100 * price / base,
         type = recode(type, hh_X_TAX = "Household (excl. tax)", ind_X_TAX = "Industry (excl. tax)"),
         x = as.numeric(substr(half, 1, 4)) + ifelse(substr(half, 7, 7) == "1", 0, .5)) |>
  group_by(type, group, half, x) |> summarise(idx = mean(idx), .groups = "drop") |>
  left_join(select(glab, group, label), by = "group")
write_csv(lines |> select(type, group, label, half, idx), "output/change_2019_paths.csv")
cols <- setNames(c(pal[1], "#8CC9D0", "#E8602D")[c(3, 2, 1)], glab$label[order(match(glab$group, c("low", "mid", "high")))])
p2 <- ggplot(lines, aes(x, idx, colour = label)) + geom_hline(yintercept = 100, colour = "grey60") +
  geom_line(linewidth = 1.3) + facet_wrap(~type) +
  scale_colour_manual(values = cols, breaks = names(cols), name = NULL) +
  scale_x_continuous(breaks = 2019:2026, labels = 2019:2026, expand = expansion(mult = c(.02, .04))) +
  labs(title = "Electricity prices rose less where clean power was already high",
       subtitle = "Average price index by country group (average of 2019 = 100), half-yearly, 2019 to first half of 2026",
       x = NULL, y = NULL,
       caption = paste(str_wrap("Countries are split into three equal groups by the clean share of generation in their price zone in 2019. Lines are simple averages of country indices. Prices exclude taxes and levies. Each half-year is plotted at its start. Sources: Ember, Eurostat.", 150))) +
  theme_crea_new() + theme(legend.position = "bottom")
quicksave("output/change_2019_paths.png", plot = p2, preview = FALSE, width = 12, height = 6.5)
print(glab); print(lines |> filter(half %in% c("2022-S2", "2025-S2", "2026-S1")) |> mutate(idx = round(idx)) |> select(type, group, half, idx) |> pivot_wider(names_from = half, values_from = idx))
