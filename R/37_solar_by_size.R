# Household and industry price components, change 2019-2025, with solar split by plant size (under 1 MW vs 1 MW and over).
# Each country's 2025 solar generation (Ember) is split with its 2024 capacity shares (Eurostat nrg_inf_epcrw), then summed to price zones.
# Romania reports all solar as 1 MW+, which looks wrong: it gets the capacity-weighted average share of the other countries. RO_SHARE overrides it.
source("R/32_component_data.R")
pvf <- "data/retail/solar_capacity_by_size.csv"
pv <- read_csv(pvf, show_col_types = FALSE) |> filter(plant_tec == "CAP_NET_ELC", time == 2024) |>
  select(geo, siec, value) |> pivot_wider(names_from = siec, values_from = value, values_fill = 0) |>
  mutate(iso3 = iso(geo), small = `RA420KW_LT30` + `RA420KW30-1000`, total = small + `RA420MW_GT1`) |> filter(!is.na(iso3), total > 0) |> select(iso3, small, total)
avg_small <- with(filter(pv, iso3 != "ROU"), sum(small) / sum(total))
ro <- as.numeric(Sys.getenv("RO_SHARE", avg_small))
pv <- pv |> mutate(frac = ifelse(iso3 == "ROU", ro, small / total))

gen <- ember |> filter(`Electricity source` %in% c("Solar", "Total generation"), Year == 2025) |>
  select(iso3 = `ISO 3 code`, source = `Electricity source`, twh = `Generation (TWh)`) |> pivot_wider(names_from = source, values_from = twh, values_fill = 0)
gz <- zmap |> inner_join(gen, by = "iso3") |> left_join(select(pv, iso3, frac), by = "iso3")
filled <- gz |> filter(is.na(frac), Solar > 0)
gz <- gz |> mutate(frac = coalesce(frac, avg_small))
ssz <- gz |> group_by(zone) |> summarise(`Solar under 1 MW` = 100 * sum(Solar * frac) / sum(`Total generation`),
                                         `Solar 1 MW+` = 100 * sum(Solar * (1 - frac)) / sum(`Total generation`), .groups = "drop")
srcs2 <- c("Wind", "Solar under 1 MW", "Solar 1 MW+", "Nuclear", "Hydro")
cols2 <- c(srcs2, groups, "All clean", "Gas")

res <- d |> inner_join(ssz, by = "zone")
stopifnot(nrow(res) == nrow(d))
res <- res |> group_by(sector, component) |> group_modify(\(k, key) {
  run <- \(vars) fit_terms(k, vars, c("total0"))
  bind_rows(run(srcs2), run(groups), run("clean") |> mutate(share = "All clean"), run("Gas"))
}) |> ungroup()

write_csv(res, "output/solarsize_change.csv")
h <- res |> mutate(component = factor(component, rev(comps)), share = factor(share, cols2), shown = p < .1,
                   lab = ifelse(shown, paste0(sprintf("%+.1f", effect), ifelse(p < .01, "**", ifelse(p < .05, "*", ""))), ""), t_fill = ifelse(shown, effect, NA))
g <- ggplot(h, aes(share, component, fill = t_fill)) + geom_tile(colour = "white", linewidth = 1.5) +
  geom_vline(xintercept = c(5.5, 7.5, 8.5), colour = "grey55") +
  geom_text(aes(label = lab, colour = abs(effect) > 6, fontface = ifelse(p < .05, "bold", "plain")), size = 3.8, na.rm = TRUE) +
  scale_colour_manual(values = c(`FALSE` = "grey15", `TRUE` = "white"), guide = "none") +
  scale_fill_gradient2(low = pal[1], mid = "#F4F4F4", high = "#E8602D", limits = c(-10, 10), oob = scales::squish, na.value = "#F7F7F7") +
  facet_grid(sector ~ ., scales = "free_y", space = "free_y") + scale_x_discrete(labels = scales::label_wrap(9)) +
  labs(title = "Price changes and the source of power, solar by size",
       subtitle = "Change 2019 to 2025 in EUR/MWh for 10 points more of each source in 2025.\nOnly results with p<0.1 are shown",
       x = NULL, y = NULL,
       caption = str_wrap("Cross-country regressions of the change in each component 2019-2025 on the 2025 share of the source in the country's price zone, the starting total price and the change in ln(demand); standard errors clustered by price zone. Solar is split with 2024 capacity shares by plant size; Romania's size data look wrong and are replaced by the average. The five sources enter one model together, the two groups another; all clean power and gas each have their own. No star: p<0.1; * p<0.05; ** p<0.01; not adjusted for the number of tests. Households include all taxes; industry excludes VAT. 27 countries. Correlations, not causal effects. Sources: Eurostat, Ember.", 120)) +
  theme_crea_new() + theme(panel.grid = element_blank(), legend.position = "none", panel.spacing = unit(1, "lines"))
quicksave("output/solarsize_change.png", plot = g, preview = FALSE, width = 11, height = 10)
