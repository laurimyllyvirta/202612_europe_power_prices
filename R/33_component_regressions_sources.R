# Household and industry price components against each source of power: change 2019-2025
source("R/32_component_data.R")

res_s <- d |> group_by(sector, component) |> group_modify(\(k, key) {
  map_dfr(c("Starting total price" = "total0", "Own starting level" = "y2019"), \(ctl) {
    bind_rows(fit_terms(k, srcs, ctl),        # four sources together
              fit_terms(k, groups, ctl))      # two groups together
  }, .id = "control")
}) |> ungroup()
# all clean power on its own, in a separate model
all_clean <- d |> group_by(sector, component) |> group_modify(\(k, key)
  map_dfr(c("Starting total price" = "total0", "Own starting level" = "y2019"), \(ctl) fit_terms(k, "clean", ctl), .id = "control")) |>
  ungroup() |> mutate(share = "All clean")
res_s <- bind_rows(res_s, all_clean)
write_csv(res_s, "output/component_regressions_sources.csv")

for (ctl in "Starting total price") {
  h <- res_s |> filter(control == ctl) |> mutate(component = factor(component, rev(comps)), share = factor(share, c(srcs, groups, "All clean")),
                                                 shown = p < .1, lab = ifelse(shown, paste0(sprintf("%+.1f", effect), ifelse(p < .01, "**", ifelse(p < .05, "*", ""))), ""),
                                                 t_fill = ifelse(shown, effect, NA))
  g <- ggplot(h, aes(share, component, fill = t_fill)) + geom_tile(colour = "white", linewidth = 1.5) +
    geom_vline(xintercept = c(4.5, 6.5), colour = "grey55") +
    geom_text(aes(label = lab, colour = abs(effect) > 6, fontface = ifelse(p < .05, "bold", "plain")), size = 3.8, na.rm = TRUE) +
    scale_colour_manual(values = c(`FALSE` = "grey15", `TRUE` = "white"), guide = "none") +
    scale_fill_gradient2(low = pal[1], mid = "#F4F4F4", high = "#E8602D", limits = c(-10, 10), oob = scales::squish, na.value = "#F7F7F7") +
    facet_grid(sector ~ ., scales = "free_y", space = "free_y") + scale_x_discrete(labels = scales::label_wrap(9)) +
    labs(title = "Price components and the source of power",
         subtitle = "Change 2019 to 2025 in EUR/MWh for 10 points more of each source in 2025.\nOnly results with p<0.1 are shown",
         x = NULL, y = NULL,
         caption = str_wrap("Cross-country regressions of the change in each component on the 2025 share of the source in the country's price zone, the starting total price and the change in ln(demand); standard errors clustered by price zone. The four sources enter one model together, the two groups another, and all clean power (which also includes bioenergy and other renewables) a third. No star: p<0.1; * p<0.05; ** p<0.01; not adjusted for the number of tests. Households include all taxes; industry excludes VAT. 27 countries. Correlations, not causal effects. Sources: Eurostat, Ember.", 100)) +
    theme_crea_new() + theme(panel.grid = element_blank(), legend.position = "none", panel.spacing = unit(1, "lines"))
  quicksave("output/component_regressions_sources.png", plot = g, preview = FALSE, width = 9, height = 10)
}
if (sys.nframe() == 0) print(as.data.frame(res_s |> filter(control == "Starting total price", share == "All clean") |> select(sector, component, effect, p)))
