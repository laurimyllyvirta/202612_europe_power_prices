suppressPackageStartupMessages({library(tidyverse); library(rcrea)})
if (!"Source Sans Pro" %in% sysfonts::font_families())
  sysfonts::font_add_google("Source Sans 3", family = "Source Sans Pro", regular.wt = 400, bold.wt = 700)
pass <- read_csv("output/passthrough_by_clean_share.csv", show_col_types = FALSE) |>
  filter(model == "clean_int") |>
  mutate(fuel = factor(fuel, c("ttf", "co2"), c("Gas (TTF): EUR/MWh power per EUR/MWh gas",
                                                "Carbon (EU ETS): EUR/MWh power per EUR/t CO2")))
write_csv(pass, "output/passthrough_chart.csv")
col <- unname(crea_palettes$CREA)[1]
p <- ggplot(pass, aes(clean, est)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = col, alpha = 0.2) +
  geom_line(colour = col, linewidth = 1.2) +
  facet_wrap(~fuel, scales = "free_y") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  scale_x_continuous(labels = \(x) paste0(x, "%")) +
  labs(title = "A higher clean share goes with less exposure to carbon prices, but not to gas prices",
       subtitle = "Estimated change in monthly wholesale power price for a 1 EUR rise in the fuel price, with 95% confidence interval",
       x = "Clean share of domestic generation", y = NULL,
       caption = str_wrap("Ember monthly power data for 33 European countries, 2015 to November 2026; TTF from IMF/FRED and Yahoo Finance; EU ETS auction prices from Instrat. OLS with country effects, log demand and clean share interactions; standard errors clustered by country and month. Correlations, not causal effects.", 130)) +
  theme_crea_new() + theme(panel.spacing.x = unit(2, "lines"))
quicksave("output/passthrough_by_clean_share.png", plot = p, preview = FALSE, width = 12, height = 6)
