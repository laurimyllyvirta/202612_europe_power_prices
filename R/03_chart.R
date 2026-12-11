suppressPackageStartupMessages({library(tidyverse); library(rcrea)})
if (!"Source Sans Pro" %in% sysfonts::font_families())
  sysfonts::font_add_google("Source Sans 3", family = "Source Sans Pro", regular.wt = 400, bold.wt = 700)
res <- read_csv("output/coefficients.csv", show_col_types = FALSE) |>
  mutate(model = fct_rev(fct_inorder(model)),
         source = factor(source, c("Wind", "Solar", "Hydro", "Nuclear", "Gas")))
write_csv(res, "output/coefficient_plot.csv")
p <- ggplot(res, aes(estimate, model, colour = model)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_linerange(aes(xmin = lo, xmax = hi), linewidth = 1) +
  geom_point(size = 2.5) +
  facet_wrap(~source, nrow = 1) +
  scale_colour_manual(values = unname(crea_palettes$CREA)[c(6, 6, 6, 6, 2, 1)], guide = "none") +
  labs(title = "Generation mix and wholesale power prices in Europe",
       subtitle = "Change in monthly price, EUR/MWh, per +1 percentage point share of generation, with 95% confidence interval",
       x = NULL, y = NULL,
       caption = str_wrap("Ember monthly data, 33 countries, 2015 to November 2026. OLS with country effects; standard errors clustered by country. Reference: coal, bioenergy and other sources. Correlations, not causal effects.", 130)) +
  theme_crea_new() +
  theme(panel.spacing.x = unit(1.2, "lines"))
quicksave("output/coefficient_plot.png", plot = p, preview = FALSE, width = 12, height = 6)
