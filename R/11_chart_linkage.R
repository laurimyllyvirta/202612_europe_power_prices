suppressPackageStartupMessages(library(rcrea))
source("R/09_linkage.R")
if (!"Source Sans Pro" %in% sysfonts::font_families())
  sysfonts::font_add_google("Source Sans 3", family = "Source Sans Pro", regular.wt = 400, bold.wt = 700)
C <- change_cor("2023-01-01")
C <- C[rowSums(C != 0) > 0, colSums(C != 0) > 0]
h <- hclust(as.dist(1 - C), method = "complete")
ord <- h$labels[h$order]; g <- cutree(h, h = .10)[ord]
heat <- as_tibble(C, rownames = "a") |> pivot_longer(-a, names_to = "b", values_to = "r")
write_csv(heat, "output/price_linkage_correlations.csv")
boxes <- tibble(country = ord, g = g, i = seq_along(ord)) |> group_by(g) |>
  summarise(lo = min(i) - .5, hi = max(i) + .5, n = n()) |> filter(n > 1)
col <- unname(crea_palettes$CREA)[1]
p <- ggplot(heat |> mutate(a = factor(a, ord), b = factor(b, ord))) +
  geom_tile(aes(a, b, fill = r)) +
  geom_text(aes(a, b, label = sprintf("%.0f", 100 * r), colour = r > .65), size = 2.4, show.legend = FALSE) +
  geom_rect(data = boxes, aes(xmin = lo, xmax = hi, ymin = lo, ymax = hi), fill = NA, colour = "#E8602D", linewidth = 1) +
  scale_fill_gradient(low = "white", high = col, limits = c(0, 1), oob = scales::squish, name = "Correlation") +
  scale_colour_manual(values = c("grey25", "white")) +
  coord_equal() +
  labs(title = "Which European power markets move together",
       subtitle = "Correlation of day-to-day wholesale price changes (%), 2023 to 10 December 2026. Boxes: zones where every pair is at least 90",
       x = NULL, y = NULL, caption = "Source: Ember daily wholesale electricity price data; CREA analysis.") +
  theme_crea_new() + theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = .5), legend.position = "right")
quicksave("output/price_linkage.png", plot = p, preview = FALSE, width = 11, height = 10.5)
