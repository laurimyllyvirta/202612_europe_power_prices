suppressPackageStartupMessages(library(rcrea))
source("R/10_zones.R")
if (!"Source Sans Pro" %in% sysfonts::font_families())
  sysfonts::font_add_google("Source Sans 3", family = "Source Sans Pro", regular.wt = 400, bold.wt = 700)
dz <- zdata$main
at <- c(ttf = 53, co2 = 80)   # 2026 average fuel prices
# 2026 average wholesale price across zones, the base for the percentage effects
p26 <- mean(zdata$main$price[format(zdata$main$date, "%Y") == "2026"])

parts <- map(c(Clean = "Clean share", Wind = "Wind", Solar = "Solar", Hydro = "Hydro") |> names() |> set_names(), \(s) {
  f <- zfits$main[[if (s == "Clean") "clean_int" else "five_int"]]
  n <- sapply(c("ttf", "co2"), \(x) intersect(c(paste0(s, ":", x), paste0(x, ":", s)), names(f$b)))
  e <- lc(f, setNames(c(1, at), c(s, n)))
  x <- dz[[s]] - ave(dz[[s]], dz$zone)        # share relative to the zone's own average
  pts <- tibble(zone = dz$zone, date = dz$date, x = x, y = e$est * x + resid(f$m))
  grid <- tibble(x = seq(min(pts$x), max(pts$x), length.out = 100)) |>
    mutate(y = e$est * x, lo = pmin(e$lo * x, e$hi * x), hi = pmax(e$lo * x, e$hi * x))
  label <- sprintf("%s: %+.0f%% (%+.0f EUR/MWh)", if (s == "Clean") "All clean" else s,
                   1000 * e$est / p26, 10 * e$est)
  list(pts = mutate(pts, source = s, panel = label), line = mutate(grid, source = s, panel = label), e = mutate(e, source = s))
})
pts <- map_dfr(parts, "pts"); line <- map_dfr(parts, "line")
lev <- unique(line$panel); pts$panel <- factor(pts$panel, lev); line$panel <- factor(line$panel, lev)
write_csv(pts, "output/relationships_points.csv"); write_csv(map_dfr(parts, "e"), "output/relationships_slopes.csv")
col <- unname(crea_palettes$CREA)[1]
# grouped version: 20 equal-sized groups of observations per panel
binned <- pts |> group_by(source, panel) |> mutate(bin = ntile(x, 20)) |>
  group_by(source, panel, bin) |> summarise(x = mean(x), y = mean(y), n = n(), .groups = "drop")
write_csv(binned, "output/relationships_binned.csv")

draw <- function(points, grid, point_layer, dots_text, file) {
  cap <- paste0("Percentages in the panel titles are relative to the 2026 average price of ",
    sprintf("%.0f", p26), " EUR/MWh. ", dots_text, " Line and band: model estimate with 95% confidence interval. 22 price zones, 2015 to November 2026; controls for gas and carbon prices and their interactions with the mix, demand and zone. Solar and hydro are not clearly significant without the fuel price interactions. Correlations, not causal effects. Source: Ember, IMF/FRED, Instrat; CREA analysis.")
  p <- ggplot(grid, aes(x, y)) +
    geom_hline(yintercept = 0, colour = "grey60") +
    (if (!is.null(points)) point_layer) +
    geom_ribbon(aes(ymin = lo, ymax = hi), fill = "#E8602D", alpha = .25) +
    geom_line(colour = "#E8602D", linewidth = 1.2) +
    (if (is.null(points)) point_layer) +
    facet_wrap(~panel, ncol = 2, scales = "free_x") +
    labs(title = "More clean power means lower prices",
         subtitle = "Price change for a 10%-point increase in share, at 2026 gas and carbon prices\nChart axis: price difference after accounting for other factors, EUR/MWh",
         x = "Share of generation, percentage points above or below the zone's own average", y = NULL,
         caption = paste(str_wrap(cap, 140), "\nModel formula:",
                         "price = country + clean share * (TTF price + CO2 price) + ln(demand)", sep = "\n")) +
    theme_crea_new()
  if (!is.null(points)) p <- p + coord_cartesian(ylim = points)
  quicksave(file, plot = p, preview = FALSE, width = 11, height = 9)
}

# all observations; a few crisis months lie far from the rest, so the axis is cut
ylim <- unname(quantile(abs(pts$y), .98))
draw(c(-ylim, ylim), line, geom_point(data = pts, colour = col, size = .7, alpha = .28, stroke = 0),
     paste0("Dots: every monthly observation for each zone (", sprintf("%.0f%%", 100 * mean(abs(pts$y) > ylim)), " lie beyond the axis)."),
     "output/price_vs_mix.png")

# grouped points: the line spans the range of the groups
span <- binned |> group_by(panel) |> summarise(from = min(x), to = max(x))
slopes <- map_dfr(parts, "e")
line_b <- span |> mutate(source = pts$source[match(panel, pts$panel)]) |>
  left_join(slopes |> select(source, est, low = lo, high = hi), by = "source") |>
  reframe(x = sort(c(0, seq(from, to, length.out = 100))), y = est * x,
          lo = pmin(low * x, high * x), hi = pmax(low * x, high * x), .by = panel)
draw(NULL, line_b, geom_point(data = binned, colour = col, size = 2),
     "Dots: averages of 20 equal-sized groups of monthly observations.",
     "output/price_vs_mix_grouped.png")
