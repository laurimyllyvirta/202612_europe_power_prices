suppressPackageStartupMessages(library(rcrea))
source("R/10_zones.R")
if (!"Source Sans Pro" %in% sysfonts::font_families())
  sysfonts::font_add_google("Source Sans 3", family = "Source Sans Pro", regular.wt = 400, bold.wt = 700)
dz <- zdata$main
at <- c(ttf = 53, co2 = 80)   # 2026 average fuel prices

parts <- map(c(Clean = "Clean share", Wind = "Wind", Solar = "Solar", Hydro = "Hydro") |> names() |> set_names(), \(s) {
  f <- zfits$main[[if (s == "Clean") "clean_int" else "five_int"]]
  n <- sapply(c("ttf", "co2"), \(x) intersect(c(paste0(s, ":", x), paste0(x, ":", s)), names(f$b)))
  e <- lc(f, setNames(c(1, at), c(s, n)))
  x <- dz[[s]] - ave(dz[[s]], dz$zone)        # share relative to the zone's own average
  pts <- tibble(x = x, y = e$est * x + resid(f$m)) |>
    mutate(bin = ntile(x, 20)) |> group_by(bin) |> summarise(x = mean(x), y = mean(y), n = n())
  grid <- tibble(x = seq(min(pts$x), max(pts$x), length.out = 100)) |>
    mutate(y = e$est * x, lo = pmin(e$lo * x, e$hi * x), hi = pmax(e$lo * x, e$hi * x))
  label <- sprintf("%s: %+.0f EUR/MWh per 10 points", if (s == "Clean") "All clean" else s, 10 * e$est)
  list(pts = mutate(pts, source = s, panel = label), line = mutate(grid, source = s, panel = label), e = mutate(e, source = s))
})
pts <- map_dfr(parts, "pts"); line <- map_dfr(parts, "line")
lev <- unique(line$panel); pts$panel <- factor(pts$panel, lev); line$panel <- factor(line$panel, lev)
write_csv(pts, "output/relationships_binned.csv"); write_csv(map_dfr(parts, "e"), "output/relationships_slopes.csv")
col <- unname(crea_palettes$CREA)[1]
p <- ggplot(line, aes(x, y)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = col, alpha = .18) +
  geom_line(colour = col, linewidth = 1) +
  geom_point(data = pts, colour = col, size = 2) +
  facet_wrap(~panel, ncol = 2, scales = "free_x") +
  labs(title = "More clean power means lower prices",
       subtitle = "Price difference after accounting for other factors, EUR/MWh, at 2026 gas and carbon prices",
       x = "Share of generation, percentage points above or below the zone's own average", y = NULL,
       caption = str_wrap("Dots: averages of 20 equal-sized groups of monthly observations. Line and band: model estimate with 95% confidence interval. 22 price zones, 2015 to November 2026; controls for gas and carbon prices and their interactions with the mix, demand and zone. Solar and hydro are not clearly significant without the fuel price interactions. Correlations, not causal effects. Source: Ember, IMF/FRED, Instrat; CREA analysis.", 140)) +
  theme_crea_new()
quicksave("output/price_vs_mix.png", plot = p, preview = FALSE, width = 11, height = 8.5)
