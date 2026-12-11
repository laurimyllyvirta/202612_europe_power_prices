suppressPackageStartupMessages(library(tidyverse))
dp <- read_csv("data/daily/prices_daily.csv", show_col_types = FALSE) |>
  rename(country = Country, iso3 = `ISO3 Code`, date = Date, price = `Price (EUR/MWhe)`)
w <- dp |> select(date, country, price) |> pivot_wider(names_from = country, values_from = price, values_fn = mean) |> arrange(date)
M <- as.matrix(w[-1]); rownames(M) <- as.character(w$date)
# correlation of day-to-day price changes for every pair of countries (insensitive to shared long swings)
change_cor <- function(from = "2015-01-01") {
  X <- M[rownames(M) >= from, ]
  dX <- diff(X)
  C <- cor(dX, use = "pairwise.complete.obs")
  C[crossprod(!is.na(dX)) < 90] <- 0
  C
}
groups_at <- function(C, thr, method) {
  g <- cutree(hclust(as.dist(1 - C), method = method), h = 1 - thr)
  split(names(g), g)
}
