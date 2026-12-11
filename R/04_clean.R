source("R/01_load.R")
src <- readLines("R/02_model.R")
# reuse the clustered-SE fit() function from the main script
eval(parse(text = src[grep("^fit <- function", src):(grep("^tidy_fit <- function", src) - 1)]))
cl <- gen_raw |> filter(`Electricity source` == "Clean") |>
  select(iso3 = `ISO 3 code`, date = Date, Clean = `Share of generation (%)`)
d <- d |> left_join(cl, by = c("iso3", "date"))
stopifnot(!anyNA(d$Clean))
dd <- filter(d, !is.na(gen_to_demand)) |> mutate(Clean = Clean * gen_to_demand)
fe <- c("Clean", "country", "month")
specs <- list(
  "A. Clean + country"         = fit(c("Clean", "country"), d),
  "B. + month effects"         = fit(fe, d),
  "C. B, 2015-2020"            = fit(fe, filter(d, date < "2021-01-01")),
  "D. B, 2021-2023"            = fit(fe, filter(d, date >= "2021-01-01", date < "2024-01-01")),
  "E. B, 2024-2026"            = fit(fe, filter(d, date >= "2024-01-01")),
  "F. B, share of demand"      = fit(fe, dd))
res <- imap_dfr(specs, \(f, nm) {
  b <- coef(f$m)[["Clean"]]; se <- f$se[["Clean"]]
  tibble(model = nm, estimate = b, se = se, lo = b - qt(.975, f$G-1)*se, hi = b + qt(.975, f$G-1)*se,
         p = 2*pt(-abs(b/se), f$G-1), n = nobs(f$m), r2 = summary(f$m)$r.squared)
})
write_csv(res, "output/clean_share_coefficients.csv")
print(as.data.frame(res), digits = 3)
lg <- fit(fe, mutate(d, lp = log(price)), y = "lp")
cat("log model % per pp:", 100*coef(lg$m)[["Clean"]], "se", 100*lg$se[["Clean"]], "\n")
r0 <- summary(lm(price ~ country + month, d))$r.squared
cat("share of leftover variation explained:", (res$r2[2]-r0)/(1-r0), "\n")
