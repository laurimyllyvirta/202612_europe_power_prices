source("R/01_load.R")
src <- readLines("R/02_model.R")
eval(parse(text = src[grep("^fit <- function", src):(grep("^tidy_fit <- function", src) - 1)]))
cl <- gen_raw |> filter(`Electricity source` == "Clean") |>
  select(iso3 = `ISO 3 code`, date = Date, Clean = `Share of generation (%)`)
d <- d |> left_join(cl, by = c("iso3", "date")) |> filter(!is.na(Demand)) |> mutate(logD = log(Demand))
cat("n", nrow(d), "\n")
five <- c("Wind", "Solar", "Nuclear", "Hydro", "Gas")
periods <- list(all = d, `2015-20` = filter(d, date < "2021-01-01"),
  `2021-23` = filter(d, date >= "2021-01-01", date < "2024-01-01"), `2024-26` = filter(d, date >= "2024-01-01"))
res <- list()
for (mix in list("Clean", five)) for (ctl in c("Demand", "logD", "month")) for (p in names(periods)) {
  f <- fit(c(mix, "country", ctl), periods[[p]])
  v <- c(mix, intersect(ctl, c("Demand", "logD")))
  res[[length(res) + 1]] <- tibble(mix = if (length(mix) > 1) "five" else "clean", control = ctl, period = p,
    term = v, est = coef(f$m)[v], se = f$se[v], p = 2 * pt(-abs(est / se), f$G - 1),
    n = nobs(f$m), r2 = summary(f$m)$r.squared)
}
res <- bind_rows(res)
write_csv(res, "output/demand_control_coefficients.csv")
print(as.data.frame(filter(res, control != "month" | period == "all")), digits = 2)
