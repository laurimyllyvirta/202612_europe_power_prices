source("R/01_load.R")
vars <- c("Wind", "Solar", "Nuclear", "Hydro", "Gas")
f_mix <- paste(vars, collapse = " + ")

# OLS with standard errors clustered by country (CR1)
fit <- function(rhs, data, y = "price") {
  m <- lm(reformulate(rhs, y), data = data)
  keep <- !is.na(coef(m))
  X <- model.matrix(m)[, keep]; u <- resid(m)
  g <- droplevels(data$country[as.integer(rownames(model.frame(m)))])
  G <- nlevels(g); N <- nrow(X); K <- ncol(X)
  bread <- chol2inv(qr.R(qr(X)))
  S <- rowsum(X * u, g)
  V <- bread %*% crossprod(S) %*% bread * G / (G - 1) * (N - 1) / (N - K)
  dimnames(V) <- list(colnames(X), colnames(X))
  list(m = m, se = sqrt(diag(V)), G = G)
}
tidy_fit <- function(f, name) {
  b <- coef(f$m)[vars]; se <- f$se[vars]
  tibble(model = name, source = vars, estimate = b, se = se,
         lo = b - qt(.975, f$G - 1) * se, hi = b + qt(.975, f$G - 1) * se,
         p = 2 * pt(-abs(b / se), f$G - 1), n = nobs(f$m), r2 = summary(f$m)$r.squared)
}

dd <- d |> mutate(across(all_of(vars), ~ .x * gen_to_demand))
specs <- list(
  "A. Mix + country (as requested)"       = fit(c(vars, "country"), d),
  "B. Mix + country + month effects"      = fit(c(vars, "country", "month"), d),
  "C. B, 2015-2020"                       = fit(c(vars, "country", "month"), filter(d, date <  "2021-01-01")),
  "D. B, 2021-2023 (gas crisis)"          = fit(c(vars, "country", "month"), filter(d, date >= "2021-01-01", date < "2024-01-01")),
  "E. B, 2024-2026"                       = fit(c(vars, "country", "month"), filter(d, date >= "2024-01-01")),
  "F. B, shares of demand (not generation)" = fit(c(vars, "country", "month"), filter(dd, !is.na(gen_to_demand)))
)
res <- imap_dfr(specs, tidy_fit)
write_csv(res, "output/coefficients.csv")
logm <- fit(c(vars, "country", "month"), mutate(d, lp = log(price)), y = "lp")

cat("\nCoefficients: EUR/MWh per +1 pp of generation share (cluster-robust SE)\n")
print(res |> mutate(across(c(estimate, se, lo, hi), ~round(.x, 2)), p = signif(p, 2), r2 = round(r2, 3)), n = 40)
cat("\nLog price model (% per +1pp):\n"); print(round(rbind(pct = 100 * coef(logm$m)[vars], se = 100 * logm$se[vars]), 2))
r2 <- function(rhs) summary(lm(reformulate(rhs, "price"), d))$r.squared
cat("\nR2: country only", r2("country"), "| country+mix", r2(c("country", vars)),
    "| month only", r2("month"), "| country+month", r2(c("country","month")),
    "| +mix", r2(c("country","month",vars)), "\n")
cat("\nCorrelation of shares\n"); print(round(cor(d[vars]), 2))
cat("\nMean shares and price by year\n")
print(d |> group_by(y = year(date)) |> summarise(across(c(price, all_of(vars)), ~round(mean(.x), 1))), n = 20)
