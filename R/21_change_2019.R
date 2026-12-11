# Cross-country: did retail price changes since 2019 depend on clean share (level in 2019, and its change)?
source("R/16_retail_models.R")
outs <- c("Wholesale" = "wholesale", "Household excl. tax" = "hh_X_TAX", "Household incl. tax" = "hh_I_TAX", "Industry excl. tax" = "ind_X_TAX")
mk_win <- function(h0, h1) {   # h0, h1: vectors of half-year labels
  f <- \(h) halfy |> filter(half %in% h) |> group_by(iso3, zone) |>
    summarise(across(c(Clean, Gas, logD, all_of(unname(outs))), ~ if (any(is.na(.x))) NA_real_ else mean(.x)), .groups = "drop")
  inner_join(f(h0), f(h1), by = c("iso3", "zone"), suffix = c("0", "1"))
}
windows <- list("2019 to 2025" = mk_win(c("2019-S1", "2019-S2"), c("2025-S1", "2025-S2")),
                "2019H1 to 2026H1" = mk_win("2019-S1", "2026-S1"))
clse <- function(m, cl) {   # cluster-robust by zone, t-dist with G-1 df
  X <- model.matrix(m); u <- resid(m); S <- rowsum(X * u, cl[as.integer(rownames(X))]); G <- nrow(S); N <- nrow(X); K <- ncol(X)
  V <- chol2inv(qr.R(qr(X))) %*% (crossprod(S) * G / (G - 1) * (N - 1) / (N - K)) %*% chol2inv(qr.R(qr(X)))
  b <- coef(m); se <- sqrt(diag(V)); t <- b / se; tibble(term = names(b), est = b, se = se, p = 2 * pt(-abs(t), G - 1))
}
res <- map_dfr(names(windows), \(w) map_dfr(names(outs), \(o) {
  d <- windows[[w]]; y <- outs[[o]]
  d <- d |> mutate(dy = log(.data[[paste0(y, "1")]]) - log(.data[[paste0(y, "0")]]), c0 = Clean0, g0 = Gas0, dc = Clean1 - Clean0, dD = logD1 - logD0,
                   lp0 = log(.data[[paste0(y, "0")]])) |> filter(is.finite(dy))
  map_dfr(c("change only", "level + change", "plus 2019 gas share"), \(sp) {
    f <- switch(sp, "change only" = dy ~ dc + dD, "level + change" = dy ~ c0 + dc + dD, "plus 2019 gas share" = dy ~ c0 + dc + g0 + dD)
    m <- lm(f, d); clse(m, d$zone) |> filter(term %in% c("c0", "dc", "g0")) |>
      mutate(window = w, outcome = o, spec = sp, n = nrow(d), r2 = summary(m)$r.squared,
             mean_change = mean(d$dy) , across(c(est, se), ~ 100 * (exp(10 * .x) - 1)))   # % per 10 points
  })
}))
write_csv(res, "output/change_2019_effects.csv")
if (sys.nframe() == 0) print(as.data.frame(res |> mutate(across(c(est, se, r2, mean_change), ~round(.x, 2)), p = round(p, 3)) |>
   select(window, outcome, spec, term, est, se, p, n, r2, mean_change)), row.names = FALSE)
