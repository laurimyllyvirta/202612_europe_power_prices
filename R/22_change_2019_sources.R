# Starting (2019) share of each clean source and price changes since 2019
source("R/16_retail_models.R")
outs <- c("Wholesale" = "wholesale", "Household excl. tax" = "hh_X_TAX", "Household incl. tax" = "hh_I_TAX", "Industry excl. tax" = "ind_X_TAX")
srcs <- c("Wind", "Solar", "Hydro", "Nuclear")
mk_win <- function(h0, h1) {
  f <- \(h) halfy |> filter(half %in% h) |> group_by(iso3, zone) |>
    summarise(across(c(all_of(srcs), logD, all_of(unname(outs))), ~ if (any(is.na(.x))) NA_real_ else mean(.x)), .groups = "drop")
  inner_join(f(h0), f(h1), by = c("iso3", "zone"), suffix = c("0", "1"))
}
windows <- list("2019 to 2025" = mk_win(c("2019-S1", "2019-S2"), c("2025-S1", "2025-S2")), "2019H1 to 2026H1" = mk_win("2019-S1", "2026-S1"))
clse <- function(m, cl) {
  X <- model.matrix(m); u <- resid(m); S <- rowsum(X * u, cl[as.integer(rownames(X))]); G <- nrow(S); N <- nrow(X); K <- ncol(X)
  B <- chol2inv(qr.R(qr(X))); V <- B %*% (crossprod(S) * G / (G - 1) * (N - 1) / (N - K)) %*% B
  b <- coef(m); se <- sqrt(diag(V)); tibble(term = names(b), est = b, se = se, p = 2 * pt(-abs(b / se), G - 1))
}
res <- map_dfr(names(windows), \(w) map_dfr(names(outs), \(o) {
  d <- windows[[w]]; y <- outs[[o]]
  d <- d |> mutate(dy = log(.data[[paste0(y, "1")]]) - log(.data[[paste0(y, "0")]]), dD = logD1 - logD0) |> filter(is.finite(dy))
  for (s in srcs) { d[[paste0("s0_", s)]] <- d[[paste0(s, "0")]]; d[[paste0("ds_", s)]] <- d[[paste0(s, "1")]] - d[[paste0(s, "0")]] }
  one <- map_dfr(srcs, \(s) { m <- lm(reformulate(c(paste0("s0_", s), paste0("ds_", s), "dD"), "dy"), d)
    clse(m, d$zone) |> filter(term == paste0("s0_", s)) |> mutate(source = s, spec = "one source at a time", n = nrow(d)) })
  jm <- lm(reformulate(c(paste0("s0_", srcs), "dD"), "dy"), d)
  joint <- clse(jm, d$zone) |> filter(startsWith(term, "s0_")) |> mutate(source = sub("s0_", "", term), spec = "all four together", n = nrow(d))
  bind_rows(one, joint) |> mutate(window = w, outcome = o, across(c(est, se), ~ 100 * (exp(10 * .x) - 1)))
}))
write_csv(res |> select(window, outcome, spec, source, est, se, p, n), "output/change_2019_sources.csv")
if (sys.nframe() == 0) {
  print(res |> mutate(v = sprintf("%+.1f (%.2f)", est, p)) |> filter(window == "2019 to 2025") |>
    select(outcome, spec, source, v) |> pivot_wider(names_from = source, values_from = v) |> as.data.frame())
  print(res |> mutate(v = sprintf("%+.1f (%.2f)", est, p)) |> filter(window != "2019 to 2025") |>
    select(outcome, spec, source, v) |> pivot_wider(names_from = source, values_from = v) |> as.data.frame())
  print(round(cor(windows[[1]][paste0(srcs, "0")], use = "complete"), 2)); print(round(sapply(windows[[1]][paste0(srcs, "0")], sd, na.rm = TRUE), 1))
}
