source("R/10_zones.R")
drop_fe <- function(f) update(f, . ~ . - country)
cases <- list(`zones, clean` = list(zdata$main, mk("Clean")), `zones, five sources` = list(zdata$main, mk(five)),
              `countries, clean` = list(zdata$countries, mk("Clean")), `countries, five sources` = list(zdata$countries, mk(five)))
out <- imap_dfr(cases, \(cs, nm) {
  dz <- cs[[1]]; fe <- cs[[2]]; no <- drop_fe(fe)
  m1 <- lm(fe, dz); m0 <- lm(no, dz); a <- anova(m0, m1)
  # error on years the model has not seen
  cv <- function(f) { yr <- format(dz$date, "%Y")
    sqrt(mean(unlist(lapply(unique(yr), \(y) { m <- lm(f, dz[yr != y, ]); te <- dz[yr == y & dz$country %in% dz$country[yr != y], ]; (te$price - predict(m, te))^2 })))) }
  tibble(case = nm, r2_without = summary(m0)$r.squared, r2_with = summary(m1)$r.squared,
         F = a$F[2], df = a$Df[2], p = a$`Pr(>F)`[2], dBIC = BIC(m1) - BIC(m0),
         rmse_without = sqrt(mean(resid(m0)^2)), rmse_with = sqrt(mean(resid(m1)^2)),
         cv_without = cv(no), cv_with = cv(fe))
})
write_csv(out, "output/dummy_test.csv"); print(as.data.frame(out), digits = 3)
# do the mix effects change without the dummies? (2026 fuel prices, per 10 points)
eff <- function(m, s) { n <- sapply(c("ttf","co2"), \(x) intersect(c(paste0(s,":",x), paste0(x,":",s)), names(m$b)))
  lc(m, setNames(c(1, 53, 80), c(s, n))) }
cmp <- map_dfr(c("Clean", five), \(s) {
  mix <- if (s == "Clean") "Clean" else five; f <- mk(mix)
  bind_rows(eff(fit(f, zdata$main), s) |> mutate(dummies = "with"), eff(fit(drop_fe(f), zdata$main), s) |> mutate(dummies = "without")) |>
    mutate(source = s, across(c(est, se, lo, hi), ~10 * .x)) })
write_csv(cmp, "output/dummy_test_effects.csv"); print(as.data.frame(cmp), digits = 2)
