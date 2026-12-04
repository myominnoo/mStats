library(mStats)
source("harness/helpers.R")

test("pwmean matches equal-variance pairwise formulas", {
  d <- data.frame(y = c(1, 2, 2, 4, 5, 7),
                  g = factor(c("a", "a", "b", "b", "c", "c")))
  x <- pwmean(d, y, g)
  tab <- report_table(x)
  fit <- stats::aov(y ~ g, data = d)
  mse <- sum(residuals(fit)^2) / df.residual(fit)
  expected <- mean(d$y[d$g == "b"]) - mean(d$y[d$g == "a"])
  stopifnot(nrow(tab) == 3L, near(tab$estimate[1], expected),
            near(tab$se[1], sqrt(mse * (1 / 2 + 1 / 2))),
            near(tab$statistic[1], tab$estimate[1] / tab$se[1]),
            near(tab$p[1], 2 * pt(-abs(tab$statistic[1]), tab$df[1])),
            nrow(x$means) == 3L)
  fits(x)
})

test("pwmean supports multiple-comparison adjustments and grouped data", {
  d <- data.frame(y = PlantGrowth$weight, g = PlantGrowth$group,
                  site = rep(c("a", "b"), length.out = nrow(PlantGrowth)))
  raw <- report_table(pwmean(d, y, g))
  bonf <- report_table(pwmean(d, y, g, mcompare = "bonferroni"))
  sidak <- report_table(pwmean(d, y, g, mcompare = "sidak"))
  tukey <- report_table(pwmean(d, y, g, mcompare = "tukey"))
  snk <- report_table(pwmean(d, y, g, mcompare = "snk"))
  duncan <- report_table(pwmean(d, y, g, mcompare = "duncan"))
  base_tukey <- TukeyHSD(aov(y ~ g, data = d))$g
  stopifnot(all(bonf$p >= raw$p), all(sidak$p >= raw$p),
            near(tukey$p, base_tukey[, "p adj"]),
            near(tukey$lower, base_tukey[, "lwr"]),
            near(tukey$upper, base_tukey[, "upr"]),
            all(snk$p >= 0 & snk$p <= 1),
            all(duncan$p >= 0 & duncan$p <= 1),
            all(duncan$p <= snk$p + 1e-8))
  dunnett <- report_table(pwmean(d, y, g, mcompare = "dunnett"))
  dunnett_ref <- report_table(pwmean(d, y, g, mcompare = "dunnett",
                                    control = "trt1"))
  stopifnot(nrow(dunnett) == 2L, all(dunnett$mean1 == dunnett$mean1[1]),
            all(dunnett_ref$mean1 == dunnett_ref$mean1[1]),
            !identical(dunnett$mean1, dunnett_ref$mean1))
  grouped <- pwmean(dplyr::group_by(d, site), y, g)
  stopifnot(nrow(report_table(grouped)) == 6L, nrow(grouped$means) == 6L)
})

test("pwmean validates outcomes, comparison levels, and methods", {
  expect_error_like(pwmean(data.frame(y = c(1, 2)), y),
                    "comparison variable")
  expect_error_like(pwmean(data.frame(y = c(1, 2), g = c("a", "a")), y, g),
                    "at least two levels")
  expect_error_like(pwmean(data.frame(y = c(1, Inf), g = c("a", "b")), y, g),
                    "finite numeric")
  expect_error_like(pwmean(data.frame(y = 1:4, g = c("a", "a", "b", "b")),
                           y, g, mcompare = "unknown"), "mcompare")
})

finish()
