library(mStats)
source("harness/helpers.R")

test("pwcompare matches a one-way fitted model and Stata layout", {
  d <- data.frame(y = c(1, 2, 2, 4, 5, 7),
                  g = factor(c("a", "a", "b", "b", "c", "c")))
  fit <- regress(d, y ~ g)
  x <- pwcompare(fit, g)
  raw <- report_table(x)
  expected <- pwmean(d, y, g)$table
  stopifnot(nrow(raw) == 3L,
            near(raw$estimate, expected$estimate),
            near(raw$se, expected$se),
            near(raw$p, expected$p),
            near(x$means$estimate, c(1.5, 3, 6)))
  fits(x)
})

test("pwcompare supports adjustments, views, and control selection", {
  fit <- regress(PlantGrowth, weight ~ group)
  tukey <- report_table(pwcompare(fit, group, mcompare = "tukey"))
  base <- TukeyHSD(aov(weight ~ group, PlantGrowth))$group
  stopifnot(near(tukey$p, base[, "p adj"]),
            near(tukey$lower, base[, "lwr"]),
            near(tukey$upper, base[, "upr"]))
  pvalues <- pwcompare(fit, group, display = "pveffects")
  groups <- pwcompare(fit, group, display = "groups", sort = TRUE)
  dunnett <- report_table(pwcompare(fit, group, mcompare = "dunnett"))
  dunnett_ref <- report_table(pwcompare(fit, group, mcompare = "dunnett",
                                        control = "trt1"))
  stopifnot(pvalues$display == "pveffects",
            all(nzchar(groups$means$groups)), nrow(dunnett) == 2L,
            !identical(dunnett$mean1, dunnett_ref$mean1))
})

test("pwcompare supports simple effects and validates predictors", {
  fit <- regress(mtcars, mpg ~ wt + factor(cyl))
  interaction <- regress(mtcars, mpg ~ factor(cyl) * factor(am))
  expect_error_like(pwcompare(fit, wt), "factor predictor")
  expect_error_like(pwcompare(fit), "at least one factor")
  simple <- pwcompare(interaction, cyl, at = list(am = c(0, 1)))
  stratified <- pwcompare(interaction, cyl, over = "am")
  joint <- pwcompare(interaction, cyl:am)
  stopifnot(nrow(report_table(simple)) == 6L,
            length(unique(simple$table$term)) == 2L,
            nrow(report_table(stratified)) == 6L,
            length(unique(stratified$table$term)) == 2L,
            nrow(report_table(joint)) == 15L,
            nrow(joint$means) == 6L)
  robust <- regress(mtcars, mpg ~ factor(cyl), vce = "robust")
  expect_error_like(pwcompare(robust, cyl, mcompare = "tukey"),
                    "robust or clustered")
  expect_error_like(pwcompare(fit, cyl, control = "6"),
                    "only used with")
})

test("pwcompare balances factor reference grids by default", {
  d <- data.frame(
    a = factor(c(rep("A", 8), rep("A", 2), rep("B", 8), rep("B", 2))),
    b = factor(c(rep("x", 8), rep("y", 2), rep("x", 8), rep("y", 2))),
    y = c(rep(0, 8), rep(20, 2), rep(10, 8), rep(60, 2))
  )
  fit <- regress(d, y ~ a * b)
  balanced <- pwcompare(fit, a)
  observed <- pwcompare(fit, a, asbalanced = FALSE)
  stopifnot(near(balanced$means$estimate, c(10, 35)),
            near(observed$means$estimate, c(4, 20)))
})

test("pwcompare exponentiates contrasts and confidence limits", {
  fit <- regress(mtcars, mpg ~ factor(cyl))
  raw <- pwcompare(fit, cyl, display = "effects")$table
  ratio <- pwcompare(fit, cyl, display = "effects", eform = TRUE)$table
  stopifnot(near(log(ratio$estimate), raw$estimate),
            near(log(ratio$lower), raw$lower),
            near(log(ratio$upper), raw$upper),
            near(ratio$p, raw$p), near(ratio$statistic, raw$statistic))
  expect_error_like(pwcompare(fit, cyl, eform = 1), "TRUE or FALSE")
})

test("pwcompare adjustall corrects across requested terms", {
  d <- transform(mtcars, small = factor(cyl == 4), topgear = factor(gear == 5))
  fit <- regress(d, mpg ~ small + topgear)
  within <- pwcompare(fit, small, topgear, mcompare = "bonferroni")$table
  all <- pwcompare(fit, small, topgear, mcompare = "bonferroni",
                   adjustall = TRUE)$table
  sidak <- pwcompare(fit, small, topgear, mcompare = "sidak",
                     adjustall = TRUE)$table
  raw_sidak <- pwcompare(fit, small, topgear, mcompare = "sidak")$table
  stopifnot(nrow(all) == 2L,
            near(all$p, pmin(1, within$p * 2)),
            near(sidak$p, 1 - (1 - raw_sidak$p)^2),
            all(all$lower <= all$upper))
  expect_error_like(pwcompare(fit, small, topgear, mcompare = "tukey",
                              adjustall = TRUE), "requires mcompare")
})

finish()
