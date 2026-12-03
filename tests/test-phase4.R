library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)

test("ttest agrees with t.test", {
  x <- ttest(mtcars, mpg, by = am)
  ref <- t.test(mpg ~ am, mtcars, var.equal = TRUE)
  ok(near(x$stats$t, unname(ref$statistic)), near(x$stats$p, ref$p.value))
  y <- ttest(mtcars, mpg, by = am, unequal = TRUE)
  ref <- t.test(mpg ~ am, mtcars)
  ok(near(y$stats$df, unname(ref$parameter)), near(y$stats$p, ref$p.value))
  z <- ttest(sleep, extra, mu = 0)
  ok(near(z$stats$p, t.test(sleep$extra)$p.value))
})

test("rank tests agree with base R's approximations", {
  d <- data.frame(y = c(1.1, 2.5, 3.9, 4.2, 5, 6.3, 7.7, 8.1, 9.4, 12),
                  g = rep(1:2, 5), before = 1:10,
                  after = c(3, 1, 7, 2, 9, 12, 4, 15, 20, 18))
  x <- ranksum(d, y, by = g)
  ref <- wilcox.test(y ~ g, d, exact = TRUE)
  ok(near(x$stats$p_exact, ref$p.value))
  s <- signrank(d, before, after)
  ref <- wilcox.test(d$before, d$after, paired = TRUE, correct = FALSE,
                     exact = FALSE)
  ok(abs(s$stats$p - ref$p.value) < 1e-8)
})

test("nptrend detects an ordered rank trend", {
  d <- data.frame(y = c(1, 2, 3, 4, 5, 6), group = rep(1:3, each = 2))
  x <- nptrend(d, y, by = group)
  ok(x$stats$z > 0, x$stats$p < 0.05, nrow(x$table) == 3)
})

test("oneway and anova_model agree with aov", {
  x <- oneway(PlantGrowth, weight, group)
  ref <- summary(aov(weight ~ group, PlantGrowth))[[1]]
  ok(near(x$table$ss[1:2], ref$`Sum Sq`),
     near(x$bartlett$chi2,
          unname(bartlett.test(weight ~ group, PlantGrowth)$statistic)))
  y <- anova_model(warpbreaks, breaks ~ wool * tension)
  ref <- summary(aov(breaks ~ wool * tension, warpbreaks))[[1]]
  # balanced design: partial and sequential sums of squares coincide
  ok(near(y$table$ss[2:4], ref$`Sum Sq`[1:3]))
  z <- anova_model(mtcars, mpg ~ factor_am + wt, continuous = "wt") |>
    tryCatch(error = function(e) e)
  ok(inherits(z, "error"))
})

test("correlations agree with cor and cor.test", {
  x <- correlate(mtcars, mpg, wt, hp)
  ok(near(x$table$value[2], cor(mtcars$mpg, mtcars$wt)))
  y <- pwcorr(airquality, Ozone, Temp, sig = TRUE, obs = TRUE)
  ref <- cor.test(airquality$Ozone, airquality$Temp)
  ok(near(y$table$p[2], ref$p.value), y$table$obs[2] == ref$parameter + 2)
})

test("intervals agree with base R", {
  x <- cii_proportions(20, 2)
  ok(near(c(x$table$lower, x$table$upper), binom.test(2, 20)$conf.int))
  y <- ci_means(mtcars, mpg)
  ok(near(c(y$table$lower, y$table$upper), t.test(mtcars$mpg)$conf.int))
})

test("degenerate input does not crash", {
  d <- data.frame(y = c(1, 1, 1, 1), g = c(1, 1, 2, 2), b = c(0, 0, 0, 0),
                  missing = NA_real_)
  for (x in list(ttest(d, y, by = g), ttest(d, missing, mu = 0),
                 ttest(d[1, ], y, mu = 0), prtest(d, b, p = 0.5),
                 prtest(d, b, by = g), ranksum(d, y, by = g),
                 signrank(d, y, y), oneway(d, y, g),
                 oneway(d[1:2, ], y, g), correlate(d, y, g),
                 pwcorr(d, y, missing, sig = TRUE), ci_means(d, missing),
                 ci_proportions(d, b), ci_variances(d, y, bonett = TRUE),
                 correlate(d[0, ], y, g))) {
    ok(length(shown(x)) > 0)
  }
})

test("bad arguments are reported", {
  expect_error_like(ttest(mtcars, mpg), "exactly one")
  expect_error_like(ttest(mtcars, mpg, by = cyl), "two groups")
  expect_error_like(prtest(mtcars, mpg, p = 0.5), "0 and 1")
  expect_error_like(ttesti(1, 2, 3), "4 numbers")
  expect_error_like(ci_proportions(mtcars, wald = TRUE, wilson = TRUE),
                    "one kind")
  expect_error_like(anova_model(mtcars, ~ cyl), "y ~")
})

test("groups and narrow consoles work", {
  g <- dplyr::group_by(mtcars, vs)
  ok(nrow(ttest(g, mpg, by = am)$stats) == 2,
     any(grepl("vs = 1", shown(ci_means(g, mpg)))))
  fits(ttest(mtcars, mpg, by = am))
  fits(pwcorr(mtcars, mpg, disp, hp, drat, wt, qsec, sig = TRUE))
  fits(oneway(PlantGrowth, weight, group, bonferroni = TRUE, tabulate = TRUE))
})

finish()
