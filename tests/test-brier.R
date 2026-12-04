library(mStats)
source("harness/helpers.R")

test("brier computes score and decomposition components", {
  d <- data.frame(y = c(0, 0, 1, 1, 0, 1),
                  f = c(.1, .2, .7, .8, .4, .6))
  x <- brier(d, y, f, group = 3)
  tab <- report_table(x)
  stopifnot(tab$observations == nrow(d), tab$groups == 3L,
            near(tab$brier, mean((d$y - d$f)^2)),
            near(tab$mean_outcome, mean(d$y)),
            near(tab$mean_forecast, mean(d$f)),
            near(tab$roc_area, 1),
            near(tab$brier_s, tab$relinsm - tab$murphy + tab$oiv),
            near(tab$var_f, tab$var_fmin + tab$var_fex),
            near(tab$oiv, mean(d$y) * (1 - mean(d$y))),
            near(tab$relinla, (mean(d$f) - mean(d$y))^2),
            near(tab$cov_2f, 2 * (mean(d$f[d$y == 1]) -
                                      mean(d$f[d$y == 0])) *
              mean(d$y) * (1 - mean(d$y))))
  fits(x)
})

test("brier keeps tied forecasts together and handles grouped data", {
  d <- data.frame(y = c(0, 1, 0, 1, 1, 0, 1, 0),
                  f = c(.2, .2, .2, .2, .8, .8, .8, .8),
                  g = c("a", "a", "a", "a", "b", "b", "b", "b"))
  tab <- report_table(brier(d, y, f, group = 5))
  stopifnot(nrow(tab) == 1L, tab$groups == 2L)
  grouped <- report_table(brier(dplyr::group_by(d, g), y, f, group = 2))
  stopifnot(nrow(grouped) == 2L, all(grouped$groups == 1L),
            identical(grouped$mean_outcome, c(.5, .5)))
})

test("brier validates inputs", {
  expect_error_like(brier(data.frame(y = c(0, 2), f = c(.2, .8)), y, f),
                       "only 0, 1")
  expect_error_like(brier(data.frame(y = c(0, 1), f = c(-.2, .8)), y, f),
                       "between 0 and 1")
  expect_error_like(brier(data.frame(y = c(0, 1), f = c(.2, .8)), y, f,
                          group = 1.5), "positive integer")
})

finish()
