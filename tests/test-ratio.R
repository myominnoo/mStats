library(mStats)
source("harness/helpers.R")

test("ratio uses the delta-method variance of two sample totals", {
  d <- data.frame(y = c(2, 5, 8, NA), x = c(4, 7, 9, 3))
  fit <- ratio(d, y, x)
  row <- report_table(fit)
  keep <- complete.cases(d[c("y", "x")])
  y <- d$y[keep]
  x <- d$x[keep]
  estimate <- sum(y) / sum(x)
  se <- sqrt(length(y) * var(y - estimate * x)) / abs(sum(x))
  critical <- qt(.975, length(y) - 1)
  stopifnot(near(row$ratio, estimate), near(row$se, se),
            near(row$lower, estimate - critical * se),
            near(row$upper, estimate + critical * se))
  fits(fit)
})

test("ratio computes complete-case estimates within subgroups", {
  d <- data.frame(y = c(1, 2, 9, NA), x = c(10, 20, 30, 40),
                  group = c("a", "a", "b", "b"))
  x <- report_table(ratio(d, y, x, by = group))
  stopifnot(identical(x$over, c("group = a", "group = b")),
            identical(x$obs, c(2L, 1L)),
            near(x$ratio[1], 3 / 30), x$ratio[2] == 9 / 30,
            is.na(x$se[2]))
  expect_error_like(ratio(data.frame(y = c(1, Inf), x = c(2, 3)), y, x),
                    "infinite")
})

finish()
