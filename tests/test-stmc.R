library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)

d <- data.frame(time = 1:8, event = c(1, 0, 1, 0, 1, 0, 1, 0),
                 exposure = c(0, 0, 1, 1, 0, 0, 1, 1),
                 control = rep(c("a", "b"), 4),
                 group = rep(c("g1", "g2"), each = 4), dose = 1:8)
s <- stset(d, time, failure = event)

test("stmc agrees with direct Mantel-Cox score calculations", {
  fit <- stmc(s, exposure)
  x <- d$exposure
  event <- d$event == 1
  score <- variance <- 0
  for (time in d$time[event]) {
    risk <- d$time >= time
    n <- sum(risk)
    n1 <- sum(x[risk] == 1)
    d_event <- sum(d$time == time & event)
    observed <- sum(x[d$time == time & event] == 1)
    score <- score + observed - d_event * n1 / n
    variance <- variance + d_event * n1 * (n - n1) * (n - d_event) /
      (n^2 * (n - 1))
  }
  ok(fit$compare[1] == "1", near(fit$table$score, score),
     near(fit$table$variance, variance),
     near(fit$table$rate_ratio, exp(score / variance)),
     near(fit$table$chi2, score^2 / variance), length(shown(fit)) > 0)
})

test("stmc supports categorical controls, by groups, and numeric trends", {
  controlled <- stmc(s, exposure, control)
  by_group <- stmc(s, exposure, by = group)
  trend <- stmc(s, dose)
  compare <- stmc(transform(s, exposure = factor(exposure)), exposure,
                  compare = c("1", "0"))
  ok(is.finite(controlled$table$rate_ratio), nrow(by_group$table) == 2,
     by_group$unequal$df == 1, is.finite(trend$table$rate_ratio),
     compare$compare[1] == "1")
  many <- transform(s, control = factor(rep(letters[1:4], 2)))
  expect_error_like(stmc(many, control), "two levels or be numeric")
  expect_error_like(stmc(s, exposure, missing = TRUE), "not supported")
})

finish()
