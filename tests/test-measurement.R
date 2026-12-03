library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)

test("alpha agrees with its variance definition", {
  d <- data.frame(a = c(1, 2, 3, 4, 5), b = c(1, 2, 4, 4, 5),
                  c = c(2, 2, 3, 4, 5))
  x <- alpha(d, a, b, c, item = TRUE)
  ref <- 3 / 2 * (1 - sum(apply(d, 2, var)) / var(rowSums(d)))
  ok(near(x$stats$raw_alpha, ref), nrow(x$table) == 3)
  fits(x)
})

test("ICC matches the one-way random-effects definition", {
  d <- data.frame(a = c(1, 2, 3, 4), b = c(1, 2, 4, 4), c = c(1, 3, 3, 5))
  x <- icc(d, a, b, c, model = "oneway")
  means <- rowMeans(d)
  msb <- 3 * sum((means - mean(as.matrix(d)))^2) / 3
  msw <- sum((as.matrix(d) - means)^2) / (4 * 2)
  ok(near(x$stats$icc, (msb - msw) / (msb + 2 * msw)))
  fits(x)
})

test("effect size uses pooled standard deviation and Hedges correction", {
  d <- data.frame(y = c(1, 2, 3, 6, 7, 8), g = c("a", "a", "a", "b", "b", "b"))
  x <- esize(d, y, by = g)
  pooled <- sqrt((2 * var(d$y[1:3]) + 2 * var(d$y[4:6])) / 4)
  d_value <- (mean(d$y[1:3]) - mean(d$y[4:6])) / pooled
  ok(near(x$stats$estimate, (1 - 3 / 15) * d_value))
  fits(x)
})

finish()
