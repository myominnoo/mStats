# Stepwise selection, checked against the equivalent base R linear fit.

block("stepwise-forward-1", "stepwise", "base R linear-model reference", {
  set.seed(714)
  d <- data.frame(x = rnorm(180), z = rnorm(180), q = rnorm(180))
  d$y <- 3 * d$x + rnorm(180, sd = .4)
  x <- stepwise(d, y ~ x + z + q, pe = .01)
  reference <- stats::lm(y ~ x, data = d)
  same_as("selected terms", "x", x$selected, kind = "package")
  against("selected coefficients", stats::coef(reference),
          stats::coef(x$fit))
  against("selected fitted values", stats::fitted(reference),
          stats::predict(x$fit, type = "xb"))
})
