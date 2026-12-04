library(mStats)
source("harness/helpers.R")

test("tpoisson agrees with an independent conditional-likelihood fit", {
  set.seed(121)
  x <- rnorm(180)
  mu <- exp(-.2 + .55 * x)
  y <- stats::rpois(length(x), mu)
  while (any(y == 0)) {
    at <- y == 0
    y[at] <- stats::rpois(sum(at), mu[at])
  }
  d <- data.frame(y = y, x = x)
  fit <- tpoisson(d, y ~ x)
  design <- stats::model.matrix(y ~ x, d)
  objective <- function(beta) {
    mu <- exp(drop(design %*% beta))
    -sum(stats::dpois(d$y, mu, log = TRUE) -
           stats::ppois(0, mu, lower.tail = FALSE, log.p = TRUE))
  }
  reference <- stats::optim(c(0, 0), objective, method = "BFGS",
                            hessian = TRUE,
                            control = list(reltol = 1e-12))
  stopifnot(isTRUE(all.equal(unname(coef(fit)), reference$par,
                             tolerance = 2e-5)),
            isTRUE(all.equal(fit$stats$ll, -reference$value,
                             tolerance = 1e-8)),
            isTRUE(all.equal(fit$vcov, solve(reference$hessian),
                             tolerance = 2e-4, check.attributes = FALSE)),
            fit$command == "tpoisson")
  fits(fit)
})

test("tpoisson supports varying lower limits, offsets, and prediction", {
  d <- data.frame(x = seq(-.7, .8, length.out = 60),
                  ll = rep(c(0, 1, 2), each = 20),
                  exposure = seq(.5, 1.5, length.out = 60))
  d$y <- pmax(d$ll + 1, 2 + (d$x > 0))
  fit <- tpoisson(d, y ~ x, ll = ll, exposure = exposure)
  mu <- predict(fit, type = "n")
  stopifnot(length(fit$lower_limit) == nrow(d),
            all(mu > 0),
            near(predict(fit, type = "ir"), exp(predict(fit, type = "xb") -
              log(d$exposure))))
})

test("tpoisson matches the right-truncated conditional likelihood", {
  d <- data.frame(
    x = rep(seq(-1, 1, length.out = 50), each = 4),
    ll = rep(0:3, 50),
    ul = rep(c(5, 6, 7, Inf), 50))
  position <- rep(seq_len(50) %% 3, each = 4) %% 3
  d$y <- d$ll + 1 + position
  fit <- tpoisson(d, y ~ x, ll = ll, ul = ul)
  design <- stats::model.matrix(y ~ x, d)
  objective <- function(beta) {
    mu <- exp(drop(design %*% beta))
    probability <- stats::ppois(d$ul - 1, mu) - stats::ppois(d$ll, mu)
    -sum(stats::dpois(d$y, mu, log = TRUE) - log(probability))
  }
  reference <- stats::optim(c(0, 0), objective, method = "BFGS",
                            hessian = TRUE,
                            control = list(reltol = 1e-12))
  stopifnot(isTRUE(all.equal(unname(coef(fit)), reference$par,
                             tolerance = 2e-5)),
            near(fit$stats$ll, -reference$value),
            length(fit$upper_limit) == nrow(d),
            identical(fit$notes[length(fit$notes)],
                      "Upper truncation point: varying"))
})

test("tpoisson frequency weights match expanded observations", {
  d <- data.frame(y = c(1, 2, 3, 2, 4, 5), x = c(-1, -.5, 0, .4, .8, 1),
                  w = c(1, 2, 1, 2, 1, 1))
  expanded <- d[rep(seq_len(nrow(d)), d$w), ]
  weighted <- tpoisson(d, y ~ x, weight = w)
  reference <- tpoisson(expanded, y ~ x)
  stopifnot(near(coef(weighted), coef(reference)),
            near(weighted$stats$ll, reference$stats$ll),
            near(weighted$vcov, reference$vcov))
})

test("tpoisson validates counts and truncation limits", {
  d <- data.frame(y = c(1, 2, 3, 4), x = 1:4, ll = c(0, 0, 2, 0))
  expect_error_like(tpoisson(d, y ~ x, ll = 1), "ll < y < ul")
  expect_error_like(tpoisson(transform(d, y = y + .2), y ~ x),
                    "whole numbers")
  expect_error_like(tpoisson(transform(d, ll = -1), y ~ x, ll = ll),
                    "nonnegative whole numbers")
  expect_error_like(tpoisson(transform(d, ll = 1.5), y ~ x, ll = ll),
                    "nonnegative whole numbers")
  expect_error_like(tpoisson(d, y ~ x, ul = 2), "ll < y < ul")
  expect_error_like(tpoisson(transform(d, ul = 2.5), y ~ x, ul = ul),
                    "nonnegative whole numbers")
})

finish()
