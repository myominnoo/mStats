library(mStats)
source("harness/helpers.R")

test("tnbreg agrees with an independent truncated-NB likelihood fit", {
  set.seed(512)
  x <- rnorm(420)
  mu <- exp(.2 + .45 * x)
  size <- 1 / .7
  y <- stats::rnbinom(length(x), size = size, mu = mu)
  while (any(y == 0)) {
    at <- y == 0
    y[at] <- stats::rnbinom(sum(at), size = size, mu = mu[at])
  }
  d <- data.frame(y = y, x = x)
  fit <- tnbreg(d, y ~ x)
  design <- stats::model.matrix(y ~ x, d)
  objective <- function(theta) {
    alpha <- exp(theta[3])
    mean <- exp(drop(design %*% theta[1:2]))
    size <- 1 / alpha
    sum(stats::dnbinom(d$y, size = size, mu = mean, log = TRUE) -
      stats::pnbinom(0, size = size, mu = mean, lower.tail = FALSE,
                     log.p = TRUE)) * -1
  }
  reference <- stats::optim(c(0, 0, log(.4)), objective, method = "BFGS",
                            hessian = TRUE,
                            control = list(reltol = 1e-11, maxit = 1000))
  stopifnot(isTRUE(all.equal(unname(fit$coefficients[1:2]),
                             reference$par[1:2], tolerance = 2e-4)),
            isTRUE(all.equal(fit$stats$alpha, exp(reference$par[3]),
                             tolerance = 2e-4)),
            isTRUE(all.equal(fit$stats$ll, -reference$value,
                             tolerance = 2e-7)),
            isTRUE(all.equal(fit$vcov, solve(reference$hessian),
                             tolerance = 2e-3, check.attributes = FALSE)))
  fits(fit)
})

test("tnbreg supports row-specific limits, offsets, and predictions", {
  set.seed(513)
  n <- 450L
  d <- data.frame(x = rnorm(n), ll = sample(0:1, n, TRUE),
                  exposure = runif(n, .5, 2))
  mu <- exp(.2 + .3 * d$x + log(d$exposure))
  d$y <- stats::rnbinom(n, size = 2, mu = mu)
  while (any(d$y <= d$ll)) {
    at <- d$y <= d$ll
    d$y[at] <- stats::rnbinom(sum(at), size = 2, mu = mu[at])
  }
  fit <- tnbreg(d, y ~ x, ll = ll, exposure = exposure)
  stopifnot(length(fit$lower_limit) == nrow(d),
            fit$stats$alpha > 0,
            length(predict(fit, type = "n")) == nrow(d),
            near(predict(fit, type = "ir"),
                 exp(predict(fit, type = "xb") - log(d$exposure))))
})

test("tnbreg constant dispersion matches its conditional likelihood", {
  set.seed(515)
  n <- 300L
  d <- data.frame(x = rnorm(n), ll = rep(0L, n))
  mu <- exp(.3 + .4 * d$x)
  delta <- .7
  d$y <- stats::rnbinom(n, size = mu / delta, mu = mu)
  while (any(d$y <= d$ll)) {
    at <- d$y <= d$ll
    d$y[at] <- stats::rnbinom(sum(at), size = mu[at] / delta,
                              mu = mu[at])
  }
  fit <- tnbreg(d, y ~ x, ll = ll, dispersion = "constant")
  design <- stats::model.matrix(y ~ x, d)
  objective <- function(theta) {
    mean <- exp(drop(design %*% theta[1:2]))
    delta <- exp(theta[3])
    size <- mean / delta
    -sum(stats::dnbinom(d$y, size = size, mu = mean, log = TRUE) -
      stats::pnbinom(d$ll, size = size, mu = mean,
                     lower.tail = FALSE, log.p = TRUE))
  }
  reference <- stats::optim(c(0, 0, log(.5)), objective, method = "BFGS",
                            hessian = TRUE,
                            control = list(reltol = 1e-11, maxit = 1000))
  stopifnot(isTRUE(all.equal(unname(fit$coefficients[1:2]),
                             reference$par[1:2], tolerance = 2e-4)),
            isTRUE(all.equal(fit$stats$delta, exp(reference$par[3]),
                             tolerance = 2e-4)),
            isTRUE(all.equal(fit$stats$ll, -reference$value,
                             tolerance = 2e-7)),
            fit$dispersion == "constant",
            "delta" %in% fit$table$term)
})

test("tnbreg frequency weights match expanded observations", {
  set.seed(514)
  x <- rnorm(80)
  mu <- exp(.3 + .35 * x)
  y <- stats::rnbinom(80, size = 1.4, mu = mu)
  while (any(y == 0)) {
    at <- y == 0
    y[at] <- stats::rnbinom(sum(at), size = 1.4, mu = mu[at])
  }
  d <- data.frame(y = y, x = x, w = sample(1:3, 80, TRUE))
  expanded <- d[rep(seq_len(nrow(d)), d$w), ]
  weighted <- tnbreg(d, y ~ x, weight = w)
  reference <- tnbreg(expanded, y ~ x)
  stopifnot(near(weighted$coefficients, reference$coefficients),
            near(weighted$stats$ll, reference$stats$ll),
            near(weighted$vcov, reference$vcov))
})

test("tnbreg validates counts and lower truncation", {
  d <- data.frame(y = c(1, 2, 3, 4), x = 1:4, ll = c(0, 0, 2, 0))
  expect_error_like(tnbreg(d, y ~ x, ll = 1), "greater than")
  expect_error_like(tnbreg(transform(d, y = y + .2), y ~ x),
                    "whole numbers")
})

finish()
