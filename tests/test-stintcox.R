library(mStats)
source("harness/helpers.R")
ok <- function(...) stopifnot(...)

test("stintcox fits single-record interval-censored data", {
  if (!requireNamespace("icenReg", quietly = TRUE)) {
    cat("SKIP: optional package 'icenReg' is not installed\n")
  } else {
    set.seed(907)
    n <- 150L
    x <- stats::rnorm(n)
    event <- stats::rweibull(n, shape = 1.4, scale = exp(2 + .4 * x))
    lower <- upper <- event
    censor <- stats::runif(n, 4, 14)
    right <- event > censor
    lower[right] <- censor[right]
    upper[right] <- NA_real_
    left <- seq_len(12L)
    lower[left] <- 0
    upper[left] <- stats::runif(length(left), .5, 4)
    lower[149:150] <- c(NA_real_, 0)
    upper[149:150] <- NA_real_
    d <- data.frame(lower, upper, x)
    fit <- stintcox(d, lower, upper, x, bs_samples = 10L)
    ok(fit$command == "stintcox", fit$stats$n == 148,
       fit$bootstrap_samples == 10L, all(is.finite(fit$table$estimate)),
       all(is.finite(fit$table$se)))
    fits(fit)
    ok(length(predict(fit)) == 148L,
       length(predict(fit, type = "xb")) == 148L,
       all(is.finite(predict(fit, newdata = data.frame(x = c(-1, 0, 1))))))
    nohr <- stintcox(d, lower, upper, x, bs_samples = 0L, nohr = TRUE)
    ok(is.na(nohr$table$se[1]), nohr$eform == FALSE,
       all(is.finite(coef(nohr))))
    expect_error_like(stintcox(d, lower, upper, x, bs_samples = 1.5),
                      "nonnegative integer")
    expect_error_like(stintcox(transform(d, lower = 4, upper = 2),
                               lower, upper, x), "cannot exceed")
  }
})

finish()
