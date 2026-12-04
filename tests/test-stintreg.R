library(mStats)
source("harness/helpers.R")
ok <- function(...) stopifnot(...)

test("stintreg fits interval and censoring endpoints", {
  set.seed(641)
  n <- 242L
  x <- stats::rnorm(n)
  event <- stats::rweibull(n, shape = 1.35, scale = exp(2 + .3 * x))
  lower <- upper <- event
  lower[1:24] <- 0
  upper[1:24] <- stats::runif(24, .5, 4)
  lower[25:72] <- event[25:72] * .75
  upper[25:72] <- event[25:72] * 1.25
  lower[73:120] <- event[73:120] * .8
  upper[73:120] <- NA_real_
  lower[241] <- upper[241] <- NA_real_
  lower[242] <- 0
  upper[242] <- NA_real_
  d <- data.frame(lower, upper, x,
                  id = rep(seq_len(60), length.out = n))

  fit <- stintreg(d, lower, upper, x, distribution = "weibull", nohr = TRUE)
  ref_lo <- d$lower
  ref_hi <- d$upper
  keep <- !(is.na(ref_lo) & is.na(ref_hi)) &
    !(ref_lo == 0 & is.na(ref_hi))
  ref_lo <- ref_lo[keep]
  ref_hi <- ref_hi[keep]
  ref_lo[is.na(ref_lo) | ref_lo == 0] <- -Inf
  ref_hi[is.na(ref_hi)] <- Inf
  ref_data <- d[keep, ]
  ref_data$y <- survival::Surv(ref_lo, ref_hi, type = "interval2")
  ref <- survival::survreg(y ~ x, data = ref_data, dist = "weibull")
  aft_fit <- stintreg(d, lower, upper, x, time = TRUE)
  ok(near(coef(aft_fit)[names(ref$coefficients)], ref$coefficients),
     near(coef(aft_fit)["/ln_p"], -log(ref$scale)),
     fit$stats$uncensored == 120, fit$stats$left_censored == 24,
     fit$stats$right_censored == 48, fit$stats$interval_censored == 48,
     fit$stats$n == 240)
  # With nohr=TRUE, the Weibull PH slope is the log hazard ratio.
  ok(near(coef(fit)["x"], -ref$coefficients["x"] / ref$scale))
  pred <- predict(fit, type = "time")
  ref_pred <- stats::predict(ref, newdata = ref_data, type = "response")
  ok(near(pred, ref_pred))
  ok(length(predict(fit, newdata = data.frame(x = c(-1, 0, 1)))) == 3L,
     near(predict(fit, newdata = data.frame(x = c(-1, 0, 1)), type = "xb"),
          stats::predict(ref, newdata = data.frame(x = c(-1, 0, 1)),
                         type = "lp")))
  tratio <- stintreg(d, lower, upper, x, time = TRUE, tratio = TRUE)
  ok(near(tratio$table$estimate[tratio$table$term == "x"],
          exp(ref$coefficients["x"])))

  zero_as_missing <- d
  zero_as_missing$lower[1:24] <- NA_real_
  alt <- stintreg(zero_as_missing, lower, upper, x, nohr = TRUE)
  ok(near(coef(alt), coef(fit)))
  clustered <- stintreg(d, lower, upper, x, cluster = id)
  ok(clustered$stats$clusters == 60,
     clustered$stats$test == "Wald",
     any(abs(clustered$table$se - fit$table$se) > 1e-7))
  fits(fit)
  fits(clustered)
  weighted <- transform(d, fw = 2L)
  fw_fit <- stintreg(weighted, lower, upper, x, weight = fw, nohr = TRUE)
  duplicated <- stintreg(rbind(d, d), lower, upper, x, nohr = TRUE)
  ok(near(coef(fw_fit), coef(duplicated)), fw_fit$stats$n == 480)
  other <- lapply(c("exponential", "lognormal", "loglogistic"), function(dist) {
    stintreg(d, lower, upper, x, distribution = dist)
  })
  ok(all(vapply(other, function(model) is.finite(model$stats$ll), TRUE)),
     all(vapply(other, function(model) length(predict(model)) == 240L, TRUE)))
  expect_error_like(stintreg(d, lower, upper, x, distribution = "gompertz"),
                    "distribution")
  expect_error_like(stintreg(d, lower, upper, x, time = TRUE, nohr = TRUE),
                    "nohr")
  expect_error_like(stintreg(transform(d, lower = 4, upper = 2),
                             lower, upper, x), "cannot exceed")
})

finish()
