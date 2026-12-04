library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)

test("report accessors expose tables and statistics", {
  fit <- logistic(mtcars, am, wt)
  ok(identical(report_table(fit), fit$table),
     identical(report_stats(fit), fit$stats),
     identical(as.data.frame(fit), report_table(fit)))
  expect_error_like(report_table(data.frame()), "mStats report")
  expect_error_like(report_stats(data.frame()), "mStats report")
})

test("tidy method returns link-scale estimates and optional intervals", {
  fit <- logistic(mtcars, am, wt)
  out <- mStats:::tidy.mstats_fit(fit, conf.int = TRUE)
  ok(near(out$estimate[match(names(coef(fit)), out$term)], coef(fit)),
     all(c("std.error", "statistic", "p.value", "conf.low", "conf.high") %in%
           names(out)))
  ratio <- mStats:::tidy.mstats_fit(fit, exponentiate = TRUE)
  ok(near(ratio$estimate[match(names(coef(fit)), ratio$term)], exp(coef(fit))))
})

test("glance method returns model-level statistics", {
  fit <- regress(mtcars, mpg, wt)
  out <- mStats:::glance.mstats_fit(fit)
  ok(nrow(out) == 1L, out$nobs == nobs(fit),
     near(out$logLik, as.numeric(logLik(fit))),
     near(out$AIC, -2 * as.numeric(logLik(fit)) + 2 * length(coef(fit))),
     is.finite(out$BIC))
})

if (requireNamespace("broom", quietly = TRUE)) {
  test("registered broom methods dispatch", {
    fit <- logistic(mtcars, am, wt)
    ok(near(broom::tidy(fit)$estimate,
            mStats:::tidy.mstats_fit(fit)$estimate),
       nrow(broom::glance(fit)) == 1L)
  })
}

finish()
