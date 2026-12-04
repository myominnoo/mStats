library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)

lung <- survival::lung
lung$dead <- lung$status - 1
s <- stset(lung, time, failure = dead)

test("stset builds the survival columns", {
  ok(identical(s$`_t`, as.numeric(lung$time)), all(s$`_t0` == 0),
     sum(s$`_d`) == sum(lung$dead))
  d <- data.frame(t = c(5, 0, NA, 8), x = c(1, 1, 1, NA))
  y <- stset(d, t, failure = x)
  ok(identical(y$`_st`, c(1L, 0L, 0L, 1L)), y$`_d`[4] == 0)
})

test("records of one subject chain together and stop at the failure", {
  d <- data.frame(id = c(1, 1, 1, 2), t = c(2, 5, 9, 4), e = c(0, 1, 0, 1))
  y <- stset(d, t, failure = e, id = id)
  ok(identical(y$`_t0`, c(0, 2, NA, 0)), identical(y$`_st`, c(1L, 1L, 0L, 1L)))
  all <- stset(d, t, failure = e, id = id, exit = Inf)
  ok(sum(all$`_st`) == 4)
  expect_error_like(stset(rbind(d, d[1, ]), t, failure = e, id = id),
                    "same time")
})

test("splitting keeps time at risk, failures and the model fit", {
  d <- transform(lung, id = seq_along(time))
  y <- stset(d, time, failure = dead, id = id)
  z <- stsplit(y, band, every = 100)
  ok(near(sum(z$`_t` - z$`_t0`), sum(y$`_t` - y$`_t0`)),
     sum(z$`_d`) == sum(y$`_d`), nrow(z) > nrow(y))
  ok(near(coef(stcox(z, age, sex)), coef(stcox(y, age, sex))),
     near(coef(streg(z, age, sex)), coef(streg(y, age, sex))),
     near(sts_list(z)$table$estimate, sts_list(y)$table$estimate),
     near(sts_test(z, sex)$stats$chi2, sts_test(y, sex)$stats$chi2))
})

test("Cox models agree with survival", {
  a <- stcox(s, age, sex)
  r <- survival::coxph(survival::Surv(time, dead) ~ age + sex, lung,
                       ties = "breslow")
  ok(near(coef(a), coef(r)), near(a$table$estimate, unname(exp(coef(r)))))
  ok(nrow(stcox(s, age, strata = sex)$table) == 1)
  v <- stcox(s, age, sex, vce = "robust")
  ok(v$stats$test == "Wald")
  e <- stcox(s, age, ties = "exactp")
  ok(is.finite(e$stats$ll))
  p <- predict(a)
  ok(length(p) == nrow(lung), near(p[1], exp(sum(coef(a) * c(74, 1)))))
})

test("parametric models predict sensible values", {
  for (name in c("exponential", "weibull", "gompertz", "lognormal",
                 "loglogistic")) {
    x <- streg(s, age, sex, distribution = name)
    median <- predict(x, type = "time")
    surv <- predict(x, type = "surv")
    ok(all(median > 0), all(surv > 0 & surv <= 1))
    # the survivor probability at the median is one half
    d <- s
    d$`_t` <- median
    ok(near(predict(x, newdata = d, type = "surv"), rep(0.5, nrow(d))))
  }
  expect_error_like(streg(s, age, distribution = "gompertz", time = TRUE),
                    "no accelerated")
})

test("survivor functions handle requested times and groups", {
  x <- sts_list(s, by = sex, at = c(0, 100, 500))
  ok(nrow(x$table) == 6, x$table$estimate[1] == 1)
  r <- summary(survival::survfit(survival::Surv(time, dead) ~ sex, lung),
               times = c(100, 500))
  ok(near(x$table$estimate[c(2, 3, 5, 6)], r$surv))
  h <- sts_list(s, cumhaz = TRUE)$table
  ok(!is.unsorted(h$estimate))
  png(tempfile())
  drawn <- sts_graph(s, by = sex, ci = TRUE)
  sts_graph(s, cumhaz = TRUE, main = "Hazard")
  dev.off()
  ok(nrow(drawn) > 0)
})

test("sts_generate aligns step estimates with declared records", {
  d <- stset(transform(mtcars, dead = am), mpg, failure = dead)
  generated_survival <- sts_generate(d)
  generated_hazard <- sts_generate(d, type = "cumhaz", name = "hazard")
  ok("_sts" %in% names(generated_survival), "hazard" %in% names(generated_hazard),
     all(generated_survival$`_sts` >= 0 & generated_survival$`_sts` <= 1),
     all(generated_hazard$hazard >= 0))
})

test("sts_generate creates related functions and grouped values", {
  surv <- sts_generate(s, type = "s")
  fail <- sts_generate(s, type = "f")
  se <- sts_generate(s, type = "se(s)")
  se_fail <- sts_generate(s, type = "se(f)")
  hazard <- sts_generate(s, type = "h")
  cumhaz <- sts_generate(s, type = "na")
  risk <- sts_generate(s, type = "n")
  events <- sts_generate(s, type = "d")
  grouped <- sts_generate(s, type = "s", by = sex)
  ok(near(surv$`_sts` + fail$`_failure`, rep(1, nrow(s))),
     near(se$`_se_sts`, se_fail$`_se_failure`),
     all(hazard$`_hazard` >= 0, cumhaz$`_cumhaz` >= 0,
         risk$`_at_risk` >= 0, events$`_failures` >= 0),
     any(grouped$`_sts` != surv$`_sts`, na.rm = TRUE))
  ci_lower <- sts_generate(s, type = "lb(s)")
  ci_upper <- sts_generate(s, type = "ub(s)")
  ok(all(ci_lower$`_lb_sts` <= ci_upper$`_ub_sts`, na.rm = TRUE))
})

test("sts_generate supports Cox-adjusted and stratified functions", {
  fit <- stcox(s, age, ties = "breslow")
  adjusted <- sts_generate(s, type = "s", fit = fit, at = list(age = 0))
  baseline <- survival::basehaz(fit$cox, centered = FALSE)
  rows <- fit$model$rows
  event_index <- findInterval(s$time[rows], baseline$time)
  expected <- exp(-ifelse(event_index == 0, 0,
                          baseline$hazard[pmax(event_index, 1L)]))
  ok(near(adjusted[["_sts"]][rows], expected),
     all(is.na(adjusted[["_sts"]][-rows])))
  failure <- sts_generate(s, type = "f", fit = fit, at = list(age = 0))
  ok(near(failure[["_failure"]][rows], 1 - expected))

  stratified <- stcox(s, age, strata = sex, ties = "breslow")
  adjusted_by_stratum <- sts_generate(
    s, type = "s", fit = stratified, at = list(age = 0))
  stratified_baseline <- survival::basehaz(stratified$cox, centered = FALSE)
  for (level in 1:2) {
    use <- intersect(stratified$model$rows, which(s$sex == level))
    baseline <- stratified_baseline[
      stratified_baseline$strata == paste0("s=", level), ]
    at_time <- findInterval(s$time[use], baseline$time)
    reference <- exp(-ifelse(at_time == 0, 0,
                             baseline$hazard[pmax(at_time, 1L)]))
    ok(near(adjusted_by_stratum[["_sts"]][use], reference))
  }
  expect_error_like(sts_generate(s, type = "se(s)", fit = fit),
                    "only survival, failure, or hazard")
  expect_error_like(sts_generate(s, fit = fit, at = list(age = c(0, 1))),
                    "one named covariate profile")
})

test("stvary reports within-subject change and missingness", {
  d <- data.frame(
    id = c(1, 1, 2, 2, 3, 3), t = c(1, 2, 1, 2, 1, 2),
    event = c(0, 1, 0, 1, 0, 1), stable = c("a", "a", "b", "b", "c", "c"),
    changing = c(1, 2, 1, 1, 3, 4),
    mixed_na = c(1, NA, 1, 1, NA, 2), all_na = rep(NA_real_, 6)
  )
  multi_s <- stset(d, t, failure = event, id = id)
  x <- stvary(multi_s)
  ok(identical(x$table$variable, c("id", "t", "event", "stable",
                                   "changing", "mixed_na", "all_na")),
     x$table$constant[x$table$variable == "changing"] == 1,
     x$table$varying[x$table$variable == "changing"] == 2,
     x$table$never_missing[x$table$variable == "mixed_na"] == 1,
     x$table$sometimes_missing[x$table$variable == "mixed_na"] == 2,
     x$table$always_missing[x$table$variable == "all_na"] == 3)
  chosen <- stvary(multi_s, stable, changing)
  ok(identical(chosen$table$variable, c("stable", "changing")),
     length(shown(chosen)) > 0)
})

test("stcurve agrees with model-based survival predictions", {
  cox <- stcox(s, age, sex, ties = "breslow")
  profile <- data.frame(age = 74, sex = 1)
  times <- c(100, 300, 500)
  png(tempfile())
  curve <- stcurve(cox, at = profile, times = times)
  dev.off()
  reference_fit <- survival::coxph(survival::Surv(time, dead) ~ age + sex,
                                   lung, ties = "breslow")
  reference <- summary(survival::survfit(reference_fit, newdata = profile),
                       times = times, extend = TRUE)$surv
  ok(nrow(curve) == length(times), near(curve$estimate, reference),
     identical(curve$profile, rep("Profile 1", length(times))))
  reg <- streg(s, age, sex, distribution = "weibull")
  eta <- predict(reg, newdata = profile, type = "xb")
  shape <- exp(reg$coefficients[["/ln_p"]])
  expected <- exp(-exp(eta) * times^shape)
  png(tempfile())
  got <- stcurve(reg, at = profile, times = times)
  dev.off()
  ok(near(got$estimate, expected))
  png(tempfile())
  two <- stcurve(cox, at = list(sex = c(1, 2)), times = times,
                 type = "failure")
  dev.off()
  ok(length(unique(two$profile)) == 2,
     all(two$estimate >= 0 & two$estimate <= 1))
  stratified <- stcox(s, age, strata = sex)
  png(tempfile())
  stratified_curve <- stcurve(stratified, at = list(age = 65), times = times)
  dev.off()
  stratified_reference <- survival::coxph(
    survival::Surv(time, dead) ~ age + survival::strata(sex), lung,
    ties = "breslow")
  for (stratum in 1:2) {
    reference <- summary(survival::survfit(
      stratified_reference, newdata = data.frame(age = 65, sex = stratum)),
      times = times, extend = TRUE)$surv
    actual <- stratified_curve$estimate[
      stratified_curve$profile == paste("Stratum", stratum, "- Profile 1")]
    ok(near(actual, reference))
  }
  ok(nrow(stratified_curve) == 2L * length(times))
  png(tempfile())
  hazard <- stcurve(cox, at = profile, times = times, type = "hazard",
                    bandwidth = 10)
  dev.off()
  baseline <- survival::basehaz(cox$cox, centered = FALSE)
  increments <- diff(c(0, baseline$hazard))
  multiplier <- exp(sum(as.numeric(profile) * coef(cox)))
  u <- outer(times, baseline$time, "-") / 10
  reflected <- outer(times, -baseline$time, "+") / 10
  epan <- function(z) .75 * pmax(1 - z^2, 0) * (abs(z) <= 1)
  manual <- drop(epan(u) %*% (increments * multiplier)) / 10 +
    drop(epan(reflected) %*% (increments * multiplier)) / 10
  ok(near(hazard$estimate, manual), all(hazard$estimate >= 0))
  png(tempfile())
  two_hazards <- stcurve(cox, at = list(sex = c(1, 2)), times = times,
                         type = "hazard", bandwidth = 10,
                         kernel = "gaussian")
  dev.off()
  ratio <- two_hazards$estimate[1:3] / two_hazards$estimate[4:6]
  ok(max(ratio) - min(ratio) < 1e-10)
  expect_error_like(stcurve(cox, type = "hazard", bandwidth = 0),
                    "positive finite")
})

test("no failures, one group and empty data do not crash", {
  d <- data.frame(t = 1:5, e = 0, g = 1)
  y <- stset(d, t, failure = e)
  for (x in list(sts_list(y), sts_test(y, g), strate(y), strate(y, g),
                 sts_list(y[0, ]))) {
    ok(length(shown(x)) > 0)
  }
  expect_error_like(stcox(y, g), "no failures")
  expect_error_like(streg(y, g), "no failures")
  expect_error_like(stcox(lung, age), "stset")
  expect_error_like(stsplit(y, band, every = 1), "id")
})

test("a Cox model without usable predictors reports the null model", {
  null <- stcox(s)
  ok(length(coef(null)) == 0, is.finite(null$stats$ll),
     length(shown(null)) > 0)
  constant <- stcox(transform(s, one = 1), one)
  ok(has(shown(constant), "(omitted)"), near(constant$stats$ll, null$stats$ll))
})

test("reports fit narrow consoles", {
  fits(sts_list(s, by = sex, max_rows = 3))
  fits(sts_test(s, sex, test = "peto"))
  fits(strate(s, sex, per = 1000))
  fits(stcox(s, age, sex))
  fits(streg(s, age, sex))
})

finish()
