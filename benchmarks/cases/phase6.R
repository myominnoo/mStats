# Survival analysis: printed output from Stata's survival manual.

st_term <- function(fit, name,
                    columns = c("estimate", "se", "lower", "upper")) {
  row <- fit$table[fit$table$term == name, ]
  if (nrow(row) != 1L) stop("no single term ", name)
  unlist(row[columns])
}

block("stset-1", "stset", "[ST] stsplit and strate examples (diet data)", {
  d <- stata_data("diet")
  x <- stset(d, dox, failure = fail, origin = dob, enter = doe, id = id,
             scale = 365.25)
  stata("subjects, failures, time", c("337", "80", "4,603.669"),
        c(sum(x$`_st`), sum(x$`_d`), sum(x$`_t` - x$`_t0`)))
  stata("entry and exit", c("30.07529", "69.99863"),
        c(min(x$`_t0`), max(x$`_t`)))
  stata("subject 1", c("49.615332", "61.908282"),
        unlist(x[x$id == 1, c("_t0", "_t")]))
  y <- stset(d, dox, failure = fail, failure_values = c(1, 3, 13),
             origin = dob, enter = doe, id = id, scale = 365.25)
  stata("coded failures", "46", sum(y$`_d`))
  s <- stsplit(x, ageband, at = seq(40, 70, 10))
  stata("episodes created", "418", nrow(s) - nrow(x))
  one <- s[s$id == 1, ]
  stata("split times", c("49.615332", "50", "60", "50", "60", "61.908282"),
        c(one$`_t0`, one$`_t`))
  same_as("bands", c(40, 50, 60), one$ageband)
})

block("strate-1", "strate", "[ST] strate, example 1", {
  d <- stset(stata_data("diet"), dox, failure = fail,
             failure_values = c(1, 3, 13), origin = dob, enter = doe,
             id = id, scale = 365.25)
  s <- stsplit(d, ageband, at = seq(40, 70, 10), after = dob, trim = TRUE)
  x <- strate(s, ageband, per = 1000)
  stata("records", "729", x$reports[[1]]$records)
  stata("D", c("6", "18", "22"), x$table$d)
  stata("Y", c("0.9070", "2.1070", "1.4933"), x$table$y)
  stata("rate", c("6.6152", "8.5428", "14.7325"), x$table$rate)
  stata("lower", c("2.9719", "5.3823", "9.7007"), x$table$lower)
  stata("upper", c("14.7246", "13.5591", "22.3746"), x$table$upper)
})

block("sts-1", "sts_list", "[ST] sts list and sts, Stanford heart data", {
  d <- stata_data("stan3")
  d <- stset(d, t1, failure = died, id = id)
  x <- sts_list(d)$table
  stata("risk", c("103", "102", "99", "96"), x$risk[1:4])
  stata("fail", c("1", "3", "3", "1"), x$fail[1:4])
  stata("survivor", c("0.9903", "0.9612", "0.9320", "0.9223"),
        x$estimate[1:4])
  stata("se", c("0.0097", "0.0190", "0.0248", "0.0264"), x$se[1:4])
  stata("lower", c("0.9331", "0.8998", "0.8627", "0.8507"), x$lower[1:4])
  stata("upper", c("0.9986", "0.9852", "0.9670", "0.9604"), x$upper[1:4])
  last <- x[nrow(x), ]
  stata("end", c("1799", "1", "0.1519", "0.0493", "0.0713", "0.2606"),
        unlist(last[c("time", "risk", "estimate", "se", "lower", "upper")]))
  y <- sts_list(d, by = posttran)$table
  first <- y[y$group == y$group[1], ]
  stata("group 0 survivor", c("0.9903", "0.9603", "0.9293"),
        first$estimate[1:3])
  stata("group 0 lost", c("3", "3", "3"), first$lost[1:3])
  second <- y[y$group != y$group[1], ]
  stata("group 1 late entry", c("1", "0", "0", "-3"),
        unlist(second[1, c("time", "risk", "fail", "lost")]))
})

block("sts-test-1", "sts_test", "[ST] sts test, examples 1-5", {
  d <- stata_data("stan3")
  d$group <- ifelse(d$year <= 69, 1, ifelse(d$year <= 72, 2, 3))
  d <- stset(d, t1, failure = died, id = id)
  x <- sts_test(d, posttran)
  stata("expected", c("31.20", "43.80"), x$table$expected)
  stata("log-rank", c("0.13", "0.7225"), unlist(x$stats[c("chi2", "p")]))
  x <- sts_test(d, posttran, strata = group)
  stata("stratified expected", c("31.51", "43.49"), x$table$expected)
  stata("stratified", c("0.20", "0.6547"), unlist(x$stats[c("chi2", "p")]))
  cases <- list(
    wilcoxon = list(c("0.14", "0.7083"), "-85", c("0.22", "0.6385")),
    tware = list(c("0.12", "0.7293"), "-9.3375685", c("0.21", "0.6464")),
    peto = list(c("0.15", "0.6979"), "-.86708453", c("0.43", "0.5129")))
  for (test in names(cases)) {
    x <- sts_test(d, posttran, test = test)
    stata(test, cases[[test]][[1]], unlist(x$stats[c("chi2", "p")]))
    stata(paste(test, "rank sum"), cases[[test]][[2]], x$table$rank_sum[1])
    x <- sts_test(d, posttran, test = test, strata = group)
    stata(paste(test, "stratified"), cases[[test]][[3]],
          unlist(x$stats[c("chi2", "p")]))
  }
})

block("stcox-1", "stcox", "[ST] stcox, examples 1-3", {
  d <- stset(stata_data("kva"), failtime)
  x <- stcox(d, load, bearings)
  stata("model", c("12", "12", "896", "23.39", "-8.577853"), unlist(
    x$stats[c("n", "failures", "time_at_risk", "chi2", "ll")]))
  stata("load", c("1.52647", ".2188172", "1.152576", "2.021653"),
        st_term(x, "load"))
  stata("bearings", c(".0636433", ".0746609", ".0063855", ".6343223"),
        st_term(x, "bearings"))
  x <- stcox(d, load, bearings, nohr = TRUE)
  stata("coefficients", c(".4229578", ".1433485", ".1419999", ".7039157"),
        st_term(x, "load"))
  d <- stset(stata_data("drugtr"), studytime, failure = died)
  x <- stcox(d, drug, age)
  stata("drug trial", c("48", "31", "744", "33.18", "-83.323546"), unlist(
    x$stats[c("n", "failures", "time_at_risk", "chi2", "ll")]))
  stata("drug", c(".1048772", ".0477017", ".0430057", ".2557622"),
        st_term(x, "drug"))
  stata("age", c("1.120325", ".0417711", "1.041375", "1.20526"),
        st_term(x, "age"))
})

block("stcurve-strata-1", "stcurve", "survival::survfit stratified Cox reference", {
  d <- transform(survival::lung, dead = status - 1)
  s <- stset(d, time, failure = dead)
  fit <- stcox(s, age, strata = sex)
  curve <- stcurve(fit, at = list(age = 65), times = c(100, 300, 500))
  reference_fit <- survival::coxph(
    survival::Surv(time, dead) ~ age + survival::strata(sex), d,
    ties = "breslow")
  reference <- unlist(lapply(1:2, function(stratum) {
    summary(survival::survfit(
      reference_fit,
      newdata = data.frame(age = 65, sex = stratum)),
      times = c(100, 300, 500), extend = TRUE)$surv
  }))
  against("stratified survival curves", reference, curve$estimate)
  same_as("stratum labels",
          rep(c("Stratum 1 - Profile 1", "Stratum 2 - Profile 1"),
              each = 3),
          curve$profile, kind = "package")
})

block("stcurve-hazard-kernel", "stcurve",
      "independent weighted kernel calculation", {
  d <- transform(survival::lung, dead = status - 1)
  s <- stset(d, time, failure = dead)
  fit <- stcox(s, age, sex, ties = "breslow")
  at <- data.frame(age = 65, sex = 1)
  times <- c(100, 300, 500)
  bandwidth <- 100
  curve <- stcurve(fit, at = at, times = times, type = "hazard",
                   bandwidth = bandwidth)
  baseline <- survival::basehaz(fit$cox, centered = FALSE)
  increment <- diff(c(0, baseline$hazard))
  multiplier <- exp(sum(as.numeric(at) * coef(fit)))
  epan <- function(u) .75 * pmax(1 - u^2, 0) * (abs(u) <= 1)
  direct <- drop(epan(outer(times, baseline$time, "-") / bandwidth) %*%
                   (increment * multiplier)) / bandwidth +
    drop(epan(outer(times, -baseline$time, "+") / bandwidth) %*%
           (increment * multiplier)) / bandwidth
  against("smoothed Cox hazard", direct, curve$estimate)
})

block("sts-generate-cox-adjusted", "sts_generate",
      "survival::basehaz Cox reference", {
  d <- transform(survival::lung, dead = status - 1)
  s <- stset(d, time, failure = dead)
  fit <- stcox(s, age, ties = "breslow")
  adjusted <- sts_generate(s, type = "s", fit = fit, at = list(age = 0))
  baseline <- survival::basehaz(fit$cox, centered = FALSE)
  at_time <- findInterval(s$time[fit$model$rows], baseline$time)
  hazard <- ifelse(at_time == 0, 0,
                   baseline$hazard[pmax(at_time, 1L)])
  against("Cox-adjusted survival", exp(-hazard),
          adjusted[["_sts"]][fit$model$rows])
  adjusted_failure <- sts_generate(
    s, type = "f", fit = fit, at = list(age = 0))
  against("Cox-adjusted failure", 1 - exp(-hazard),
          adjusted_failure[["_failure"]][fit$model$rows])
  increment <- diff(c(0, baseline$hazard))
  event <- match(s$time[fit$model$rows], baseline$time)
  expected_hazard <- numeric(length(event))
  observed <- !is.na(event)
  expected_hazard[observed] <- increment[event[observed]]
  adjusted_hazard <- sts_generate(
    s, type = "h", fit = fit, at = list(age = 0))
  against("Cox-adjusted hazard", expected_hazard,
          adjusted_hazard[["_hazard"]][fit$model$rows])
})

block("streg-1", "streg", "[ST] streg, examples 1-4", {
  d <- stset(stata_data("kva"), failtime)
  x <- streg(d, load, bearings)
  stata("model", c("30.27", "5.6934189"), unlist(x$stats[c("chi2", "ll")]))
  stata("load", c("1.599315", ".1883807", "1.269616", "2.014631"),
        st_term(x, "load"))
  stata("bearings", c(".1887995", ".1312109", ".0483546", ".7371644"),
        st_term(x, "bearings"))
  stata("constant", c("2.51e-20", "2.66e-19", "2.35e-29", "2.68e-11"),
        st_term(x, "(Intercept)"))
  stata("ln_p", c("2.051552", ".2317074", "1.597414", "2.505691"),
        st_term(x, "/ln_p"))
  stata("p", c("7.779969", "1.802677", "4.940241", "12.25202"),
        st_term(x, "p"))
  stata("1/p", c(".1285352", ".0297826", ".0816192", ".2024193"),
        st_term(x, "1/p"))
  x <- streg(d, load, bearings, nohr = TRUE)
  stata("PH coefficients", c(".4695753", ".1177884", ".2387143",
                             ".7004363"), st_term(x, "load"))
  x <- streg(d, load, bearings, time = TRUE)
  stata("AFT load", c("-.060357", ".0062214", "-.0725507", "-.0481632"),
        st_term(x, "load"))
  stata("AFT constant", c("5.80104", ".1752301", "5.457595", "6.144485"),
        st_term(x, "(Intercept)"))
  # several failures per subject are kept
  raw <- stata_data("mfail3")
  m <- stset(raw, t, failure = d, id = id, exit = Inf, time0 = t0)
  x <- streg(m, x1, x2, vce = "robust")
  stata("clustered model", c("926", "1734", "808", "435,444", "154.45",
                             "-1326.4449"), unlist(x$stats[c(
    "subjects", "n", "failures", "time_at_risk", "chi2", "ll")]))
  stata("clustered x1", c("2.240069", ".1812848", "1.911504", "2.625111"),
        st_term(x, "x1"))
  x <- streg(m, x1, x2, distribution = "exponential", vce = "robust")
  stata("exponential", c("166.92", "-1341.5893"),
        unlist(x$stats[c("chi2", "ll")]))
  stata("exponential x2", c(".3037259", ".0462489", ".2253552", ".4093511"),
        st_term(x, "x2"))
})

# survreg uses the density of time; Stata that of log time
block("streg-2", "streg", "survival::survreg and flexsurv", {
  d <- survival::lung
  d$dead <- d$status - 1
  s <- stset(d, time, failure = dead)
  jacobian <- sum(d$dead * log(d$time))
  tight <- survival::survreg.control(rel.tolerance = 1e-14, maxiter = 100)
  for (name in c("exponential", "weibull", "lognormal", "loglogistic")) {
    x <- streg(s, age, sex, distribution = name, time = TRUE)
    r <- survival::survreg(survival::Surv(time, dead) ~ age + sex, d,
                           dist = name, control = tight)
    against(paste(name, "coefficients"), stats::coef(r),
            x$coefficients[1:3], 1e-5)
    against(paste(name, "log likelihood"), r$loglik[2] + jacobian,
            x$stats$ll, 1e-8)
  }
  x <- streg(s, age, sex, distribution = "gompertz")
  r <- flexsurv::flexsurvreg(survival::Surv(time, dead) ~ age + sex,
                             data = d, dist = "gompertz",
                             control = list(reltol = 1e-14, maxit = 1000))
  against("gompertz log likelihood", r$loglik + jacobian, x$stats$ll, 1e-7)
  estimates <- r$res[, "est"]
  against("gompertz coefficients", estimates[c("age", "sex")],
          x$coefficients[c("age", "sex")], 1e-3)
  against("gompertz shape", estimates["shape"], x$coefficients["/gamma"],
          1e-3)
})

block("sts-2", "sts_list", "survival::survfit and survdiff", {
  d <- survival::lung
  d$dead <- d$status - 1
  s <- stset(d, time, failure = dead)
  x <- sts_list(s)$table
  r <- summary(survival::survfit(survival::Surv(time, dead) ~ 1, d,
                                 conf.type = "log-log"), times = x$time)
  against("Kaplan-Meier", r$surv, x$estimate)
  against("Greenwood standard errors", r$std.err[x$estimate > 0],
          x$se[x$estimate > 0])
  against("log-log limits", stats::na.omit(r$lower[x$estimate < 1]),
          stats::na.omit(x$lower))
  t <- sts_test(s, sex)
  r <- survival::survdiff(survival::Surv(time, dead) ~ sex, d)
  against("log-rank", r$chisq, t$stats$chi2)
  c1 <- stcox(s, age, sex, ties = "efron", nohr = TRUE)
  r <- survival::coxph(survival::Surv(time, dead) ~ age + sex, d,
                       ties = "efron")
  against("Efron ties", stats::coef(r), c1$coefficients, 1e-6)
})
