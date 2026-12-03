# Timings on simulated data (fixed seed), so they need no downloads.

speed_data <- function(n) {
  set.seed(20261201)
  d <- data.frame(
    id = seq_len(n), group = sample(letters[1:5], n, TRUE),
    exposed = stats::rbinom(n, 1, 0.4), x = stats::rnorm(n),
    z = stats::runif(n), time = stats::rexp(n, 0.1) + 0.01,
    set = rep(seq_len(ceiling(n / 5)), each = 5, length.out = n))
  eta <- -0.5 + 0.7 * d$exposed + 0.4 * d$x
  d$case <- stats::rbinom(n, 1, stats::plogis(eta))
  d$count <- stats::rnbinom(n, size = 2, mu = exp(eta))
  d$y <- eta + stats::rnorm(n)
  d$level <- cut(d$y, c(-Inf, -1, 0, Inf), labels = c("low", "mid", "high"))
  d
}

speed_results <- function(sizes = c(1000, 100000)) {
  rows <- list()
  for (n in sizes) {
    d <- speed_data(n)
    s <- stset(d, time, failure = case)
    time_it <- function(command, code, reference = NULL) {
      run <- function(expression, env) {
        stats::median(vapply(1:3, function(i) {
          system.time(suppressWarnings(eval(expression, env)))[["elapsed"]]
        }, numeric(1)))
      }
      mine <- run(substitute(code), parent.frame())
      other <- if (!missing(reference)) {
        run(substitute(reference), parent.frame())
      } else NA_real_
      rows[[length(rows) + 1L]] <<- data.frame(
        command = command, rows = format(n, scientific = FALSE),
        seconds = sprintf("%.3f", mine),
        reference = if (is.na(other)) "" else sprintf("%.3f", other))
    }
    time_it("describe", describe(d))
    time_it("codebook", codebook(d))
    time_it("summ, detail", summ(d, x, y, detail = TRUE), summary(d[c("x", "y")]))
    time_it("tab", tab(dplyr::group_by(d, case), group, chi2 = TRUE),
            chisq.test(table(d$group, d$case)))
    time_it("tabstat", tabstat(dplyr::group_by(d, group), x, y))
    time_it("collapse_data", collapse_data(dplyr::group_by(d, group), x = mean(x)),
            aggregate(x ~ group, d, mean))
    time_it("merge_data", merge_data(d, data.frame(group = letters[1:5],
            w = 1:5), by = group, type = "m:1", report = FALSE),
            merge(d, data.frame(group = letters[1:5], w = 1:5)))
    time_it("cc", cc(d, case, exposed, by = group),
            mantelhaen.test(table(d$exposed, d$case, d$group)))
    time_it("ttest", ttest(d, y, by = exposed), t.test(y ~ exposed, d))
    time_it("ranksum", ranksum(d, y, by = exposed),
            wilcox.test(y ~ exposed, d))
    time_it("anova_model", anova_model(d, y ~ group * exposed),
            summary(aov(y ~ group * factor(exposed), d)))
    time_it("pwcorr", pwcorr(d, x, y, z, sig = TRUE), cor(d[c("x", "y", "z")]))
    time_it("regress", regress(d, y, x, z, exposed),
            summary(lm(y ~ x + z + exposed, d)))
    time_it("logit", logit(d, case, x, exposed),
            summary(glm(case ~ x + exposed, binomial, d)))
    time_it("poisson_reg", poisson_reg(d, count, x, exposed),
            summary(glm(count ~ x + exposed, poisson, d)))
    time_it("nbreg", nbreg(d, count, x, exposed),
            MASS::glm.nb(count ~ x + exposed, d))
    time_it("ologit", ologit(d, level, x, exposed),
            MASS::polr(level ~ x + exposed, d, Hess = TRUE))
    time_it("mlogit", mlogit(d, level, x, exposed),
            nnet::multinom(level ~ x + exposed, d, trace = FALSE))
    time_it("clogit_reg", clogit_reg(d, case, x, exposed, group = set))
    fit <- logit(d, case, x, exposed)
    time_it("margins, dydx", margins(fit, dydx = c("x", "exposed")))
    time_it("stcox", stcox(s, x, exposed),
            survival::coxph(survival::Surv(time, case) ~ x + exposed, d,
                            ties = "breslow"))
    time_it("streg", streg(s, x, exposed),
            survival::survreg(survival::Surv(time, case) ~ x + exposed, d))
    time_it("sts_test", sts_test(s, exposed),
            survival::survdiff(survival::Surv(time, case) ~ exposed, d))
    time_it("sts_list", sts_list(s),
            survival::survfit(survival::Surv(time, case) ~ 1, d))
  }
  do.call(rbind, rows)
}
