library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)

test("linktest refits on the prediction and its square", {
  fit <- regress(mtcars, mpg ~ wt + hp)
  x <- linktest(fit)
  hat <- fitted(lm(mpg ~ wt + hp, mtcars))
  ref <- lm(mtcars$mpg ~ hat + I(hat^2))
  ok(near(unname(x$coefficients[c("_hat", "_hatsq")]),
          unname(coef(ref)[2:3])))
})

test("RESET and Breusch-Pagan match hand computations", {
  fit <- regress(mtcars, mpg ~ wt + hp)
  base <- lm(mpg ~ wt + hp, mtcars)
  h <- fitted(base)
  big <- lm(mpg ~ wt + hp + I(h^2) + I(h^3) + I(h^4), mtcars)
  ok(near(estat_ovtest(fit)$stats$f, anova(base, big)$F[2]))
  e2 <- residuals(base)^2 / mean(residuals(base)^2)
  aux <- lm(e2 ~ h)
  ok(near(estat_hettest(fit)$stats$chi2,
          sum((fitted(aux) - mean(e2))^2) / 2))
  expect_error_like(estat_ovtest(logit(mtcars, am ~ wt)), "regress")
})

test("kappa is 1 for perfect agreement and matches a 2 x 2 hand computation", {
  d <- data.frame(a = c(1, 1, 2, 2, 1, 2, 1, 1), b = c(1, 2, 2, 2, 1, 1, 1, 1))
  x <- kap(d, a, b)$stats
  po <- mean(d$a == d$b)
  pe <- sum(prop.table(table(d$a)) * prop.table(table(d$b)))
  ok(near(x$kappa, (po - pe) / (1 - pe)))
  ok(near(kap(d, a, a)$stats$kappa, 1))
})

test("ROC areas are Mann-Whitney statistics", {
  d <- data.frame(y = mtcars$am, s = -mtcars$wt, q = mtcars$qsec)
  x <- roctab(d, y, s)
  w <- wilcox.test(d$s[d$y == 1], d$s[d$y == 0], exact = FALSE)$statistic
  ok(near(x$stats$area, unname(w) / (13 * 19)))
  y <- roccomp(d, y, s, q)
  ok(near(y$table$area[1], x$stats$area), y$stats$df == 1)
})

test("stci median and restricted mean match survival", {
  lung <- transform(survival::lung, dead = status - 1)
  s <- stset(lung, time, failure = dead)
  km <- survival::survfit(survival::Surv(time, dead) ~ 1, lung,
                          conf.type = "log-log")
  ok(stci(s)$table$estimate == unname(summary(km)$table["median"]))
  rm <- summary(km, rmean = max(lung$time))$table
  ok(near(stci(s, rmean = TRUE)$table$estimate, unname(rm["rmean"])))
})

test("stcrreg matches survival::finegray with coxph", {
  mgus <- survival::mgus2
  mgus$etime <- with(mgus, ifelse(pstat == 1, ptime, futime))
  mgus$event <- with(mgus, ifelse(pstat == 1, 1, 2 * death))
  s <- stset(mgus, etime, failure = event, failure_values = 1)
  x <- stcrreg(s, age, compete = event == 2)
  mgus$status <- factor(mgus$event, 0:2, c("censor", "pcm", "death"))
  fg <- survival::finegray(survival::Surv(etime, status) ~ age, mgus,
                           etype = "pcm", timefix = FALSE)
  ref <- survival::coxph(survival::Surv(fgstart, fgstop, fgstatus) ~ age,
                         fg, weights = fgwt, ties = "breslow")
  ok(isTRUE(all.equal(unname(x$coefficients), unname(coef(ref)),
                      tolerance = 1e-6)))
  expect_error_like(stcrreg(s, age), "compete")
})

test("stcrreg variance stays close to the plain Lin-Wei sandwich", {
  mgus <- survival::mgus2
  mgus$etime <- with(mgus, ifelse(pstat == 1, ptime, futime))
  mgus$event <- with(mgus, ifelse(pstat == 1, 1, 2 * death))
  s <- stset(mgus, etime, failure = event, failure_values = 1)
  x <- stcrreg(s, age, compete = event == 2)
  mgus$status <- factor(mgus$event, 0:2, c("censor", "pcm", "death"))
  mgus$id <- seq_len(nrow(mgus))
  fg <- survival::finegray(survival::Surv(etime, status) ~ age + id, mgus,
                           etype = "pcm", id = id, timefix = FALSE)
  ref <- survival::coxph(survival::Surv(fgstart, fgstop, fgstatus) ~ age,
                         fg, weights = fgwt, cluster = id, ties = "breslow")
  ratio <- sqrt(x$vcov[1, 1]) / sqrt(ref$var[1, 1])
  ok(is.finite(ratio), ratio > 0.8, ratio < 1.25)
})

test("margins contrasts are differences of margins", {
  d <- transform(mtcars, cyl = factor(cyl))
  fit <- logit(d, am ~ wt + cyl)
  m <- margins(fit, cyl)$table$estimate
  x <- margins(fit, cyl, contrast = TRUE)
  ok(near(x$table$estimate, m[-1] - m[1]), x$tests$df == 2)
  expect_error_like(margins(fit, cyl, over = "gear"), "model")
  o <- margins(logit(d, am ~ wt + vs), over = "vs")
  ok(nrow(o$table) == 2)
  expect_error_like(margins(fit, contrast = TRUE), "contrast")
})

finish()
