library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)

fit <- logistic(mtcars, am ~ wt + hp)
g <- glm(am ~ wt + hp, binomial, mtcars)

test("logistic residuals match glm when every pattern is unique", {
  cars <- mtcars[rownames(mtcars) != "Merc 280C", ]
  fit_cars <- logistic(cars, am ~ wt + hp)
  g_cars <- glm(am ~ wt + hp, binomial, cars)
  ok(isTRUE(all.equal(unname(predict(fit_cars, type = "pearson")),
                      unname(residuals(g_cars, "pearson")), tolerance = 1e-6)),
     isTRUE(all.equal(unname(predict(fit_cars, type = "deviance")),
                      unname(residuals(g_cars, "deviance")), tolerance = 1e-6)),
     isTRUE(all.equal(unname(predict(fit_cars, type = "hat")),
                      unname(hatvalues(g_cars)), tolerance = 1e-6)))
  expect_error_like(predict(fit, newdata = mtcars, type = "dbeta"),
                    "estimation data")
})

test("ROC area equals the Mann-Whitney statistic", {
  p <- predict(fit)
  w <- wilcox.test(p[mtcars$am == 1], p[mtcars$am == 0],
                   exact = FALSE)$statistic
  ok(near(lroc(fit, nograph = TRUE)$area, unname(w) / (13 * 19)))
})

test("classification counts add up", {
  x <- estat_classification(fit)
  ok(sum(x$counts) == 32)
  ok(has(shown(x), "Correctly classified"))
})

test("Hosmer-Lemeshow matches a hand computation", {
  x <- estat_gof(fit, group = 4, table = TRUE)
  t <- x$table
  e <- t$exp_1
  ok(near(x$stats$chi2, sum((t$obs_1 - e)^2 / (e * (1 - e / t$total)))))
  ok(x$stats$df == 2)
})

test("VIF is 1 / (1 - R2) of each term on the others", {
  x <- estat_vif(regress(mtcars, mpg ~ wt + hp + disp))
  r2 <- summary(lm(wt ~ hp + disp, mtcars))$r.squared
  ok(near(x$table$vif[x$table$variable == "wt"], 1 / (1 - r2)))
})

test("information criteria match logLik", {
  x <- estat_ic(fit)
  ok(near(x$table$aic, AIC(g)))
  ok(near(x$table$bic, BIC(g)))
})

test("PH test matches cox.zph and Schoenfeld residuals match survival", {
  lung <- transform(survival::lung, dead = status - 1)
  s <- stset(lung, time, failure = dead)
  x <- stcox(s, age, sex)
  cx <- survival::coxph(survival::Surv(time, dead) ~ age + sex, lung,
                        ties = "breslow")
  z <- survival::cox.zph(cx, transform = "identity", terms = FALSE)
  ph <- estat_phtest(x)$table
  ok(near(ph$rho[1:2], c(cor(z$x, z$y[, 1]), cor(z$x, z$y[, 2]))),
     all(ph$chi2 > 0), ph$df[3] == 2)
  ok(near(unname(predict(x, type = "mgale")),
       unname(residuals(cx, "martingale"))))
  expect_error_like(estat_phtest(fit), "stcox")
})

test("dtable gives mean (SD), n (%) and tests", {
  d <- transform(mtcars, cyl = factor(cyl))
  x <- dtable(dplyr::group_by(d, am), mpg, cyl, test = TRUE)
  row <- x$table[x$table$variable == "mpg" & x$table$column == "Total", ]
  ok(near(row$mean, mean(mtcars$mpg)))
  ok(near(row$sd, sd(mtcars$mpg)))
  ok(near(x$tests$p[x$tests$variable == "cyl"],
       suppressWarnings(chisq.test(table(d$cyl, d$am)))$p.value))
  ok(has(shown(x), "Total"))
  expect_error_like(dtable(dplyr::group_by(d, am, vs), mpg), "one grouping")
})

finish()
