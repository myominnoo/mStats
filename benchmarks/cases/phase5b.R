# Post-estimation: [R] test, lincom, margins and predict; and agreement of the
# iterative estimators with other R packages.

block("test-1", "test_parm", "[R] test, examples 1-5", {
  d <- stata_data("census3")
  fit <- regress(d, brate ~ medage + I(medage^2) + factor(region))
  stata("model", c("100.63", "0.9196", "0.9104", "8.782"),
        model_stats(fit, c("f", "r2", "r2_adjusted", "root_mse")))
  run <- function(...) {
    t <- test_parm(fit, ...)$table
    c(t$F, t$p)
  }
  stata("one coefficient", c("3.47", "0.0691"), run("factor(region)3"))
  stata("value", c("1.99", "0.1654"), run("`factor(region)2` = 21"))
  stata("equality", c("2.84", "0.0989"),
        run("`factor(region)2` = `factor(region)4`"))
  stata("algebra", c("5.06", "0.0295"), run(paste(
    "2*(`factor(region)2` - 3*(`factor(region)3` - `factor(region)4`)) =",
    "`factor(region)3` + `factor(region)2` +",
    "6*(`factor(region)4` - `factor(region)3`)")))
  stata("joint", c("8.85", "0.0001"), run("factor(region)"))
})

block("lincom-1", "lincom", "[R] lincom, examples 1-3", {
  d <- stata_data("regress")
  fit <- regress(d, y, x1, x2, x3)
  columns <- c("estimate", "se", "lower", "upper")
  stata("difference", c(".7645682", ".9950282", "-1.20218", "2.731316"),
        unlist(lincom(fit, x2 - x1)$table[columns]))
  stata("scaled", c("1.301825", "3.396624", "-5.411858", "8.015507"),
        unlist(lincom(fit, 3 * x1 + 500 * x3)$table[columns]))
  d <- stata_data("lbw3")
  fit <- logit(d, low ~ age + lwd + factor(race) + smoke + ptd + ht + ui)
  stata("odds ratio", c("6.557805", "4.744692", "1.588176", "27.07811"),
        unlist(lincom(fit, `factor(race)2` + smoke,
                      eform = TRUE)$table[columns]))
  stata("odds ratio 2", c(".7662425", ".4430176", ".2467334", "2.379603"),
        unlist(lincom(fit, smoke - `factor(race)2`,
                      eform = TRUE)$table[columns]))
})

block("margins-1", "margins", "[R] margins, examples 1-8", {
  d <- stata_data("margex")
  columns <- c("estimate", "se", "lower", "upper")
  rows <- function(x) as.vector(t(as.matrix(x$table[columns])))
  fit <- regress(d, y ~ factor(sex) + factor(group))
  stata("linear", c("60.56034", ".5781782", "59.42668", "61.69401",
                    "78.88236", ".5772578", "77.7505", "80.01422"),
        rows(margins(fit, sex)))
  fit <- logistic(d, outcome ~ factor(sex) + factor(group))
  stata("logistic", c(".1286796", ".0111424", ".106841", ".1505182",
                      ".1905087", ".0089719", ".1729241", ".2080933",
                      ".2826207", ".0146234", ".2539593", ".311282",
                      ".1074814", ".0094901", ".0888812", ".1260817",
                      ".0291065", ".0073417", ".0147169", ".043496"),
        rows(margins(fit, sex, group)))
  stata("at means", c(".0966105", ".0089561", ".0790569", ".1141641",
                      ".1508362", ".0118064", ".127696", ".1739764"),
        rows(margins(fit, sex, atmeans = TRUE)))
  fit <- logistic(d, outcome ~ factor(sex) * factor(group) + age)
  stata("interaction", c(".1600644", ".0125653", ".1354368", ".184692",
                         ".1966902", ".0100043", ".1770821", ".2162983"),
        rows(margins(fit, sex)))
  stata("at age", c(".1133603", ".0070731", ".0994972", ".1272234"),
        rows(margins(fit, at = list(age = 40))))
})

block("predict-1", "predict", "[R] predict, examples 1-3", {
  d <- stata_data("auto")
  d$lnweight <- single(log(d$weight))
  fit <- regress(d, mpg, weight, lnweight, foreign)
  stata("model", c("52.36", "0.6918", "3.2802"),
        model_stats(fit, c("f", "r2", "root_mse")))
  new <- stata_data("newautos")
  new$lnweight <- single(log(new$weight))
  stata("out of sample", c("23.25097", "17.85295"),
        single(predict(fit, newdata = new)))
  r <- predict(fit, type = "residuals")
  stata("residuals", c("3.212091", "-5.453078", "13.83719"),
        c(stats::sd(r), min(r), max(r)))
})

block("predict-2", "predict", "base R diagnostics for lm", {
  fit <- regress(mtcars, mpg, wt, hp)
  reference <- stats::lm(mpg ~ wt + hp, mtcars)
  against("leverage", stats::hatvalues(reference),
          predict(fit, type = "leverage"))
  against("standardised", stats::rstandard(reference),
          predict(fit, type = "rstandard"))
  against("studentised", stats::rstudent(reference),
          predict(fit, type = "rstudent"))
  against("Cook's distance", stats::cooks.distance(reference),
          predict(fit, type = "cooksd"))
  against("standard error", stats::predict(reference, se.fit = TRUE)$se.fit,
          predict(fit, type = "stdp"))
})

block("robust-1", "regress", "sandwich package (HC1 and clusters)", {
  reference <- stats::lm(mpg ~ wt + hp, mtcars)
  fit <- regress(mtcars, mpg, wt, hp, vce = "robust")
  against("HC1", sandwich::vcovHC(reference, "HC1"), fit$vcov)
  fit <- regress(mtcars, mpg, wt, hp, cluster = carb)
  against("clustered", sandwich::vcovCL(reference, ~carb, type = "HC1"),
          fit$vcov)
  g <- stats::glm(am ~ wt, binomial, mtcars,
                  control = list(epsilon = 1e-14, maxit = 100))
  fit <- logit(mtcars, am, wt, vce = "robust")
  against("logit robust", sandwich::sandwich(g) * 32 / 31, fit$vcov)
})

block("mlogit-2", "mlogit", "nnet::multinom", {
  d <- stata_data("sysdsn1")
  fit <- mlogit(d, insure, nonwhite, base = 2)
  d$outcome <- stats::relevel(factor(as.numeric(d$insure)), ref = "2")
  reference <- nnet::multinom(outcome ~ as.numeric(nonwhite), d,
                              trace = FALSE, reltol = 1e-16, maxit = 1000)
  against("coefficients", as.vector(t(stats::coef(reference))),
          fit$coefficients, 1e-5)
  against("log likelihood", stats::logLik(reference), fit$stats$ll)
})

block("nbreg-2", "nbreg", "MASS::glm.nb", {
  fit <- nbreg(MASS::quine, Days ~ Sex + Age)
  reference <- MASS::glm.nb(Days ~ Sex + Age, MASS::quine,
                            control = stats::glm.control(1e-14, 200))
  against("coefficients", stats::coef(reference),
          fit$coefficients[seq_len(5)], 1e-5)
  against("log likelihood", stats::logLik(reference), fit$stats$ll)
  against("1 / alpha", reference$theta, 1 / fit$stats$alpha, 1e-5)
})

block("ologit-2", "ologit", "MASS::polr", {
  fit <- ologit(MASS::housing, Sat ~ Infl + Type, weight = Freq)
  reference <- MASS::polr(Sat ~ Infl + Type, MASS::housing, weights = Freq,
                          control = list(reltol = 1e-14, maxit = 1000))
  against("coefficients", c(stats::coef(reference), reference$zeta),
          fit$coefficients, 1e-4)
  against("log likelihood", stats::logLik(reference), fit$stats$ll)
})

block("glm-2", "glm_reg", "stats::glm", {
  tight <- stats::glm.control(1e-14, 100)
  d <- data.frame(u = c(5, 10, 15, 20, 30, 40, 60, 80, 100),
                  lot = c(118, 58, 42, 35, 27, 25, 21, 19, 18))
  fit <- glm_reg(d, lot ~ log(u), family = "gamma")
  reference <- stats::glm(lot ~ log(u), Gamma, d, control = tight)
  against("gamma coefficients", stats::coef(reference), fit$coefficients)
  against("gamma deviance", reference$deviance, fit$stats$deviance)
  fit <- glm_reg(MASS::quine, Days ~ Sex + Age, family = "poisson")
  reference <- stats::glm(Days ~ Sex + Age, poisson, MASS::quine,
                          control = tight)
  against("poisson coefficients", stats::coef(reference), fit$coefficients)
  against("poisson standard errors", sqrt(diag(stats::vcov(reference))),
          sqrt(diag(fit$vcov)))
})

block("clogit-2", "clogit_reg", "Epi::clogistic", {
  d <- stata_data("clogitid")
  fit <- clogit_reg(d, y, x1, x2, group = id)
  reference <- Epi::clogistic(y ~ x1 + x2, strata = id, data = d)
  against("coefficients", stats::coef(reference), fit$coefficients, 1e-5)
})

block("margins-2", "margins", "marginaleffects::avg_slopes", {
  fit <- logit(mtcars, am, wt, hp)
  g <- stats::glm(am ~ wt + hp, stats::binomial, mtcars,
                  control = stats::glm.control(1e-14, 100))
  r <- as.data.frame(marginaleffects::avg_slopes(g))
  r <- r[match(c("wt", "hp"), r$term), ]
  x <- margins(fit, dydx = c("wt", "hp"))
  against("average marginal effects", r$estimate, x$table$estimate, 1e-5)
  against("delta-method standard errors", r$std.error, x$table$se, 1e-5)
})
