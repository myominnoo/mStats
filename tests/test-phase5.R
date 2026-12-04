library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)
tight <- glm.control(1e-14, 100)

test("regress agrees with lm, by names or by formula", {
  a <- regress(mtcars, mpg, wt, hp)
  b <- regress(mtcars, mpg ~ wt + hp)
  ref <- lm(mpg ~ wt + hp, mtcars)
  ok(near(coef(a), coef(ref)), near(vcov(a), vcov(ref)),
     near(a$table, b$table), nobs(a) == 32,
     near(predict(a), fitted(ref)))
})

test("frequency weights equal repeated rows", {
  d <- transform(mtcars, n = rep(1:2, 16))
  long <- d[rep(seq_len(nrow(d)), d$n), ]
  for (model in list(
    function(data, ...) regress(data, mpg, wt, ...),
    function(data, ...) logit(data, am, wt, ...),
    function(data, ...) poisson_reg(data, carb, wt, ...),
    function(data, ...) logit(data, am, wt, vce = "robust", ...))) {
    a <- model(d, weight = n)
    b <- model(long)
    ok(near(coef(a), coef(b)), near(vcov(a), vcov(b)), nobs(a) == nobs(b))
  }
})

test("regress supports scale-invariant analytic weights", {
  d <- mtcars
  d$aw <- seq(0.3, 2.1, length.out = nrow(d))
  fit <- regress(d, mpg ~ wt + factor(cyl), weight = aw,
                 weight_type = "analytic")
  reference <- lm(mpg ~ wt + factor(cyl), data = d, weights = aw)
  robust <- regress(d, mpg ~ wt + factor(cyl), weight = aw,
                    weight_type = "analytic", vce = "robust")
  x <- model.matrix(mpg ~ wt + factor(cyl), d)
  residual <- residuals(reference)
  w <- d$aw * nrow(d) / sum(d$aw)
  bread <- solve(crossprod(x * sqrt(w)))
  score <- x * as.numeric(residual) * w
  expected_robust <- (nrow(d) / (nrow(d) - ncol(x))) *
    bread %*% crossprod(score) %*% bread
  stopifnot(near(coef(fit), coef(reference)),
            near(vcov(fit), vcov(reference)), nobs(fit) == nrow(d),
            near(coef(robust), coef(reference)),
            near(vcov(robust), expected_robust))
  expect_error_like(regress(d, mpg ~ wt, weight_type = "analytic"),
                    "'weight' is required")
  expect_error_like(regress(transform(d, aw = 0), mpg ~ wt, weight = aw,
                            weight_type = "analytic"),
                    "positive finite analytic weights")
})

test("collinear and constant predictors are omitted", {
  d <- transform(mtcars, double = 2 * wt, one = 1)
  x <- regress(d, mpg, wt, double, one)
  ok(sum(is.na(x$table$estimate)) == 2, has(shown(x), "(omitted)"))
  y <- logit(d, am, wt, double)
  ok(near(unname(coef(y)), unname(coef(glm(am ~ wt, binomial, d,
                                           control = tight)))))
})

test("incomplete rows are dropped and predictions stay aligned", {
  x <- regress(airquality, Ozone, Solar.R, Wind)
  ok(nobs(x) == sum(complete.cases(airquality[c("Ozone", "Solar.R",
                                                  "Wind")])))
  p <- predict(x)
  r <- predict(x, type = "residuals")
  ok(length(p) == nrow(airquality), is.na(p[5]), is.na(r[5]),
     !is.na(p[10]), is.na(r[10]))
})

test("likelihood models report problems instead of failing silently", {
  d <- data.frame(y = c(0, 0, 0, 1, 1, 1), x = 1:6)
  message <- tryCatch({
    logit(d, y, x)
    "none"
  }, warning = conditionMessage, error = conditionMessage)
  ok(grepl("converge|singular|maximis", message))
  expect_error_like(logit(d, x, y, vce = "hc3"), "vce")
  expect_error_like(logit(transform(d, y = 1), y, x), "does not vary")
  expect_error_like(regress(dplyr::group_by(mtcars, am), mpg, wt), "grouped")
  expect_error_like(regress(mtcars, mpg, nothing), "not in the data")
  expect_error_like(poisson_reg(mtcars, mpg, wt, exposure = am), "positive")
  expect_error_like(regress(mtcars, mpg, wt, wrong = TRUE), "unknown")
})

test("transformations, interactions and factors work in formulas", {
  x <- regress(mtcars, log(mpg) ~ factor(cyl) * wt)
  ref <- lm(log(mpg) ~ factor(cyl) * wt, mtcars)
  ok(near(coef(x), coef(ref)),
     near(predict(x, newdata = mtcars[1:3, ]), fitted(ref)[1:3]))
  z <- test_parm(x, "factor(cyl)")
  ok(z$table$df == 2)
})

test("mlogit and ologit predictions are probabilities", {
  m <- mlogit(iris, Species, Sepal.Width)
  p <- predict(m)
  ok(near(rowSums(p), rep(1, 150)), ncol(p) == 3,
     length(predict(m, outcome = "virginica")) == 150)
  o <- ologit(mtcars, gear, mpg)
  ok(near(rowSums(predict(o)), rep(1, 32)))
  expect_error_like(margins(m, dydx = "Sepal.Width"), "outcome")
  x <- margins(m, dydx = "Sepal.Width", outcome = "setosa")
  ok(nrow(x$table) == 1)
})

test("probit, complementary log-log and ordered probit use their links", {
  p <- probit(mtcars, am, wt)
  ref <- glm(am ~ wt, family = binomial(link = "probit"), data = mtcars,
             control = tight)
  ok(max(abs(coef(p) - coef(ref))) < 1e-6,
     max(abs(coef(cloglog(mtcars, am, wt)) -
                 coef(glm(am ~ wt, family = binomial(link = "cloglog"),
                          data = mtcars, control = tight)))) < 1e-6)
  o <- oprobit(mtcars, gear, mpg)
  ok(max(abs(rowSums(predict(o)) - 1)) < 1e-8,
     identical(o$command, "oprobit"))
})

test("binreg reports risk ratios and risk differences", {
  d <- data.frame(y = c(0, 0, 0, 1, 1, 1, 1, 0), x = rep(c(0, 1), each = 4))
  rr <- binreg(d, y, x)
  rd <- binreg(d, y, x, measure = "rd")
  ok(identical(rr$heading, "Risk ratio"),
     identical(rd$heading, "Risk difference"),
     rr$measure == "rr", rd$measure == "rd")
})

test("zero-inflated count models return fitted count and inflation parameters", {
  d <- MASS::quine
  a <- zip(d, Days, Sex)
  b <- zinb(d, Days, Sex, Age)
  ok(inherits(a, "mstats_fit"), inherits(b, "mstats_fit"),
     is.finite(logLik(a)), is.finite(logLik(b)),
     any(a$table$term == "inflate:_cons"),
     any(b$table$term == "inflate:_cons"),
     b$distribution == "nbinomial")
})

test("an inflation equation with covariates matches pscl::zeroinfl", {
  skip <- !requireNamespace("pscl", quietly = TRUE)
  if (!skip) {
    set.seed(1)
    d <- data.frame(x = rnorm(800), z = rnorm(800))
    d$y <- ifelse(runif(800) < plogis(-1 + 1.2 * d$z), 0,
                  rpois(800, exp(0.3 + 0.5 * d$x)))
    a <- zip(d, y, x, inflate = ~ z)
    r <- pscl::zeroinfl(y ~ x | z, data = d)
    ok(near(a$table$estimate, unname(c(coef(r, "count"), coef(r, "zero")))),
       near(a$stats$ll, as.numeric(logLik(r))),
       "inflate:z" %in% a$table$term)
    nb <- zinb(d, y, x, inflate = ~ z)
    rn <- pscl::zeroinfl(y ~ x | z, data = d, dist = "negbin")
    ok(abs(nb$stats$ll - as.numeric(logLik(rn))) < 1e-4)
  }
  expect_error_like(zip(MASS::quine, Days, Sex, inflate = "Age"), "one-sided formula")
  expect_error_like(zip(MASS::quine, Days, Sex, inflate = ~ nope), "not in the data")
})

test("Tobit and interval regression fit censored normal outcomes", {
  set.seed(73)
  d <- data.frame(x = rnorm(100))
  d$y <- pmax(0, 1 + 0.5 * d$x + rnorm(100))
  a <- tobit(d, y, x, ll = 0)
  b <- intreg(transform(d, lo = y, hi = y), lo, hi, x)
  ok(inherits(a, "mstats_fit"), inherits(b, "mstats_fit"),
     is.finite(logLik(a)), is.finite(logLik(b)),
     "/lnsigma" %in% a$table$term,
     abs(coef(b)["x"] - 0.5) < 0.35)
})

test("marginal effects match their formulas", {
  x <- logit(mtcars, am, wt)
  p <- predict(x)
  m <- margins(x, dydx = "wt")
  ok(abs(m$table$estimate - mean(p * (1 - p) * coef(x)["wt"])) < 1e-8)
  y <- regress(mtcars, mpg ~ wt + factor(am))
  e <- margins(y, dydx = c("wt", "am"))
  ok(near(e$table$estimate, unname(coef(y)[2:3])),
     near(e$table$se, unname(sqrt(diag(vcov(y)))[2:3])))
  grid <- margins(y, at = list(wt = c(2, 3)))
  ok(nrow(grid$table) == 2)
})

test("lincom and test_parm agree with each other", {
  x <- regress(mtcars, mpg, wt, hp, qsec)
  a <- lincom(x, wt - hp)
  b <- test_parm(x, "wt = hp")
  ok(near(a$table$statistic^2, b$table$F), near(a$table$p, b$table$p))
  ok(near(lincom(x, "2 * wt + 1")$table$estimate, 2 * coef(x)[["wt"]] + 1))
  expect_error_like(lincom(x, wt * hp), "linear")
  expect_error_like(lincom(x, nothing), "Coefficient names")
})

test("every model prints at narrow widths", {
  d <- transform(mtcars, g = rep(1:8, 4))
  for (x in list(regress(d, mpg, wt), logit(d, am, wt),
                 logistic(d, am, wt), poisson_reg(d, carb, wt, irr = TRUE),
                 nbreg(MASS::quine, Days, Sex), ologit(d, gear, mpg),
                 probit(d, am, wt), cloglog(d, am, wt), oprobit(d, gear, mpg),
                 mlogit(d, gear, mpg), clogit_reg(d, am, wt, group = g),
                 glm_reg(d, mpg, wt), glm_reg(d, am, wt, family = "binomial",
                                              link = "probit"))) {
    fits(x)
    ok(is.data.frame(as.data.frame(x)), is.numeric(logLik(x)))
  }
})

test("headers show only each model's own statistics", {
  s <- stset(transform(mtcars, dead = am), mpg, failure = dead)
  logistic_lines <- shown(logit(mtcars, am, wt))
  ok(has(logistic_lines, "Pseudo R2"), !has(logistic_lines, "R-squared"))
  for (x in list(stcox(s, wt), streg(s, wt))) {
    ok(!any(grepl("^F\\(|Prob > F", shown(x))))
  }
  ok(!has(shown(regress(mtcars, mpg, wt)), "Log likelihood"))
})

finish()
