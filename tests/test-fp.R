library(mStats)
source("harness/helpers.R")

test("fp_generate creates ordinary, log, and repeated-power terms", {
  d <- data.frame(x = c(1, 2, 4, 8))
  x <- fp_generate(d, x, powers = c(-1, 0, .5, 1, 1))
  stopifnot(near(x$x_1, 1 / d$x), near(x$x_2, log(d$x)),
            near(x$x_3, sqrt(d$x)), near(x$x_4, d$x),
            near(x$x_5, d$x * log(d$x)),
            identical(attr(x, "fp_powers")$x, c(-1, 0, .5, 1, 1)))
  fits(x)
})

test("fp_generate scales, centers, and flags nonpositive values", {
  d <- data.frame(x = c(-1, 1, 2, 3))
  x <- fp_generate(d, x, powers = c(-.5, 0, 0), scale = c(2, 2),
                   center = 1.5)
  z <- (d$x + 2) / 2
  stopifnot(near(x$x_1, z^(-.5) - 1.5^(-.5)),
            near(x$x_2, log(z) - log(1.5)),
            near(x$x_3, log(z)^2 - log(1.5)^2))
  zero <- fp_generate(d, x, powers = c(-1, 0), zero = TRUE,
                      catzero = TRUE)
  stopifnot(identical(zero$x_0, c(1L, 0L, 0L, 0L)),
            identical(zero$x_1, c(0, 1, .5, 1 / 3)),
            identical(zero$x_2, c(0, 0, log(2), log(3))))
})

test("fp_generate validates powers, scaling, and output names", {
  d <- data.frame(x = c(-1, 0, 1, 2))
  expect_error_like(fp_generate(d, x, powers = c(-1, 0)), "must be positive")
  expect_error_like(fp_generate(d, x, powers = 1, scale = c(0, 0)),
                    "nonzero b")
  expect_error_like(fp_generate(d, x, powers = 1, center = 0), "positive")
  positive <- data.frame(x = c(1, 2))
  expect_error_like(fp_generate(transform(positive, x_1 = 0), x, powers = 1),
                    "already exists")
})

test("fp_search compares omitted, linear, FP1, and FP2 models", {
  set.seed(13)
  d <- data.frame(x = seq(1, 12, length.out = 90), z = rnorm(90))
  d$y <- 2 + 1.4 * log(d$x) - .3 * d$z + rnorm(90, sd = .15)
  fit <- fp_search(d, y ~ x + z, x)
  tab <- report_table(fit)
  stopifnot(inherits(fit, "mstats_fp_search"), inherits(fit$fit, "mstats_fit"),
            nrow(tab) == 4L,
            identical(tab$model[1:3], c("omitted", "linear", "FP1 0")),
            startsWith(tab$model[4], "FP2 "),
            identical(tab$powers[4], paste(as.character(fit$powers),
                                            collapse = ", ")),
            is.finite(tab$p[2]), is.na(tab$p[4]))
  fits(fit)
})

test("fp_search validates its model and predictor", {
  d <- data.frame(y = 1:8, x = 1:8, z = 8:1)
  expect_error_like(fp_search(d, y ~ x + z, missing), "doesn't exist")
  expect_error_like(fp_search(d, y ~ log(x) + z, x), "untransformed main effect")
  expect_error_like(fp_search(d, y ~ x + I(x^2), x), "cannot transform or interact")
  expect_error_like(fp_search(d, y ~ x + z, x, dimension = 3), "must be 1 or 2")
  expect_error_like(fp_search(d, y ~ x + z, x, powers = c(0, 0)), "unique")
})

test("mfp selects nonlinear signals and drops noise", {
  set.seed(42)
  d <- data.frame(x = seq(1, 10, length.out = 80),
                  z = sample(seq(1, 10, length.out = 80)))
  d$y <- 2 * log(d$x) + rnorm(80, sd = .1)
  fit <- mfp(d, y ~ x + z, c(x, z))
  tab <- report_table(fit)
  stopifnot(inherits(fit, "mstats_mfp"), inherits(fit$fit, "mstats_fit"),
            fit$converged, fit$stats$cycles <= 5L,
            tab$selected[tab$predictor == "x"],
            tab$form[tab$predictor == "x"] == "fractional polynomial",
            tab$powers[tab$predictor == "x"] == "0",
            !tab$selected[tab$predictor == "z"],
            fit$stats$n == 80)
  fits(fit)
})

test("mfp honors forced binary terms and validates selection inputs", {
  d <- data.frame(y = c(1, 1, 2, 2, 1, 2),
                  exposed = c(0, 0, 0, 1, 1, 1))
  forced <- mfp(d, y ~ exposed, exposed, select = 1)
  stopifnot(forced$table$selected, forced$table$form == "linear",
            forced$table$max_dimension == 0L)
  expect_error_like(mfp(d, y ~ exposed, exposed, alpha = 1),
                    "between 0 and 1")
  expect_error_like(mfp(d, y ~ exposed, exposed, cycles = 0),
                    "positive integer")
  expect_error_like(mfp(d, y ~ exposed, y),
                    "untransformed main effect")
  expect_error_like(mfp(d, y ~ exposed + exposed:z, exposed),
                    "cannot transform or interact")
})

test("fractional-polynomial search supports likelihood models", {
  set.seed(22)
  d <- data.frame(x = seq(1, 10, length.out = 200))
  d$y <- rbinom(200, 1, plogis(-2 + 1.4 * log(d$x)))
  fp <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                  method = "logistic")
  reference <- glm(y ~ log(x), data = d, family = binomial())
  stopifnot(fp$method == "logistic", identical(fp$powers, 0),
            near(unname(fp$fit$coefficients), unname(coef(reference))),
            all(is.na(fp$table$residual_sd)))
  model <- mfp(d, y ~ x, x, method = "logistic")
  stopifnot(model$method == "logistic", model$converged,
            model$stats$n == nrow(d),
            near(model$stats$deviance, -2 * as.numeric(logLik(model$fit))))
  expect_error_like(fp_search(d, y ~ x, x, method = "bad"),
                    "'arg' should be one of")
})

test("FP searches and selection support probit models", {
  set.seed(24)
  d <- data.frame(x = seq(1, 9, length.out = 180))
  d$y <- rbinom(180, 1, pnorm(-1.5 + 1.2 * log(d$x)))
  fit <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                   method = "probit")
  reference <- glm(y ~ log(x), data = d,
                   family = binomial(link = "probit"))
  stopifnot(fit$method == "probit", identical(fit$powers, 0),
            isTRUE(all.equal(fit$fit$coefficients, coef(reference),
                             tolerance = 5e-6, check.attributes = FALSE)),
            near(fit$fit$stats$ll, as.numeric(logLik(reference))))
  selected <- mfp(d, y ~ x, x, method = "probit")
  stopifnot(selected$method == "probit", selected$converged,
            selected$stats$n == nrow(d),
            near(selected$stats$deviance,
                 -2 * as.numeric(logLik(selected$fit))))
  fits(fit)
  fits(selected)
})

test("FP searches support complementary log-log models", {
  set.seed(25)
  d <- data.frame(x = seq(1, 9, length.out = 180))
  d$y <- rbinom(180, 1, 1 - exp(-exp(-1.5 + 1.2 * log(d$x))))
  fit <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                   method = "cloglog")
  reference <- glm(y ~ log(x), data = d,
                   family = binomial(link = "cloglog"))
  stopifnot(fit$method == "cloglog", identical(fit$powers, 0),
            isTRUE(all.equal(fit$fit$coefficients, coef(reference),
                             tolerance = 5e-6, check.attributes = FALSE)),
            near(fit$fit$stats$ll, as.numeric(logLik(reference))))
  fits(fit)
})

test("FP commands support generalized gamma and inverse Gaussian models", {
  set.seed(26)
  d <- data.frame(x = seq(1, 8, length.out = 160))
  mu <- exp(-.2 + .35 * log(d$x))
  d$gamma_y <- stats::rgamma(nrow(d), shape = 25, scale = mu / 25)
  gamma_fit <- fp_search(
    d, gamma_y ~ x, x, powers = 0, dimension = 1,
    method = "glm_reg", family = "gamma", link = "log")
  gamma_reference <- stats::glm(
    gamma_y ~ log(x), data = d,
    family = stats::Gamma(link = "log"))
  stopifnot(isTRUE(all.equal(gamma_fit$fit$coefficients,
                             stats::coef(gamma_reference),
                             tolerance = 1e-5, check.attributes = FALSE)),
            gamma_fit$family == "gamma", gamma_fit$link == "log")
  selected <- mfp(d, gamma_y ~ x, x, powers = c(-1, 0, 1), select = 1,
                  method = "glm_reg", family = "gamma", link = "log")
  stopifnot(selected$converged, selected$family == "gamma",
            is.finite(selected$stats$deviance))

  d$ig_y <- stats::rgamma(nrow(d), shape = 40, scale = mu / 40)^2 / mu
  inverse_gaussian_fit <- fp_search(
    d, ig_y ~ x, x, powers = 0, dimension = 1,
    method = "glm_reg", family = "igaussian", link = "1/mu^2")
  inverse_gaussian_reference <- stats::glm(
    ig_y ~ log(x), data = d,
    family = stats::inverse.gaussian(link = "1/mu^2"))
  stopifnot(isTRUE(all.equal(inverse_gaussian_fit$fit$coefficients,
                             stats::coef(inverse_gaussian_reference),
                             tolerance = 1e-4, check.attributes = FALSE)),
            inverse_gaussian_fit$family == "igaussian")
  expect_error_like(fp_search(d, gamma_y ~ x, x, method = "glm_reg"),
                    "non-Gaussian glm_reg family")
})

test("FP commands support automatic scaling and frequency weights", {
  d <- data.frame(x = c(1, 2, 3, 4, 5), y = c(1, 2, 4, 3, 6),
                  w = c(1, 2, 1, 3, 1))
  weighted <- fp_search(d, y ~ x, x, powers = c(0, 1), dimension = 1,
                        weight = w)
  expanded <- d[rep(seq_len(nrow(d)), d$w), ]
  reference <- fp_search(expanded, y ~ x, x, powers = c(0, 1), dimension = 1)
  stopifnot(identical(weighted$weight, "w"),
            near(weighted$fit$coefficients, reference$fit$coefficients),
            near(weighted$fit$stats$rss, reference$fit$stats$rss))
  negative <- data.frame(x = seq(-4, 4, length.out = 60))
  negative$y <- log(negative$x + 5) + sin(seq_len(nrow(negative))) * .01
  auto <- fp_search(negative, y ~ x, x, powers = 0, dimension = 1,
                    scale = "auto")
  multiple <- mfp(negative, y ~ x, x, powers = 0, scale = "auto")
  stopifnot(near(auto$scale, c(-min(negative$x) + min(diff(negative$x)), 1)),
            near(multiple$scales$x, auto$scale), multiple$converged)
  expect_error_like(fp_search(transform(d, w = c(1, 1.5, 1, 1, 1)),
                              y ~ x, x, weight = w, powers = 0,
                              dimension = 1), "whole numbers")
})

test("FP regress searches and centers with analytic weights", {
  d <- data.frame(x = seq(1, 9, length.out = 72),
                  w = seq(.25, 2.5, length.out = 72))
  d$y <- 1 + 0.6 * log(d$x) + sin(seq_len(nrow(d))) * .04
  search <- fp_search(d, y ~ x, x, powers = c(0, 1), dimension = 1,
                      weight = w, weight_type = "analytic")
  generated <- fp_generate(d, x, powers = search$powers, prefix = "reference")
  search_formula <- stats::reformulate(
    paste0("reference_", seq_along(search$powers)), response = "y")
  search_reference <- regress(generated, search_formula, weight = w,
                              weight_type = "analytic")
  selected <- mfp(d, y ~ x, x, powers = c(0, 1), scale = NULL,
                  select = 1, weight = w, weight_type = "analytic")
  selected_powers <- selected$powers$x
  if (is.null(selected_powers)) {
    selected_reference <- regress(d, y ~ x, weight = w,
                                  weight_type = "analytic")
  } else {
    centered <- fp_generate(d, x, powers = selected_powers, center = TRUE,
                            center_weights = d$w, prefix = "reference")
    selected_formula <- stats::reformulate(
      paste0("reference_", seq_along(selected_powers)), response = "y")
    selected_reference <- regress(centered, selected_formula, weight = w,
                                  weight_type = "analytic")
  }
  stopifnot(identical(search$weight_type, "analytic"),
            near(search$fit$coefficients, search_reference$coefficients),
            identical(selected$weight_type, "analytic"),
            near(selected$fit$coefficients,
                 selected_reference$coefficients))
  expect_error_like(fp_search(d, y ~ x, x, method = "logistic",
                              weight = w, weight_type = "analytic"),
                    "only with method = 'regress'")
  expect_error_like(mfp(d, y ~ x, x, weight_type = "analytic"),
                    "'weight' is required")
})

test("FP searches handle zero and catzero values", {
  d <- data.frame(x = rep(c(-2, -1, 0, 1, 2, 3), 8))
  d$y <- 1 + 0.8 * log(pmax(d$x, 1)) + 1.5 * (d$x <= 0) +
    rep(c(-.1, .1), 24)
  zero_fit <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                        scale = NULL, zero = TRUE)
  d$term <- ifelse(d$x > 0, log(d$x), 0)
  zero_reference <- regress(d, y ~ term)
  stopifnot(near(zero_fit$fit$coefficients, zero_reference$coefficients),
            isTRUE(zero_fit$zero), !zero_fit$catzero)
  cat_fit <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                       scale = NULL, catzero = TRUE)
  d$nonpositive <- as.integer(d$x <= 0)
  cat_reference <- regress(d, y ~ term + nonpositive)
  stopifnot(near(cat_fit$fit$coefficients, cat_reference$coefficients),
            isTRUE(cat_fit$zero), isTRUE(cat_fit$catzero))
  multi <- mfp(d, y ~ x, x, powers = 0, scale = NULL, select = 1,
               zero = TRUE)
  multi_cat <- mfp(d, y ~ x, x, powers = 0, scale = NULL, select = 1,
                   catzero = TRUE)
  stopifnot(isTRUE(multi$zero), !multi$catzero,
            isTRUE(multi_cat$zero), isTRUE(multi_cat$catzero),
            any(grepl("mstats_mfp1", names(multi_cat$fit$coefficients))))
})

finish()
