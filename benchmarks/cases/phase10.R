# Brier score decomposition, against the example in Stata's [R] brier manual.

block("brier-1", "brier", "[R] brier, example 1", {
  d <- stata_data("bball")
  x <- brier(d, win, `for`, group = 5)$table
  stata("mean outcome", ".6500", x$mean_outcome)
  stata("mean forecast", ".4785", x$mean_forecast)
  stata("correlation", ".5907", x$correlation)
  stata("ROC area", ".8791", x$roc_area)
  stata("ROC p-value", ".0030", x$roc_p)
  stata("Brier score", ".1828", x$brier)
  stata("Spiegelhalter z", "-.6339", x$spiegelhalter_z)
  stata("Spiegelhalter p-value", ".7369", x$spiegelhalter_p)
  stata("Sanders-modified Brier", ".1861", x$brier_s)
  stata("Sanders resolution", ".1400", x$sanders)
  stata("Outcome index variance", ".2275", x$oiv)
  stata("Murphy resolution", ".0875", x$murphy)
  stata("Reliability in the small", ".0461", x$relinsm)
  stata("Forecast variance", ".0438", x$var_f)
  stata("Excess forecast variance", ".0285", x$var_fex)
  stata("Minimum forecast variance", ".0153", x$var_fmin)
  stata("Reliability in the large", ".0294", x$relinla)
  stata("Twice forecast-outcome covariance", ".1179", x$cov_2f)
})

block("makespline-linear-1", "makespline", "[R] makespline, example 4", {
  d <- stata_data("auto")
  x <- makespline(d, mpg, nknots = 3)
  knots <- attr(x, "spline_knots")$mpg
  stata("quartile knot locations", c("18", "20", "25"), knots)
  against("first linear hinge", pmax(d$mpg - 18, 0), x$mpg_1_1)
  against("second linear hinge", pmax(d$mpg - 20, 0), x$mpg_1_2)
  against("third linear hinge", pmax(d$mpg - 25, 0), x$mpg_1_3)
})

block("makespline-local-1", "makespline",
      "[R] makespline, local option formulas", {
  d <- data.frame(x = 1:6)
  x <- makespline(d, x, knots = c(3, 4), local = TRUE, distinct = 2)
  scaled <- (d$x - 1) / 5
  expected <- cbind(pmin(scaled, .4),
                    pmax(pmin(scaled, .6) - .4, 0),
                    pmax(scaled - .6, 0))
  against("local interval basis", expected,
          as.matrix(x[paste0("x_1_", 1:3)]))
})

block("makespline-harrell-1", "makespline",
      "[R] makespline, Harrell knot percentiles", {
  d <- data.frame(x = seq(1, 101, length.out = 101))
  spline <- makespline(d, x, type = "rcs", nknots = 3, harrell = TRUE)
  against("Harrell 3-knot placement",
          unname(stats::quantile(d$x, c(.10, .50, .90), type = 2)),
          attr(spline, "spline_knots")$x)
})

block("makespline-names-1", "makespline",
      "[R] makespline, basis naming and replacement", {
  d <- data.frame(x = 1:5, first = rep(-1, 5), second = rep(-1, 5))
  x <- makespline(d, x, knots = c(2, 4), basis = c("first", "second"),
                  replace = TRUE, distinct = 2)
  against("explicit first basis name", c(0, 0, 1, 2, 3), x$first)
  against("explicit second basis name", c(0, 0, 0, 0, 1), x$second)
  same_as("replaced original names", c("x", "first", "second"), names(x),
          kind = "package")
})

block("makespline-rescale-1", "makespline",
      "[R] makespline, rescaled piecewise basis", {
  d <- stata_data("auto")
  x <- makespline(d, mpg, nknots = 3, type = "piecewise", order = 2,
                  rescaled = "mpg_scaled")
  scaled <- (d$mpg - min(d$mpg)) / diff(range(d$mpg))
  knots <- (c(18, 20, 25) - min(d$mpg)) / diff(range(d$mpg))
  against("rescaled linear term", scaled, x$mpg_1)
  against("rescaled quadratic term", scaled^2, x$mpg_2)
  against("rescaled first quadratic hinge", pmax(scaled - knots[1], 0)^2,
          x$mpg_4)
  against("stored rescaled input", scaled, x$mpg_scaled1)
})

block("makespline-uniform-knots", "makespline",
      "[R] makespline, uniformly spaced knots", {
  d <- data.frame(x = c(0, 1, 2, 3, 4, 10))
  fit <- makespline(d, x, nknots = 2, type = "piecewise", uniform = TRUE,
                    distinct = 2)
  against("uniform knots across observed range", c(10 / 3, 20 / 3),
          attr(fit, "spline_knots")$x)
})

block("makespline-distinct", "makespline",
      "[R] makespline distinct() threshold", {
  d <- data.frame(x = rep(1:9, each = 2))
  default_error <- tryCatch(makespline(d, x), error = conditionMessage)
  same_as("default minimum distinct values",
          "'x' must have at least 10 distinct observed values; reduce 'distinct' to allow this variable",
          default_error, kind = "package")
  reduced <- makespline(d, x, distinct = 9, nknots = 2)
  same_as("lower threshold accepts variable", 9L,
          length(unique(reduced$x)), kind = "package")
})

block("makespline-bspline-boundary", "makespline",
      "[R] makespline bsepsilon() and base R splines::bs()", {
  d <- stata_data("auto")
  fit <- makespline(d, weight, knots = stats::median(d$weight),
                    type = "bspline", basis = "boundary")
  x <- (d$weight - min(d$weight)) / diff(range(d$weight))
  knot <- stats::quantile(x, probs = .5, type = 2, names = FALSE)
  reference <- suppressWarnings(splines::bs(
    x, knots = knot, degree = 3, Boundary.knots = c(.01, .99),
    intercept = TRUE))
  against("default adjusted B-spline boundaries", reference,
          as.matrix(fit[paste0("boundary_", 1:5)]))
  exact <- makespline(d, weight, knots = stats::median(d$weight),
                      type = "bspline", basis = "exact",
                      bsepsilon = 0)
  reference_exact <- splines::bs(
    x, knots = knot, degree = 3, Boundary.knots = c(0, 1), intercept = TRUE)
  against("zero-adjustment B-spline boundaries", reference_exact,
          as.matrix(exact[paste0("exact_", 1:5)]))
})

block("makespline-per-variable-knots", "makespline",
      "[R] makespline per-variable explicit knots and splines::bs()", {
  d <- stata_data("auto")
  knots <- list(weight = c(2500, 4000), length = c(160, 210))
  fit <- makespline(d, weight, length, knots = knots,
                    type = "bspline", basis = "pervar")
  reference <- lapply(c("weight", "length"), function(name) {
    x <- d[[name]]
    scaled <- (x - min(x)) / diff(range(x))
    scaled_knots <- (knots[[name]] - min(x)) / diff(range(x))
    suppressWarnings(splines::bs(
      scaled, knots = scaled_knots, degree = 3,
      Boundary.knots = c(.01, .99), intercept = TRUE))
  })
  against("per-variable B-spline knots for weight", reference[[1]],
          as.matrix(fit[paste0("pervar_weight_", 1:6)]))
  against("per-variable B-spline knots for length", reference[[2]],
          as.matrix(fit[paste0("pervar_length_", 1:6)]))
})

block("fp-generate-1", "fp_generate", "[R] fp, example 1", {
  d <- stata_data("auto")
  d$weight <- d$weight / 1000
  x <- fp_generate(d, weight, powers = -.5, prefix = "wgt_nsqrt")
  fit <- stats::lm(mpg ~ wgt_nsqrt_1 + foreign, data = x)
  stata("fractional-power coefficient", "66.89665",
        stats::coef(fit)["wgt_nsqrt_1"])
  stata("foreign coefficient", "-2.095622", stats::coef(fit)["foreign"])
  stata("intercept", "-17.58651", stats::coef(fit)["(Intercept)"])
})

block("fp-search-1", "fp_search", "[R] fp, example 1", {
  d <- stata_data("auto")
  d$weight <- d$weight / 1000
  x <- fp_search(d, mpg ~ weight + foreign, weight)
  row <- x$table
  stata("selected FP2 powers", c("-2", "-2"), x$powers)
  stata("omitted-model deviance", "456.347", row$deviance[1])
  stata("linear-model deviance", "388.366", row$deviance[2])
  stata("best FP1 deviance", "381.806", row$deviance[3])
  stata("best FP2 deviance", "381.131", row$deviance[4])
  stata("linear comparison p-value", ".082", row$p[2])
  stata("FP1 comparison p-value", ".733", row$p[3])
})

block("mfp-gaussian-1", "mfp", "[R] mfp, closed-test procedure; base R reference", {
  set.seed(42)
  d <- data.frame(x = seq(1, 10, length.out = 80),
                  z = sample(seq(1, 10, length.out = 80)))
  d$y <- 2 * log(d$x) + rnorm(80, sd = .1)
  x <- mfp(d, y ~ x + z, c(x, z))
  reference <- stats::lm(y ~ log(x), data = d)
  against("selected log-term fitted values", stats::fitted(reference),
          stats::predict(x$fit, type = "xb"))
  against("selected model residual sum of squares",
          sum(stats::residuals(reference)^2), x$fit$stats$rss)
  same_as("selected predictor status", c("x:in", "z:out"),
          paste(x$table$predictor,
                ifelse(x$table$selected, "in", "out"), sep = ":"),
          kind = "package")
  same_as("selected FP1 power", "0", x$table$powers[x$table$selected],
          kind = "package")
})

block("fp-search-logistic-1", "fp_search", "base R binomial glm reference", {
  set.seed(22)
  d <- data.frame(x = seq(1, 10, length.out = 200))
  d$y <- stats::rbinom(200, 1, stats::plogis(-2 + 1.4 * log(d$x)))
  x <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                 method = "logistic")
  reference <- stats::glm(y ~ log(x), data = d, family = stats::binomial())
  against("fractional logit coefficients", stats::coef(reference),
          stats::coef(x$fit))
  against("fractional logit likelihood", as.numeric(stats::logLik(reference)),
          x$fit$stats$ll)
})

block("fp-search-probit-1", "fp_search and mfp",
      "base R probit glm reference", {
  set.seed(24)
  d <- data.frame(x = seq(1, 9, length.out = 180))
  d$y <- stats::rbinom(180, 1, stats::pnorm(-1.5 + 1.2 * log(d$x)))
  x <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                 method = "probit")
  reference <- stats::glm(y ~ log(x), data = d,
                          family = stats::binomial(link = "probit"))
  against("probit FP coefficients", stats::coef(reference),
          stats::coef(x$fit), tolerance = 5e-6)
  against("probit FP likelihood", as.numeric(stats::logLik(reference)),
          x$fit$stats$ll)
})

block("fp-search-cloglog-1", "fp_search",
      "base R complementary log-log glm reference", {
  set.seed(25)
  d <- data.frame(x = seq(1, 9, length.out = 180))
  d$y <- stats::rbinom(180, 1,
                       1 - exp(-exp(-1.5 + 1.2 * log(d$x))))
  x <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                 method = "cloglog")
  reference <- stats::glm(y ~ log(x), data = d,
                          family = stats::binomial(link = "cloglog"))
  against("cloglog FP coefficients", stats::coef(reference),
          stats::coef(x$fit), tolerance = 5e-6)
  against("cloglog FP likelihood", as.numeric(stats::logLik(reference)),
          x$fit$stats$ll)
})

block("fp-search-glm-gamma-1", "fp_search and mfp",
      "base R Gamma GLM reference", {
  set.seed(26)
  d <- data.frame(x = seq(1, 8, length.out = 160))
  mu <- exp(-.2 + .35 * log(d$x))
  d$y <- stats::rgamma(nrow(d), shape = 25, scale = mu / 25)
  fit <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                   method = "glm_reg", family = "gamma", link = "log")
  reference <- stats::glm(y ~ log(x), data = d,
                          family = stats::Gamma(link = "log"))
  against("Gamma FP coefficients", stats::coef(reference),
          stats::coef(fit$fit), tolerance = 1e-5)
  against("Gamma FP fitted means", stats::fitted(reference),
          predict(fit$fit, type = "mu"), tolerance = 1e-5)

  d$ig_y <- stats::rgamma(nrow(d), shape = 40, scale = mu / 40)^2 / mu
  fit_ig <- fp_search(d, ig_y ~ x, x, powers = 0, dimension = 1,
                      method = "glm_reg", family = "igaussian",
                      link = "1/mu^2")
  reference_ig <- stats::glm(
    ig_y ~ log(x), data = d,
    family = stats::inverse.gaussian(link = "1/mu^2"))
  against("inverse Gaussian FP coefficients", stats::coef(reference_ig),
          stats::coef(fit_ig$fit), tolerance = 1e-4)
})

block("fp-frequency-1", "fp_search and mfp", "base R frequency expansion reference", {
  d <- data.frame(x = c(1, 2, 3, 4, 5), y = c(1, 2, 4, 3, 6),
                  w = c(1, 2, 1, 3, 1))
  expanded <- d[rep(seq_len(nrow(d)), d$w), ]
  weighted <- fp_search(d, y ~ x, x, powers = c(0, 1), dimension = 1,
                        weight = w)
  unweighted <- fp_search(expanded, y ~ x, x, powers = c(0, 1), dimension = 1)
  against("weighted FP coefficients", stats::coef(unweighted$fit),
          stats::coef(weighted$fit))
  against("weighted FP residual sum of squares", unweighted$fit$stats$rss,
          weighted$fit$stats$rss)
  selected <- mfp(d, y ~ x, x, powers = c(0, 1), select = 1, weight = w)
  expanded_fit <- mfp(expanded, y ~ x, x, powers = c(0, 1), select = 1)
  against("weighted MFP coefficients", stats::coef(expanded_fit$fit),
          stats::coef(selected$fit))
  against("weighted MFP deviance", expanded_fit$stats$deviance,
          selected$stats$deviance)
})

block("fp-zero-catzero-1", "fp_search zero/catzero",
      "base R regression using explicit transformed terms", {
  d <- data.frame(x = rep(c(-2, -1, 0, 1, 2, 3), 8))
  d$y <- 1 + 0.8 * log(pmax(d$x, 1)) + 1.5 * (d$x <= 0) +
    rep(c(-.1, .1), 24)
  zero <- fp_search(d, y ~ x, x, powers = 0, dimension = 1, scale = NULL,
                    zero = TRUE)
  d$term <- ifelse(d$x > 0, log(d$x), 0)
  zero_reference <- stats::lm(y ~ term, data = d)
  against("zero transformed coefficients", stats::coef(zero_reference),
          stats::coef(zero$fit))
  catzero <- fp_search(d, y ~ x, x, powers = 0, dimension = 1,
                       scale = NULL, catzero = TRUE)
  d$nonpositive <- as.integer(d$x <= 0)
  catzero_reference <- stats::lm(y ~ term + nonpositive, data = d)
  against("catzero transformed coefficients", stats::coef(catzero_reference),
          stats::coef(catzero$fit))
})

block("pwmean-1", "pwmean", "[R] pwmean, example 1", {
  d <- stata_data("yield")
  x <- pwmean(d, yield, fertilizer)
  means <- x$means
  stata("group means", c("41.36243", "44.98515", "41.85306",
                         "46.28523", "40.1241"), means$mean)
  contrast <- x$table
  stata("first contrast", "3.62272", contrast$estimate[1])
  stata("common standard error", "1.589997", contrast$se[1])
  stata("first unadjusted p-value", ".024", contrast$p[1])
  tukey <- pwmean(d, yield, fertilizer, mcompare = "tukey")$table
  stata("Tukey adjusted p-value", ".156", tukey$p[1])
  stata("Tukey lower confidence limit", "-.7552913", tukey$lower[1])
  stata("Tukey upper confidence limit", "8.000731", tukey$upper[1])
})

block("pwmean-dunnett-1", "pwmean", "[R] pwmean, Dunnett example", {
  d <- stata_data("yield")
  x <- pwmean(d, yield, fertilizer, mcompare = "dunnett")$table
  stata("Dunnett first adjusted p-value", ".079", x$p[1])
  stata("Dunnett first lower confidence limit", "-.2918331", x$lower[1])
  stata("Dunnett first upper confidence limit", "7.537273", x$upper[1])
  stata("Dunnett treatment count", "4", nrow(x))
})

block("pwmean-views-1", "pwmean", "[R] pwmean, views and sorting", {
  d <- stata_data("yield")
  means <- pwmean(d, yield, fertilizer, display = "cimeans")$means
  stata("first mean in cimeans view", "41.36243", means$mean[1])
  effects <- pwmean(d, yield, fertilizer, display = "effects", sort = TRUE)$table
  stata("smallest sorted effect", "-6.161132", effects$estimate[1])
  grouped <- pwmean(d, yield, fertilizer, display = "groups", sort = TRUE)$means
  same_as("compact group letters", c("A", "A", "AB", "BC", "C"),
          grouped$groups)
})

block("pwcompare-1", "pwcompare", "[R] pwcompare, one-way regression", {
  d <- stata_data("yield")
  fit <- regress(d, yield ~ factor(fertilizer))
  x <- pwcompare(fit, fertilizer)
  stata("first model-margin contrast", "3.62272", x$table$estimate[1])
  stata("first contrast standard error", "1.589997", x$table$se[1])
  stata("first contrast lower limit", ".4869212", x$table$lower[1])
  stata("first contrast upper limit", "6.758518", x$table$upper[1])
  stata("first margin", "41.36243", x$means$estimate[1])
})

block("stintreg-1", "stintreg", "[ST] stintreg, cosmesis", {
  d <- stata_data("cosmesis")
  fit <- stintreg(d, ltime, rtime, factor(treat))
  term <- match("factor(treat)1", fit$table$term)
  stata("observations", "94", fit$stats$n)
  stata("left/right/interval censoring", c("5", "38", "51"),
        unlist(fit$stats[c("left_censored", "right_censored",
                           "interval_censored")]))
  stata("log likelihood and LR chi2", c("-143.19228", "10.93"),
        c(fit$stats$ll, fit$stats$chi2))
  stata("treatment hazard ratio, SE, and CI",
        c("2.498526", ".7069467", "1.434961", "4.350383"),
        c(fit$table$estimate[term], fit$table$se[term],
          fit$table$lower[term], fit$table$upper[term]))
  stata("ancillary and shape", c(".4785787", ".1198973", ".6196635"),
        c(fit$table$estimate[fit$table$term == "/ln_p"],
          fit$table$se[fit$table$term == "/ln_p"],
          fit$table$estimate[fit$table$term == "1/p"]))
})

block("stintcox-1", "stintcox", "[ST] stintcox, idu", {
  d <- stata_data("idu")
  fit <- stintcox(d, ltime, rtime, age_mean, factor(male), factor(needle),
                  factor(inject), factor(jail), bs_samples = 0L)
  terms <- c("age_mean", "factor(male)1", "factor(needle)1",
             "factor(inject)1", "factor(jail)1")
  actual <- fit$table$estimate[match(terms, fit$table$term)]
  stata("observations and censoring", c("1124", "41", "991", "92"),
        c(fit$stats$n, fit$stats$left_censored,
          fit$stats$right_censored, fit$stats$interval_censored))
  stata("hazard ratios", c(".9684341", ".6846949", "1.275912",
                           "1.250154", "1.567244"),
        fit$table$estimate[match(terms, fit$table$term)])
  stata("log likelihood", "-597.56443", fit$stats$ll)
})

block("analytic-weight-fp", "fp_search",
      "[R] weighted regress and fractional-polynomial selection", {
  d <- stata_data("auto")
  d$aw <- seq(.25, 2.5, length.out = nrow(d))
  fit <- regress(d, mpg ~ weight + foreign, weight = aw,
                 weight_type = "analytic")
  reference <- stats::lm(mpg ~ weight + foreign, data = d, weights = aw)
  against("analytic-weight regression coefficients",
          stats::coef(reference), stats::coef(fit))
  against("analytic-weight regression covariance",
          stats::vcov(reference), stats::vcov(fit))

  fp <- fp_search(d, mpg ~ weight + foreign, weight, powers = c(0, 1),
                  dimension = 1, weight = aw, weight_type = "analytic")
  fp_data <- fp_generate(d, weight, powers = fp$powers, prefix = "fpcheck")
  fp_terms <- paste0("fpcheck_", seq_along(fp$powers))
  fp_formula <- stats::as.formula(paste("mpg ~",
                                        paste(c("foreign", fp_terms),
                                              collapse = " + ")))
  fp_reference <- stats::lm(fp_formula, data = fp_data, weights = aw)
  against("analytic-weight FP coefficients", stats::coef(fp_reference),
          stats::coef(fp$fit))

  mfp <- mfp(d, mpg ~ weight + foreign, weight, powers = c(0, 1),
             scale = NULL, select = 1, weight = aw,
             weight_type = "analytic")
  selected_powers <- mfp$powers$weight
  if (is.null(selected_powers)) {
    mfp_reference <- stats::lm(mpg ~ foreign + weight, data = d,
                               weights = aw)
  } else {
    centered <- fp_generate(d, weight, powers = selected_powers, center = TRUE,
                            center_weights = d$aw, prefix = "mfpcheck")
    selected_terms <- paste0("mfpcheck_", seq_along(selected_powers))
    selected_formula <- stats::as.formula(paste(
      "mpg ~", paste(c("foreign", selected_terms), collapse = " + ")))
    mfp_reference <- stats::lm(selected_formula, data = centered, weights = aw)
  }
  against("analytic-weight MFP coefficients", stats::coef(mfp_reference),
          stats::coef(mfp$fit))
})
