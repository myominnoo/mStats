library(mStats)
source("harness/helpers.R")

test("makespline generates piecewise-linear hinge terms", {
  d <- data.frame(x = c(1, 2, 3, 4, 5), y = 5:1)
  x <- makespline(d, x, knots = c(2, 4), distinct = 2)
  stopifnot(identical(names(x), c("x", "y", "x_1_1", "x_1_2")),
            identical(x$x_1_1, c(0, 0, 1, 2, 3)),
            identical(x$x_1_2, c(0, 0, 0, 0, 1)),
            identical(attr(x, "spline_knots")$x, c(2, 4)))
  fits(x)
})

test("makespline creates locally scaled first-order interval bases", {
  d <- data.frame(x = 1:6)
  local <- makespline(d, x, knots = c(3, 4), local = TRUE, distinct = 2)
  scaled <- (d$x - 1) / 5
  knots <- c(3, 4) / 5 - 1 / 5
  expected <- cbind(pmin(scaled, knots[1]),
                    pmax(pmin(scaled, knots[2]) - knots[1], 0),
                    pmax(scaled - knots[2], 0))
  stopifnot(ncol(local) == 4L,
            near(as.matrix(local[paste0("x_1_", 1:3)]), expected),
            isTRUE(attr(local, "spline_local")))
  piecewise <- makespline(d, x, knots = 3, type = "piecewise", order = 1,
                          local = TRUE, distinct = 2)
  stopifnot(near(as.matrix(piecewise[paste0("x_", 1:2)]),
                  cbind(pmin(scaled, .4), pmax(scaled - .4, 0))))
  expect_error_like(makespline(d, x, type = "bspline", local = TRUE,
                               distinct = 2),
                    "supported for linear")
})

test("makespline uses Harrell percentiles for restricted cubic knots", {
  d <- data.frame(x = seq(1, 101, length.out = 101))
  percentiles <- list(`3` = c(10, 50, 90), `4` = c(5, 35, 65, 95),
                      `5` = c(5, 27.5, 50, 72.5, 95),
                      `6` = c(5, 23, 41, 59, 77, 95),
                      `7` = c(2.5, 18.33, 34.17, 50, 65.83, 81.67, 97.5))
  for (count in 3:7) {
    fit <- makespline(d, x, type = "rcs", nknots = count, harrell = TRUE)
    expected <- unname(quantile(d$x, percentiles[[as.character(count)]] / 100,
                                type = 2))
    stopifnot(near(attr(fit, "spline_knots")$x, expected))
  }
  expect_error_like(makespline(d, x, type = "linear", harrell = TRUE),
                    "only for restricted cubic")
  expect_error_like(makespline(d, x, type = "rcs", nknots = 2,
                               harrell = TRUE), "3 to 7 knots")
})

test("makespline accepts explicit basis names and optional replacement", {
  d <- data.frame(x = 1:5, custom1 = rep(-1, 5), custom2 = rep(-1, 5))
  named <- makespline(d, x, knots = c(2, 4), basis = c("custom1", "custom2"),
                      replace = TRUE, distinct = 2)
  stopifnot(identical(named$custom1, c(0, 0, 1, 2, 3)),
            identical(named$custom2, c(0, 0, 0, 0, 1)),
            !any(c("x_1_1", "x_1_2") %in% names(named)))
  expect_error_like(makespline(d, x, type = "rcs",
                               basis = c("a", "b"), distinct = 2),
                    "not provide enough")
  expect_error_like(makespline(d, x, knots = 2,
                               basis = c("a", "b", "c"), distinct = 2),
                    "more names than")
})

test("makespline uses Stata percentile knots and supports a basis prefix", {
  d <- data.frame(x = c(1, 2, 3, 4, 5), z = c(2, 4, 6, 8, 10))
  x <- makespline(d, x, nknots = 3, basis = "s", distinct = 2)
  stopifnot(identical(attr(x, "spline_knots")$x, c(2, 3, 4)),
            identical(names(x)[3:5], c("s_1_1", "s_1_2", "s_1_3")))
  multi <- makespline(d, x, z, knots = c(3), basis = "sp", distinct = 2)
  stopifnot(all(c("sp_x_1_1", "sp_z_1_1") %in% names(multi)))
})

test("makespline rejects invalid variables, knots, and collisions", {
  d <- data.frame(x = c(1, 2, 3), bad = c(1, Inf, 3), text = letters[1:3])
  expect_error_like(makespline(d, text, distinct = 2), "numeric")
  expect_error_like(makespline(d, bad, distinct = 2), "finite")
  expect_error_like(makespline(d, x, knots = c(1, 3), distinct = 2),
                    "strictly inside")
  expect_error_like(makespline(transform(d, x_1_1 = 0), x, knots = 2,
                               distinct = 2),
                    "already exists")
})

test("makespline supports B-spline and restricted cubic bases", {
  d <- data.frame(x = seq(1, 20), y = 1:20)
  bs <- makespline(d, x, knots = c(7, 13), type = "bspline", order = 3,
                   basis = "bs")
  expected_bs <- suppressWarnings(splines::bs(
    d$x, knots = c(7, 13), degree = 3,
    Boundary.knots = c(1.19, 19.81), intercept = TRUE))
  stopifnot(near(as.matrix(bs[paste0("bs_", 1:6)]), unclass(expected_bs)))
  exact_boundary <- makespline(d, x, knots = c(7, 13), type = "bspline",
                               order = 3, basis = "exact", bsepsilon = 0)
  expected_exact <- splines::bs(d$x, knots = c(7, 13), degree = 3,
                                Boundary.knots = range(d$x), intercept = TRUE)
  stopifnot(near(as.matrix(exact_boundary[paste0("exact_", 1:6)]),
                 unclass(expected_exact)),
            attr(bs, "spline_bsepsilon") == .01,
            attr(exact_boundary, "spline_bsepsilon") == 0)
  rcs <- makespline(d, x, knots = c(7, 13), type = "rcs", basis = "rcs")
  expected_rcs <- splines::ns(d$x, knots = c(7, 13),
                              Boundary.knots = range(d$x))
  stopifnot(near(as.matrix(rcs[paste0("rcs_", 1:3)]), unclass(expected_rcs)))
  expect_error_like(makespline(d, x, type = "bspline", bsepsilon = .5),
                    "bsepsilon.*finite")
  expect_error_like(makespline(d, x, bsepsilon = 0), "only to B-spline")
})

test("makespline accepts named per-variable knot locations", {
  d <- data.frame(x = 1:20, y = 11:30)
  fitted <- makespline(d, x:y,
                       knots = list(y = c(16, 24), x = c(6, 14)),
                       type = "bspline", basis = "bs")
  x_reference <- splines::bs((d$x - 1) / 19, knots = c(5, 13) / 19,
                             degree = 3, Boundary.knots = c(.01, .99),
                             intercept = TRUE)
  y_reference <- splines::bs((d$y - 11) / 19, knots = c(5, 13) / 19,
                             degree = 3, Boundary.knots = c(.01, .99),
                             intercept = TRUE)
  stopifnot(identical(attr(fitted, "spline_knots"),
                      list(x = c(6, 14), y = c(16, 24))),
            near(as.matrix(fitted[paste0("bs_x_", 1:6)]),
                 unclass(x_reference)),
            near(as.matrix(fitted[paste0("bs_y_", 1:6)]),
                 unclass(y_reference)))
  expect_error_like(makespline(d, x:y, knots = list(x = c(6, 14)),
                               type = "bspline"),
                    "must name each selected variable")
  expect_error_like(makespline(d, x:y, knots = list(c(6, 14)),
                               type = "bspline"),
                    "one entry per selected variable")
})

test("makespline supports quadratic and cubic piecewise polynomials", {
  d <- data.frame(x = 1:6)
  z <- (d$x - min(d$x)) / diff(range(d$x))
  quadratic <- makespline(d, x, knots = 3, type = "piecewise", order = 2,
                          distinct = 2)
  stopifnot(identical(names(quadratic)[-1], paste0("x_", 1:4)),
            near(quadratic$x_1, z), near(quadratic$x_2, z^2),
            near(quadratic$x_3, pmax(z - .4, 0)),
            near(quadratic$x_4, pmax(z - .4, 0)^2),
            isTRUE(attr(quadratic, "spline_rescale")))
  cubic <- makespline(d, x, knots = 3, type = "piecewise", order = 3,
                      distinct = 2)
  stopifnot(ncol(cubic) == 7,
            near(cubic$x_6, pmax(z - .4, 0)^3))
  raw <- makespline(d, x, knots = 3, type = "piecewise", order = 2,
                    rescale = FALSE, distinct = 2)
  stopifnot(near(raw$x_1, d$x), near(raw$x_3, pmax(d$x - 3, 0)),
            identical(attr(raw, "spline_rescale"), FALSE))
})

test("makespline stores rescaled inputs with stub or exact names", {
  d <- data.frame(x = 1:6, z = c(2, 4, 6, 8, 10, 12))
  stub <- makespline(d, x, knots = 3, type = "piecewise", order = 2,
                     rescaled = "scaled", distinct = 2)
  stopifnot(near(stub$scaled1, (d$x - 1) / 5))
  exact <- makespline(d, x, z, knots = 3, type = "rcs",
                      rescaled = c("x01", "z01"), distinct = 2)
  stopifnot(near(exact$x01, (d$x - 1) / 5),
            near(exact$z01, (d$z - 2) / 10))
  expect_error_like(makespline(d, x, rescaled = "scaled"),
                    "rescaled piecewise or restricted-cubic")
  expect_error_like(makespline(d, x, z, type = "rcs",
                               rescaled = c("onlyone", "second", "extra")),
                    "one name per input variable")
})

test("makespline places generated knots uniformly across the range", {
  d <- data.frame(x = c(0, 1, 2, 3, 4, 10))
  fit <- makespline(d, x, nknots = 2, type = "piecewise", uniform = TRUE,
                    distinct = 2)
  stopifnot(near(attr(fit, "spline_knots")$x, c(10 / 3, 20 / 3)))
  expect_error_like(makespline(d, x, knots = 3, uniform = TRUE),
                    "nknots.*explicit")
  expect_error_like(makespline(d, x, type = "rcs", harrell = TRUE,
                               uniform = TRUE),
                    "cannot be combined")
})

test("makespline enforces Stata's minimum distinct-value requirement", {
  d <- data.frame(x = rep(1:9, each = 2))
  expect_error_like(makespline(d, x), "at least 10 distinct")
  x <- makespline(d, x, distinct = 9, nknots = 2)
  stopifnot(length(attr(x, "spline_knots")$x) == 2L)
  expect_error_like(makespline(d, x, distinct = 1.5),
                    "positive integer")
})

finish()
