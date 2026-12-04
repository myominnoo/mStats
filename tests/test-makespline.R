library(mStats)
source("harness/helpers.R")

test("makespline generates piecewise-linear hinge terms", {
  d <- data.frame(x = c(1, 2, 3, 4, 5), y = 5:1)
  x <- makespline(d, x, knots = c(2, 4))
  stopifnot(identical(names(x), c("x", "y", "x_1_1", "x_1_2")),
            identical(x$x_1_1, c(0, 0, 1, 2, 3)),
            identical(x$x_1_2, c(0, 0, 0, 0, 1)),
            identical(attr(x, "spline_knots")$x, c(2, 4)))
  fits(x)
})

test("makespline uses Stata percentile knots and supports a basis prefix", {
  d <- data.frame(x = c(1, 2, 3, 4, 5), z = c(2, 4, 6, 8, 10))
  x <- makespline(d, x, nknots = 3, basis = "s")
  stopifnot(identical(attr(x, "spline_knots")$x, c(2, 3, 4)),
            identical(names(x)[3:5], c("s_1_1", "s_1_2", "s_1_3")))
  multi <- makespline(d, x, z, knots = c(3), basis = "sp")
  stopifnot(all(c("sp_x_1_1", "sp_z_1_1") %in% names(multi)))
})

test("makespline rejects invalid variables, knots, and collisions", {
  d <- data.frame(x = c(1, 2, 3), bad = c(1, Inf, 3), text = letters[1:3])
  expect_error_like(makespline(d, text), "numeric")
  expect_error_like(makespline(d, bad), "finite")
  expect_error_like(makespline(d, x, knots = c(1, 3)), "strictly inside")
  expect_error_like(makespline(transform(d, x_1_1 = 0), x, knots = 2),
                    "already exists")
})

finish()
