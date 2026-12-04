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

finish()
