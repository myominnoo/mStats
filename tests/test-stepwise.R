library(mStats)
source("harness/helpers.R")

test("stepwise forward and backward selection retain reproducible terms", {
  set.seed(714)
  d <- data.frame(x = rnorm(180), z = rnorm(180), q = rnorm(180))
  d$y <- 3 * d$x + rnorm(180, sd = .4)
  forward <- stepwise(d, y ~ x + z + q, pe = .01)
  backward <- stepwise(d, y ~ x + z + q, pr = .05)
  stopifnot(identical(forward$selected, "x"),
            identical(backward$selected, "x"),
            nrow(forward$history) == 1L,
            forward$history$action == "enter",
            inherits(forward$fit, "mstats_fit"), forward$converged)
  fits(forward)
})

test("stepwise supports bidirectional, locked, and factor terms", {
  set.seed(715)
  d <- data.frame(x = rnorm(150), z = rnorm(150),
                  group = factor(rep(letters[1:3], 50)))
  d$y <- 2 * d$x + rnorm(150)
  result <- stepwise(d, y ~ group + x + z, pe = .05, pr = .1,
                     forward = TRUE, lockterm1 = TRUE)
  stopifnot(result$selected[1] == "group", "x" %in% result$selected,
            all(result$table$locked[result$table$term == "group"]),
            nrow(result$history) >= 1L)
  fits(result)
})

test("stepwise likelihood-ratio entry matches nested-model reference", {
  set.seed(716)
  d <- data.frame(x = rnorm(240), z = rnorm(240))
  d$y <- stats::rbinom(240, 1, stats::plogis(-.4 + 1.2 * d$x))
  result <- stepwise(d, y ~ x + z, pe = .01, method = "logistic", lr = TRUE)
  ref0 <- stats::glm(y ~ 1, data = d, family = stats::binomial())
  ref1 <- stats::glm(y ~ x, data = d, family = stats::binomial())
  expected <- stats::anova(ref0, ref1, test = "Chisq")[2L, "Pr(>Chi)"]
  actual <- result$history$p[result$history$term == "x"]
  stopifnot(identical(result$selected, "x"), near(actual, expected))
})

test("stepwise uses frequency weights like expanded observations", {
  d <- data.frame(y = c(1, 2, 3, 4, 5, 7), x = 1:6,
                  z = c(2, 1, 3, 5, 4, 7), w = c(1, 2, 1, 2, 1, 1))
  expanded <- d[rep(seq_len(nrow(d)), d$w), ]
  weighted <- stepwise(d, y ~ x + z, pr = .2, weight = w)
  reference <- stepwise(expanded, y ~ x + z, pr = .2)
  stopifnot(identical(weighted$selected, reference$selected),
            near(weighted$fit$coefficients, reference$fit$coefficients))
})

test("stepwise validates explicit criteria and options", {
  d <- data.frame(y = 1:8, x = 1:8)
  expect_error_like(stepwise(d, y ~ x), "specify an entry criterion")
  expect_error_like(stepwise(d, y ~ x, forward = TRUE, pe = .1),
                    "requires both")
  expect_error_like(stepwise(d, y ~ x, pr = 1), "p-value threshold")
  expect_error_like(stepwise(d, y ~ x, pr = .1, lr = TRUE),
                    "requires a likelihood model")
  stopifnot(identical(stepwise(d, y ~ x, pr = .1, weight = NULL)$selected,
                      "x"))
})

finish()
