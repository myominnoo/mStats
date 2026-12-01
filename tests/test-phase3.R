library(mStats)
source("harness/helpers.R")
options(width = 80)

cohort <- data.frame(case = c(1, 1, 0, 0), exp = c(1, 0, 1, 0),
                     n = c(7, 12, 9, 2))

test("cs from weighted data equals the immediate form", {
  a <- cs(cohort, case, exp, weight = n)
  b <- csi(7, 12, 9, 2)
  same(a$table, b$table)
  stopifnot(near(a$table$estimate[2], (7 / 16) / (12 / 14)))
})

test("individual records give the same answer as frequency weights", {
  long <- cohort[rep(1:4, cohort$n), c("case", "exp")]
  same(cs(long, case, exp)$table, cs(cohort, case, exp, weight = n)$table)
})

test("odds ratio and Woolf interval follow the textbook formulas", {
  x <- cci(10, 5, 4, 12, woolf = TRUE)
  or <- (10 * 12) / (5 * 4)
  se <- sqrt(1 / 10 + 1 / 5 + 1 / 4 + 1 / 12)
  stopifnot(near(x$table$estimate[1], or))
  stopifnot(near(x$table$upper[1], or * exp(qnorm(.975) * se)))
})

test("exact limits agree with fisher.test to its precision", {
  x <- cci(10, 5, 4, 12)
  ref <- fisher.test(matrix(c(10, 4, 5, 12), 2))$conf.int
  stopifnot(abs(x$table$lower[1] / ref[1] - 1) < 1e-3,
            abs(x$table$upper[1] / ref[2] - 1) < 1e-3)
})

test("zero cells do not crash", {
  for (x in list(csi(0, 0, 5, 5), cci(0, 3, 4, 5), cci(3, 0, 4, 5),
                 cci(0, 0, 0, 0), iri(0, 0, 10, 10), mcci(5, 0, 0, 5),
                 csi(3, 2, 0, 0))) {
    stopifnot(length(shown(x)) > 0)
  }
})

test("empty strata and empty data are handled", {
  d <- data.frame(case = numeric(), exp = numeric(), s = character())
  stopifnot(length(shown(cs(d, case, exp))) > 0)
  d <- transform(cohort, s = c("a", "a", "a", "a"))
  x <- cc(d, case, exp, by = s, weight = n)
  stopifnot(nrow(x$table) == 3, length(shown(x)) > 0)
})

test("rows with missing values are left out", {
  d <- rbind(cohort, data.frame(case = c(NA, 1), exp = c(1, NA), n = c(5, 5)))
  same(cs(d, case, exp, weight = n)$table,
       cs(cohort, case, exp, weight = n)$table)
})

test("bad arguments are reported", {
  expect_error_like(cs(cohort, case, exp, standard = "n"), "need 'by'")
  expect_error_like(cs(cohort, case, exp, weight = -n), "weight")
  expect_error_like(csi(1, 2, -1, 4), "0 or more")
  expect_error_like(csi(1, 2, 3, 4, level = 100), "level")
  expect_error_like(cci(1, 2, 3, 4, woolf = TRUE, cornfield = TRUE),
                    "either")
})

test("grouped data gives one analysis per group", {
  d <- rbind(cbind(cohort, g = 1), cbind(cohort, g = 2))
  x <- cs(dplyr::group_by(d, g), case, exp, weight = n)
  stopifnot(nrow(x$table) == 2 * nrow(csi(7, 12, 9, 2)$table))
  stopifnot(any(grepl("g = 2", shown(x))))
})

test("tabodds and mhodds agree on a two-level exposure", {
  a <- tabodds(cohort, case, exp, weight = n, or = TRUE)
  b <- mhodds(cohort, case, exp, weight = n)
  stopifnot(near(a$table$odds_ratio[2], b$table$odds_ratio))
  stopifnot(near(a$table$lower[2], b$table$lower))
  stopifnot(length(shown(a)) > 0, length(shown(b)) > 0)
})

test("direct standardization matches a hand calculation", {
  d <- data.frame(pop = c(100, 300, 200, 200), cases = c(1, 30, 4, 18),
                  age = c(1, 2, 1, 2), town = c("a", "a", "b", "b"))
  x <- dstdize(d, cases, pop, age, by = town)
  share <- c(300, 500) / 800
  stopifnot(near(x$table$adjusted,
                 c(sum(share * c(.01, .1)), sum(share * c(.02, .09)))))
  stopifnot(length(shown(x)) > 0)
})

finish()
