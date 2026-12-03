library(mStats)
source("harness/helpers.R")
options(width = 80)
ok <- function(...) stopifnot(...)

data <- data.frame(id = c(1, 2, 3, 4), time = c(2, 4, 6, 8),
                   dead = c(1, 0, 1, 1), exposure = c(0, 0, 1, 1))
s <- stset(data, time, failure = dead, id = id)

test("stdescribe reports records, people and time at risk", {
  x <- stdescribe(s)$table
  ok(x$total[x$category == "Number of subjects"] == 4,
     x$total[x$category == "Number of records"] == 4,
     x$total[x$category == "Time at risk"] == 20,
     x$total[x$category == "Failures"] == 3)
  fits(stdescribe(s))
})

test("stsum reports the Kaplan-Meier quartiles and grouped totals", {
  x <- stsum(s)$table
  ok(x$subjects == 4, near(x$risk, 20), near(x$incidence_rate, 3 / 20),
     x$p25 == 2, x$p50 == 6, x$p75 == 8)
  grouped <- stsum(s, by = exposure)$table
  ok(nrow(grouped) == 3, grouped$subjects[3] == 4)
  fits(stsum(s, by = exposure))
})

test("stir and stptime use events and person-time from stset", {
  x <- stir(s, exposure)
  ok(near(x$table$rate, c(1 / 6, 2 / 14)), near(x$stats$rate_ratio, (2 / 14) / (1 / 6)))
  p <- stptime(s, at = c(3, 6), per = 1000)$table
  ok(near(p$person_time, c(11, 7, 2)), identical(p$failures, c(1L, 1L, 1L)),
     near(p$rate, c(1000 / 11, 1000 / 7, 500)))
  fits(stir(s, exposure)); fits(stptime(s, at = c(3, 6)))
  expect_error_like(stir(s, time), "two levels")
})

test("ltable calculates actuarial interval survival", {
  d <- stset(data.frame(time = c(1, 2, 3, 4), dead = c(1, 0, 1, 0)), time,
             failure = dead)
  x <- ltable(d, interval = 2)
  ok(nrow(x$table) == 2, x$table$risk[1] == 4,
     x$table$fail[1] == 1, x$table$survival[1] > 0,
     x$table$survival[2] <= x$table$survival[1])
})

test("stmh combines stratified incidence rates", {
  d <- data.frame(time = c(2, 3, 2, 4, 3, 4, 2, 3),
                  fail = c(1, 0, 0, 1, 1, 0, 0, 1),
                  exposure = c(0, 0, 1, 1, 0, 0, 1, 1),
                  stratum = rep(c("a", "b"), each = 4))
  s <- stset(d, time, failure = fail)
  x <- stmh(s, exposure, stratum)
  ok(nrow(x$table) == 2, is.finite(x$stats$rate_ratio),
     x$stats$rate_ratio > 0)
})

finish()
