library(mStats)
source("harness/helpers.R")

test("total estimates an unweighted sum and analytic interval", {
  d <- data.frame(x = c(1, 3, 10, NA), y = c(2, 4, 6, 8))
  fit <- total(d, x)
  x <- report_table(fit)
  values <- c(1, 3, 10)
  se <- sqrt(length(values)) * sd(values)
  critical <- qt(.975, length(values) - 1)
  stopifnot(x$obs == 3L, x$total == sum(values), near(x$se, se),
            near(x$lower, sum(values) - critical * se),
            near(x$upper, sum(values) + critical * se))
  fits(fit)
})

test("total supports by groups and grouped data", {
  d <- data.frame(x = c(1, 3, 10, NA), group = factor(c("a", "a", "b", "b")))
  fit <- total(d, x, by = group)
  x <- report_table(fit)
  stopifnot(identical(x$over, c("group = a", "group = b")),
            identical(x$obs, c(2L, 1L)), identical(x$total, c(4, 10)),
            is.na(x$se[2]))
  grouped <- report_table(total(dplyr::group_by(d, group), x))
  stopifnot(nrow(grouped) == 2L, identical(grouped$total, c(4, 10)))
})

test("total rejects nonnumeric and infinite values", {
  expect_error_like(total(data.frame(x = c("a", "b")), x), "numeric")
  expect_error_like(total(data.frame(x = c(1, Inf)), x), "infinite")
})

finish()
