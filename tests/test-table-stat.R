library(mStats)
source("harness/helpers.R")

test("one-way frequencies match base table", {
  x <- table_stat(mtcars, cyl)$table
  want <- as.vector(table(mtcars$cyl))
  stopifnot(identical(as.numeric(x$freq[1:3]), as.numeric(want)))
  stopifnot(x$row_value[4] == "Total", x$freq[4] == nrow(mtcars))
})

test("means and standard deviations match tapply", {
  x <- table_stat(mtcars, cyl, var = mpg, statistic = c("mean", "sd"))$table
  stopifnot(near(x$mean[1:3], as.vector(tapply(mtcars$mpg, mtcars$cyl, mean))))
  stopifnot(near(x$sd[1:3], as.vector(tapply(mtcars$mpg, mtcars$cyl, sd))))
  stopifnot(near(x$mean[4], mean(mtcars$mpg)))
})

test("grouping puts the second variable across the columns", {
  skip <- !requireNamespace("dplyr", quietly = TRUE)
  if (!skip) {
    x <- dplyr::group_by(mtcars, am) |>
      table_stat(cyl, var = mpg, statistic = "mean")
    cell <- x$table[x$table$row_value == "4" & x$table$col_value == "1", "mean"]
    stopifnot(near(cell, mean(mtcars$mpg[mtcars$cyl == 4 & mtcars$am == 1])))
    stopifnot(has(shown(x), "Columns: am"))
  }
})

test("percentages sum to 100 and total can be dropped", {
  x <- table_stat(mtcars, cyl, statistic = "percent", total = FALSE)$table
  stopifnot(near(sum(x$percent), 100), nrow(x) == 3L)
})

test("missing values in var are ignored by summaries", {
  d <- data.frame(g = c("a", "a", "b"), y = c(1, NA, 4))
  x <- table_stat(d, g, var = y, statistic = c("n", "mean"))$table
  stopifnot(x$mean[1] == 1, x$n[1] == 1, x$mean[2] == 4)
})

test("bad input gives clear errors", {
  expect_error_like(table_stat(mtcars, cyl, statistic = "mean"), "name it in `var`")
  expect_error_like(table_stat(mtcars, cyl, statistic = "nope"), "unknown statistic")
  expect_error_like(table_stat(mtcars, c(cyl, am)), "exactly one variable")
})

finish()
