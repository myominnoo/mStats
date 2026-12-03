source("harness/helpers.R")

d <- data.frame(
  x = c(2, 4, 4, 4, 5, 5, 7, 9, NA),
  s = c("a", "b", "b", "", "a", "c", "c", "c", NA),
  g = c(1, 1, 1, 1, 2, 2, 2, 2, 2)
)
attr(d$g, "labels") <- c(low = 1, high = 2)
attr(d$x, "label") <- "Score"

# summ -------------------------------------------------------------------------

test("summ: obs, mean, sd, min, max", {
  v <- summ(d, x)$table
  same(v$variable, "x")
  same(v$obs, 8L)
  stopifnot(near(v$mean, 5), near(v$sd, sqrt(32 / 7)), v$min == 2, v$max == 9)
})

test("summ: strings have no observations, as in Stata", {
  v <- summ(d)$table
  same(v$variable, c("x", "s", "g"))
  same(v$obs, c(8L, 0L, 9L))
  stopifnot(is.na(v$mean[2]))
})

# central moments of x: m2 = 4, m3 = 5.25, m4 = 44.5
test("summ detail: moments, percentiles and extremes", {
  v <- summ(d, x, detail = TRUE)$table
  stopifnot(near(v$variance, 32 / 7), near(v$sum, 40),
            near(v$skewness, 5.25 / 4^1.5), near(v$kurtosis, 44.5 / 16),
            near(v$p25, 4), near(v$p50, 4.5), near(v$p75, 6))
  same(c(v$smallest1, v$smallest4, v$largest4, v$largest1), c(2, 4, 5, 9))
})

test("summ: groups and printing", {
  skip <- !requireNamespace("dplyr", quietly = TRUE)
  if (!skip) {
    v <- summ(dplyr::group_by(mtcars, am), mpg)$table
    same(v$am, c(0, 1))
    stopifnot(near(v$mean, as.vector(tapply(mtcars$mpg, mtcars$am, mean))))
    fits(summ(dplyr::group_by(mtcars, am)))
  }
  out <- shown(summ(mtcars))
  stopifnot(has(out, "Variable"), has(out, "Std. dev."), has(out, "20.09062"))
  out <- shown(summ(d, x, detail = TRUE))
  for (text in c("Percentiles", "Smallest", "Largest", "Skewness",
                 "Kurtosis", "Score")) stopifnot(has(out, text))
  fits(summ(mtcars))
  fits(summ(d, detail = TRUE))
  fits(summ(d[0, ], detail = TRUE))
})

# inspect ----------------------------------------------------------------------

test("inspect: signs, integers, missing and unique", {
  v <- inspect(data.frame(x = c(-2, -1.5, 0, 0, 3, 2.5, NA)))$table
  same(c(v$negative, v$zero, v$positive, v$missing, v$unique),
       c(2L, 2L, 2L, 1L, 5L))
  same(c(v$negative_integer, v$positive_integer, v$integer, v$noninteger),
       c(1L, 1L, 4L, 2L))
})

test("inspect: more than 99 unique values, strings and printing", {
  v <- inspect(data.frame(x = 1:200))$table
  stopifnot(is.na(v$unique))
  stopifnot(has(shown(inspect(data.frame(x = 1:200))), "More than 99"))
  out <- shown(inspect(d))
  stopifnot(has(out, "Negative"), has(out, "Missing"), has(out, "#"))
  fits(inspect(d))
  fits(inspect(d[0, ]))
  fits(inspect(data.frame(x = c(NA_real_, Inf))))
})

# count_obs --------------------------------------------------------------------

test("count_obs: all rows, conditions and groups", {
  same(count_obs(d)$table$n, 9L)
  same(count_obs(d, x > 4)$table$n, 4L)
  same(count_obs(d, x > 4, g == 1)$table$n, 0L)
  limit <- 4
  same(count_obs(d, x > limit)$table$n, 4L)
  if (requireNamespace("dplyr", quietly = TRUE)) {
    v <- count_obs(dplyr::group_by(mtcars, am))$table
    same(v$n, c(19L, 13L))
  }
  stopifnot(has(shown(count_obs(d)), "9"))
  expect_error_like(count_obs(d, x), "TRUE or FALSE")
})

# list_obs ---------------------------------------------------------------------

test("list_obs: variables, rows, labels and missing values", {
  x <- list_obs(d, x, s, g, rows = c(1, 9))
  same(nrow(x$data), 2L)
  out <- shown(x)
  stopifnot(has(out, "low"), has(out, "high"), has(out, "."),
            has(out, "| 9 "))
  stopifnot(!has(shown(list_obs(d, g, nolabel = TRUE)), "low"))
})

test("list_obs: options and limits", {
  stopifnot(!has(shown(list_obs(d, x, noobs = TRUE)), "| 1 "))
  stopifnot(has(shown(list_obs(d, x, sum = TRUE)), "40"),
            has(shown(list_obs(d, x, mean = TRUE)), "Mean"))
  long <- data.frame(a_very_long_name = strrep("q", 200))
  out <- shown(list_obs(long, string = 10))
  stopifnot(has(out, "a_very~e"), has(out, "qqqqqqqqqq.."))
  stopifnot(has(shown(list_obs(data.frame(i = 1:500))), "400 more"))
  fits(list_obs(mtcars))
  fits(list_obs(long))
  fits(list_obs(d[0, ]))
  expect_error_like(list_obs(d, rows = 99), "rows")
  if (requireNamespace("dplyr", quietly = TRUE)) {
    stopifnot(has(shown(list_obs(dplyr::group_by(head(mtcars), am), mpg)),
                  "-> am = 1"))
  }
})

# tab --------------------------------------------------------------------------

test("tab one-way: counts, percentages and order", {
  v <- tab(d, s)$table
  same(v$value, c("a", "b", "c"))
  same(v$freq, c(2L, 2L, 3L))
  stopifnot(near(v$percent, c(2, 2, 3) / 7 * 100),
            near(v$cumulative, c(2, 4, 7) / 7 * 100))
  same(tab(d, s, missing = TRUE)$table$freq, c(2L, 2L, 2L, 3L))
  same(tab(d, s, sort = TRUE)$table$value, c("c", "a", "b"))
  same(tab(d, g)$table$label, c("low", "high"))
  out <- shown(tab(d, g))
  stopifnot(has(out, "low"), has(out, "Freq."), has(out, "Cum."),
            has(out, "Total"), has(out, "100.00"))
})

# 2 x 2: a = 3, b = 1, c = 1, d = 3
two <- data.frame(e = rep(c(0, 0, 1, 1), c(3, 1, 1, 3)),
                  o = rep(c(0, 1, 0, 1), c(3, 1, 1, 3)))

test("tab two-way: counts and percentages", {
  v <- tab(dplyr::group_by(two, o), e)$table
  same(v$freq, c(3L, 1L, 1L, 3L))
  stopifnot(near(v$expected, rep(2, 4)), near(v$row_percent, c(75, 25, 25, 75)),
            near(v$col_percent, c(75, 25, 25, 75)),
            near(v$cell_percent, c(37.5, 12.5, 12.5, 37.5)))
})

# chi2 = 8 * (9 - 1)^2 / 4^4 = 2; Cramer's V = (9 - 1) / 16 = 0.5
# Fisher: two-sided 34/70, one-sided 17/70
test("tab two-way: tests of association", {
  s <- tab(dplyr::group_by(two, o), e, chi2 = TRUE, lrchi2 = TRUE, V = TRUE, exact = TRUE)$stats
  stopifnot(near(s$chi2, 2), near(s$df, 1), near(s$p, pchisq(2, 1, lower.tail = FALSE)),
            near(s$lrchi2, 2 * (6 * log(1.5) + 2 * log(0.5))),
            near(s$cramers_v, 0.5), near(s$p_exact, 34 / 70),
            near(s$p_exact_one_sided, 17 / 70))
  flipped <- transform(two, o = 1 - o)
  stopifnot(near(tab(dplyr::group_by(flipped, o), e, V = TRUE)$stats$cramers_v, -0.5))
})

test("tab: printing, options and errors", {
  out <- shown(tab(dplyr::group_by(two, o), e, row = TRUE, col = TRUE, chi2 = TRUE,
                   exact = TRUE))
  for (text in c("Total", "75.00", "Pearson chi2(1)", "2.0000",
                 "Fisher's exact", "0.486")) stopifnot(has(out, text))
  stopifnot(!has(shown(tab(dplyr::group_by(two, o), e, row = TRUE, nofreq = TRUE)), "  3 "))
  fits(tab(dplyr::group_by(mtcars, carb), hp, row = TRUE, col = TRUE, cell = TRUE,
           expected = TRUE, chi2 = TRUE))
  fits(tab(d, s))
  fits(tab(d[0, ], s))
  fits(tab(dplyr::group_by(d[0, ], g), s, chi2 = TRUE))
  fits(tab(dplyr::group_by(data.frame(a = strrep("z", 100), b = 1), b), a))
  expect_error_like(tab(d), "at least one")
  expect_error_like(tab(d, s, row = TRUE), "group_by")
  expect_error_like(tab(dplyr::group_by(two, o), e, sort = TRUE), "one-way")
  expect_error_like(tab(dplyr::group_by(two, o), o), "other than")
})

test("tab: several variables give one one-way table each", {
  x <- tab(d, s, g)
  same(unique(x$table$variable), c("s", "g"))
  same(x$table$freq[x$table$variable == "g"], c(4L, 5L))
  out <- shown(x)
  stopifnot(has(out, "low"), has(out, "a"))
})

test("tab: grouping gives two-way tables, earlier groups give panels", {
  x <- tab(dplyr::group_by(mtcars, am), cyl)
  same(sum(x$table$freq), 32L)
  same(unique(x$table$col_value), c("0", "1"))
  y <- tab(dplyr::group_by(mtcars, vs, am), cyl, gear, chi2 = TRUE)
  same(nrow(y$stats), 4L)
  same(sum(y$table$freq), 64L)
  stopifnot(has(shown(y), "-> vs = 1"), has(shown(y), "Columns: am"))
  ref <- table(mtcars$cyl, mtcars$am)
  stopifnot(near(tab(dplyr::group_by(mtcars, am), cyl, chi2 = TRUE)$stats$chi2,
                 unname(suppressWarnings(chisq.test(ref, correct = FALSE))$statistic)))
})

# tabstat ----------------------------------------------------------------------

test("tabstat: statistics by name", {
  v <- tabstat(d, x, statistics = c("n", "mean", "sum", "min", "max", "range",
                                    "sd", "variance", "cv", "semean", "median",
                                    "iqr", "skewness", "kurtosis"))$table
  sd_x <- sqrt(32 / 7)
  stopifnot(near(v$value, c(8, 5, 40, 2, 9, 7, sd_x, 32 / 7, sd_x / 5,
                            sd_x / sqrt(8), 4.5, 2, 5.25 / 8, 44.5 / 16)))
  same(tabstat(d, x, statistics = "q")$table$statistic, c("p25", "p50", "p75"))
})

test("tabstat: by, total, casewise and layout", {
  x <- tabstat(dplyr::group_by(mtcars, am), mpg, wt)
  same(x$table$am, c("0", "0", "1", "1", "Total", "Total"))
  stopifnot(near(x$table$value[x$table$am == "Total"],
                 c(mean(mtcars$mpg), mean(mtcars$wt))))
  stopifnot(!has(tabstat(dplyr::group_by(mtcars, am), mpg, total = FALSE)$table$am,
                 "Total"))
  pairs <- data.frame(a = c(1, 2, NA), b = c(NA, 2, 3))
  same(tabstat(pairs, a, b, statistics = "n")$table$value, c(2, 2))
  same(tabstat(pairs, a, b, statistics = "n", casewise = TRUE)$table$value,
       c(1, 1))
  out <- shown(tabstat(dplyr::group_by(mtcars, am), mpg, wt, statistics = c("mean", "sd")))
  stopifnot(has(out, "mpg"), has(out, "Total"))
  fits(tabstat(dplyr::group_by(mtcars, cyl), statistics = c("mean", "sd", "p50")))
  fits(tabstat(mtcars, columns = "statistics",
               statistics = c("n", "mean", "min", "max")))
  expect_error_like(tabstat(d, x, statistics = "avg"), "avg")
  expect_error_like(tabstat(d, s), "numeric")
})

finish()
