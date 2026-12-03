source("harness/helpers.R")

d <- data.frame(
  id = 1:6,
  g = c("a", "a", "a", "b", "b", "b"),
  x = c(1, 2, NA, 4, 4, 10),
  y = c(2, NA, NA, 1, 3, 5)
)
attr(d$x, "label") <- "Ex"

# egen -------------------------------------------------------------------------

test("egen: statistics constant within groups", {
  r <- egen(dplyr::group_by(d, g), m = mean(x), t = total(x), n = count(x), md = median(x),
            hi = max(x), lo = min(x))
  stopifnot(near(r$m, rep(c(1.5, 6), each = 3)))
  same(r$t, rep(c(3, 18), each = 3))
  same(r$n, rep(c(2L, 3L), each = 3))
  stopifnot(near(r$md, rep(c(1.5, 4), each = 3)))
  same(r$hi, rep(c(2, 10), each = 3))
  same(r$lo, rep(c(1, 4), each = 3))
  same(r$x, d$x)
  same(attr(r$x, "label"), "Ex")
})

test("egen: missing values follow Stata", {
  all_missing <- data.frame(x = c(NA_real_, NA))
  r <- egen(all_missing, t = total(x), t2 = total(x, missing = TRUE),
            m = mean(x), hi = max(x), s = sd(x))
  same(r$t, c(0, 0))
  stopifnot(all(is.na(r$t2)), all(is.na(r$m)), all(is.na(r$hi)),
            all(is.na(r$s)), !any(is.nan(r$m)))
})

test("egen: row functions", {
  r <- egen(d, tot = rowtotal(x, y), tot2 = rowtotal(x, y, missing = TRUE),
            m = rowmean(x, y), hi = rowmax(x, y), lo = rowmin(x, y),
            miss = rowmiss(x, y), non = rownonmiss(x, y),
            md = rowmedian(x, y), s = rowsd(x, y),
            f = rowfirst(x, y), l = rowlast(x, y))
  same(r$tot, c(3, 2, 0, 5, 7, 15))
  same(r$tot2, c(3, 2, NA, 5, 7, 15))
  stopifnot(near(r$m, c(1.5, 2, NA, 2.5, 3.5, 7.5)))
  same(r$hi, c(2, 2, NA, 4, 4, 10))
  same(r$lo, c(1, 2, NA, 1, 3, 5))
  same(r$miss, c(0L, 1L, 2L, 0L, 0L, 0L))
  same(r$non, c(2L, 1L, 0L, 2L, 2L, 2L))
  stopifnot(near(r$s[1], sd(c(1, 2))), is.na(r$s[2]))
  same(r$f, c(1, 2, NA, 4, 4, 10))
  same(r$l, c(2, 2, NA, 1, 3, 5))
})

test("egen: rank, group, tag, std, seq, cut and others", {
  r <- egen(d, rk = rank(x), rf = rank(x, field = TRUE),
            rt = rank(x, track = TRUE), gr = group(g, x), tg = tag(g),
            z = std(x), k = seq(), p = pc(x), q = pctile(x, p = 25),
            c = cut(x, at = c(1, 4, 10)), ci = cut(x, at = c(1, 4, 10),
            icodes = TRUE), s = concat(g, id, punct = "-"),
            any = anymatch(x, y, values = c(1, 5)),
            n = anycount(x, y, values = c(1, 5)))
  same(r$rk, c(1, 2, NA, 3.5, 3.5, 5))
  same(r$rf, c(5, 4, NA, 2, 2, 1))
  same(r$rt, c(1, 2, NA, 3, 3, 5))
  same(r$gr, c(1L, 2L, NA, 3L, 3L, 4L))
  same(r$tg, c(1L, 0L, 0L, 1L, 0L, 0L))
  stopifnot(near(r$z, (d$x - 4.2) / sd(c(1, 2, 4, 4, 10))))
  same(r$k, 1:6)
  stopifnot(near(r$p, 100 * d$x / 21))
  stopifnot(near(r$q, rep(2, 6)))
  same(r$c, c(1, 1, NA, 4, 4, NA))
  same(r$ci, c(0L, 0L, NA, 1L, 1L, NA))
  same(r$s[1:2], c("a-1", "a-2"))
  same(r$any, c(1L, 0L, 0L, 1L, 0L, 1L))
  same(r$n, c(1L, 0L, 0L, 1L, 0L, 1L))
  same(egen(d, m = mode(x))$m, rep(4, 6))
  same(egen(d, k = seq(from = 1, to = 2, block = 2))$k,
       c(1L, 1L, 2L, 2L, 1L, 1L))
})

test("egen: outer variables, groups and errors", {
  shift <- 10
  # a new variable carries no label from its source
  same(egen(d, z = x + shift)$z, as.vector(d$x) + 10)
  if (requireNamespace("dplyr", quietly = TRUE)) {
    r <- egen(dplyr::group_by(d, g), m = max(x))
    same(r$m, rep(c(2, 10), each = 3))
    stopifnot(inherits(r, "grouped_df"))
    t <- egen(dplyr::group_by(tibble::as_tibble(d), g), m = max(x))
    stopifnot(inherits(t, "tbl_df"))
  }
  expect_error_like(egen(d, x = mean(y)), "already")
  expect_error_like(egen(d, mean(y)), "name")
  expect_error_like(egen(d, z = c(1, 2)), "length")
})

# recode -----------------------------------------------------------------------

age <- data.frame(age = c(0, 5, 17, 18, 40, 90, NA), z = 1:7)

test("recode_vars: ranges, keywords, labels and new variables", {
  r <- recode_vars(age, age, rules = c("min/17 = 1 'child'",
                                       "18/max = 2 'adult'"),
                   generate = "grp")
  same(as.vector(r$grp), c(1, 1, 1, 2, 2, 2, NA))
  same(attr(r$grp, "labels"), c(child = 1, adult = 2))
  same(r$age, age$age)
  r <- recode_vars(age, age, rules = c("0 5 = 1", "missing = 9", "else = 0"))
  same(r$age, c(1, 1, 0, 0, 0, 0, 9))
  r <- recode_vars(age, age, rules = c("nonmissing = 1", ". = 2"),
                   prefix = "r_")
  same(r$r_age, c(1, 1, 1, 1, 1, 1, 2))
})

test("recode_vars: first rule wins and unmatched values stay", {
  r <- recode_vars(age, age, rules = c("0/18 = 1", "18 = 2", "40 = ."))
  same(r$age, c(1, 1, 1, 1, NA, 90, NA))
  r <- recode_vars(age, age, z, rules = "1/5 = 0", generate = c("a", "b"))
  same(r$b, c(0, 0, 0, 0, 0, 6, 7))
  expect_error_like(recode_vars(age, age, rules = "abc = 1"), "abc")
  expect_error_like(recode_vars(age, age, rules = "1"), "=")
  expect_error_like(recode_vars(age, age, z, rules = "1=2", generate = "a"),
                    "generate")
  expect_error_like(recode_vars(age, age, rules = "1=2", generate = "z"),
                    "already")
})

# labels, encode, decode -------------------------------------------------------

test("labels: data, variables and values", {
  r <- label_data(d, "Study")
  same(attr(r, "label"), "Study")
  r <- label_variable(d, y = "Why", x = "")
  same(attr(r$y, "label"), "Why")
  stopifnot(is.null(attr(r$x, "label", exact = TRUE)))
  sex <- label_define(male = 1, female = 2)
  r <- label_values(data.frame(a = c(1, 2), b = c(2, 1)), a, b, labels = sex)
  same(attr(r$b, "labels"), c(male = 1, female = 2))
  r <- label_values(r, a, labels = NULL)
  stopifnot(is.null(attr(r$a, "labels", exact = TRUE)))
  same(tab(r, b)$table$label, c("male", "female"))
  expect_error_like(label_variable(d, nope = "x"), "nope")
  expect_error_like(label_define(1, 2), "name")
  expect_error_like(label_define(a = 1.5), "whole")
  expect_error_like(label_define(a = 1, b = 1), "once")
  expect_error_like(label_values(d, g, labels = sex), "numeric")
})

test("encode: codes follow sorted order", {
  s <- data.frame(s = c("pear", "apple", "", NA, "Zebra", "apple"))
  r <- encode(s, s, generate = "n")
  same(as.vector(r$n), c(3L, 2L, NA, NA, 1L, 2L))
  same(attr(r$n, "labels"), c(Zebra = 1L, apple = 2L, pear = 3L))
  known <- label_define(apple = 5)
  r <- encode(s, s, generate = "n", labels = known)
  same(as.vector(r$n), c(7L, 5L, NA, NA, 6L, 5L))
  r <- encode(s, s, generate = "n", labels = known, noextend = TRUE)
  same(as.vector(r$n), c(NA, 5L, NA, NA, NA, 5L))
  expect_error_like(encode(d, x, generate = "n"), "string")
  expect_error_like(encode(s, s, generate = "s"), "already")
})

test("decode: labels become strings", {
  n <- data.frame(n = c(1, 2, 3, NA), f = factor(c("u", "v", NA, "u")))
  attr(n$n, "labels") <- c(one = 1, two = 2)
  same(decode(n, n, generate = "s")$s, c("one", "two", NA, NA))
  same(decode(n, f, generate = "s")$s, c("u", "v", NA, "u"))
  expect_error_like(decode(d, x, generate = "s"), "value labels")
})

# duplicates -------------------------------------------------------------------

dup <- data.frame(a = c(1, 1, 2, 3, 3, 3, NA, NA),
                  b = c("x", "x", "y", "z", "z", "q", "m", "m"))

test("duplicates: report, examples and list", {
  r <- duplicates(dup)$table
  same(r$copies, c(1L, 2L))
  same(r$observations, c(2L, 6L))
  same(r$surplus, c(0L, 3L))
  r <- duplicates(dup, a)$table
  same(r$copies, c(1L, 2L, 3L))
  same(r$surplus, c(0L, 2L, 2L))
  e <- duplicates(dup, action = "examples")$table
  same(e$observation, c(1L, 4L, 7L))
  same(e$copies, c(2L, 2L, 2L))
  l <- duplicates(dup, action = "list")$table
  same(l$observation, c(1L, 2L, 4L, 5L, 7L, 8L))
  same(l$group, c(1L, 1L, 2L, 2L, 3L, 3L))
  for (action in c("report", "examples", "list")) {
    fits(duplicates(dup, action = action))
    fits(duplicates(dup[0, ], action = action))
    fits(duplicates(mtcars, cyl, action = action))
  }
  stopifnot(has(shown(duplicates(dup)), "surplus"))
})

test("duplicates: tag and drop", {
  same(duplicates(dup, action = "tag", generate = "t")$t,
       c(1L, 1L, 0L, 1L, 1L, 0L, 1L, 1L))
  r <- suppressMessages(duplicates(dup, action = "drop"))
  same(nrow(r), 5L)
  same(r$b, c("x", "y", "z", "q", "m"))
  r <- suppressMessages(duplicates(dup, a, action = "drop", force = TRUE))
  same(r$a, c(1, 2, 3, NA))
  expect_error_like(duplicates(dup, a, action = "drop"), "force")
  expect_error_like(duplicates(dup, action = "tag"), "generate")
  # numbers that print alike are still different
  close <- data.frame(a = c(1, 1 + 1e-15))
  same(duplicates(close, action = "tag", generate = "t")$t, c(0L, 0L))
})

# merge and append -------------------------------------------------------------

people <- data.frame(id = c(3, 1, 2), sex = c("f", "m", NA),
                     w = c(60, NA, 80))
visits <- data.frame(id = c(1, 2, 4), w = c(70, 85, 90), bp = c(120, 130, 140))
quiet <- function(...) suppressMessages(merge_data(...))

test("merge_data: 1:1 keeps master order and values", {
  r <- quiet(people, visits, by = id)
  same(r$id, c(3, 1, 2, 4))
  same(r$w, c(60, NA, 80, 90))
  same(r$bp, c(NA, 120, 130, 140))
  same(r$sex, c("f", "m", NA, NA))
  same(as.vector(r[["_merge"]]), c(1L, 3L, 3L, 2L))
  stopifnot(has(names(attr(r[["_merge"]], "labels")), "matched"))
})

test("merge_data: update, replace, keep and keepusing", {
  r <- quiet(people, visits, by = id, update = TRUE)
  same(r$w, c(60, 70, 80, 90))
  same(as.vector(r[["_merge"]]), c(1L, 4L, 5L, 2L))
  r <- quiet(people, visits, by = id, update = TRUE, replace = TRUE)
  same(r$w, c(60, 70, 85, 90))
  r <- quiet(people, visits, by = id, keep = c("match", "master"))
  same(r$id, c(3, 1, 2))
  r <- quiet(people, visits, by = id, keepusing = bp, nogenerate = TRUE)
  same(names(r), c("id", "sex", "w", "bp"))
  same(r$w, c(60, NA, 80, NA))
})

test("merge_data: many-to-one, one-to-many and key checks", {
  sites <- data.frame(site = c("A", "B"), town = c("x", "y"))
  patients <- data.frame(site = c("B", "A", "B"), p = 1:3)
  r <- quiet(patients, sites, by = site, type = "m:1")
  same(r$town, c("y", "x", "y"))
  r <- quiet(sites, patients, by = site, type = "1:m")
  same(r$p, c(2L, 1L, 3L))
  expect_error_like(quiet(patients, sites, by = site), "uniquely")
  expect_error_like(quiet(sites, patients, by = site, type = "m:1"),
                    "uniquely")
  expect_error_like(quiet(people, visits, by = id, type = "m:m"), "m:m")
  expect_error_like(quiet(people, data.frame(id = "1"), by = id), "type")
  expect_error_like(quiet(people, visits, by = id, replace = TRUE), "update")
  expect_error_like(quiet(people, visits, by = id, assert = "match"),
                    "assert")
  r <- quiet(people, visits, by = id)
  expect_error_like(quiet(r, visits, by = id), "_merge")
})

test("merge_data: two keys, factors and the report", {
  a <- data.frame(k = c(1, 1), j = factor(c("u", "v")))
  b <- data.frame(k = c(1, 1), j = c("v", "w"), n = c(5, 6))
  r <- quiet(a, b, by = c(k, j))
  same(as.character(r$j), c("u", "v", "w"))
  same(r$n, c(NA, 5, 6))
  said <- paste(capture.output(
    invisible(merge_data(people, visits, by = id)), type = "message"),
    collapse = " ")
  stopifnot(grepl("not matched", said), grepl("matched", said))
  stopifnot(!length(capture.output(
    invisible(merge_data(people, visits, by = id, report = FALSE)),
    type = "message")))
})

test("append_data: stacks rows and columns", {
  a <- data.frame(x = 1:2, f = factor(c("a", "b")))
  b <- data.frame(x = 3.5, f = "c", y = "new")
  r <- append_data(a, b, generate = "source")
  same(r$x, c(1, 2, 3.5))
  same(as.character(r$f), c("a", "b", "c"))
  same(r$y, c(NA, NA, "new"))
  same(r$source, c(0L, 0L, 1L))
  same(names(append_data(a, b, keep = x)), "x")
  expect_error_like(append_data(a, data.frame(x = "1")), "force")
  r <- suppressWarnings(append_data(a, data.frame(x = "1"), force = TRUE))
  same(r$x, c(1L, 2L, NA))
  days <- append_data(data.frame(d = as.Date("2026-01-01")),
                      data.frame(d = as.Date("2026-01-02")))
  same(format(days$d), c("2026-01-01", "2026-01-02"))
})

# collapse ---------------------------------------------------------------------

test("collapse_data: statistics by group, sorted", {
  r <- collapse_data(dplyr::group_by(d, g), m = mean(x), s = sum(x), n = count(x), md = median(x),
                     f = first(x), l = last(x), fnm = firstnm(y),
                     lnm = lastnm(y), q = p25(x))
  same(r$g, c("a", "b"))
  stopifnot(near(r$m, c(1.5, 6)), near(r$md, c(1.5, 4)), near(r$q, c(1, 4)))
  same(r$s, c(3, 18))
  same(r$n, c(2L, 3L))
  same(r$f, c(1, 4))
  same(r$l, c(NA, 10))
  same(r$fnm, c(2, 1))
  same(r$lnm, c(2, 5))
})

test("collapse_data: defaults, casewise, percent and errors", {
  r <- collapse_data(d, x, y)
  stopifnot(near(r$x, 4.2), near(r$y, 2.75), nrow(r) == 1L)
  stopifnot(near(collapse_data(d, x, y, cw = TRUE)$x,
                 mean(c(1, 4, 4, 10))))
  r <- collapse_data(dplyr::group_by(d, g), p = percent(x), se = semean(x), q = iqr(x))
  stopifnot(near(r$p, c(40, 60)), near(r$se[1], sd(c(1, 2)) / sqrt(2)))
  none <- data.frame(x = NA_real_)
  r <- collapse_data(none, s = sum(x), m = mean(x), h = max(x))
  same(r$s, 0)
  stopifnot(is.na(r$m), is.na(r$h))
  if (requireNamespace("dplyr", quietly = TRUE)) {
    r <- collapse_data(dplyr::group_by(mtcars, am), mpg)
    stopifnot(near(r$mpg, as.vector(tapply(mtcars$mpg, mtcars$am, mean))),
              !inherits(r, "grouped_df"))
  }
  expect_error_like(collapse_data(d, x * 2), "name")
  expect_error_like(collapse_data(d, m = x), "one value")
  expect_error_like(collapse_data(dplyr::group_by(d, g), g = count(x)), "twice")
})

# reshape ----------------------------------------------------------------------

wide <- data.frame(id = c(2, 1), sex = c("f", "m"),
                   inc80 = c(5, 1), inc81 = c(6, 2),
                   ue80 = c(0, 1), ue81 = c(1, 0))

test("reshape_long and reshape_wide", {
  long <- reshape_long(wide, c("inc", "ue"), i = id, j = "year")
  same(names(long), c("id", "year", "sex", "inc", "ue"))
  same(long$id, c(1, 1, 2, 2))
  same(long$year, c(80, 81, 80, 81))
  same(long$inc, c(1, 2, 5, 6))
  back <- reshape_wide(long, c("inc", "ue"), i = id, j = year)
  same(names(back), c("id", "inc80", "ue80", "inc81", "ue81", "sex"))
  same(back$inc81, c(2, 6))
  same(back$sex, c("m", "f"))
})

test("reshape: gaps, string j, @ and errors", {
  gaps <- data.frame(id = 1, a1 = 1, b2 = 2)
  long <- reshape_long(gaps, c("a", "b"), i = id)
  same(long$a, c(1, NA))
  same(long$b, c(NA, 2))
  named <- data.frame(id = 1, incm = 3, incf = 4)
  long <- reshape_long(named, "inc", i = id, j = "who", string = TRUE)
  same(long$who, c("f", "m"))
  at <- data.frame(id = 1, x1r = 3, x2r = 4)
  long <- reshape_long(at, "x@r", i = id)
  same(long$xr, c(3, 4))
  same(names(reshape_wide(long, "x@r", i = id, j = j)),
       c("id", "x1r", "x2r"))
  expect_error_like(reshape_long(named, "inc", i = id), "string")
  expect_error_like(reshape_long(wide, "zz", i = id), "zz")
  expect_error_like(reshape_long(rbind(wide, wide), "inc", i = id),
                    "uniquely")
  long <- reshape_long(wide, c("inc", "ue"), i = id, j = "year")
  long$sex[1] <- "x"
  expect_error_like(reshape_wide(long, c("inc", "ue"), i = id, j = year),
                    "constant")
  expect_error_like(reshape_wide(rbind(long, long), "inc", i = id, j = year),
                    "unique")
})

# found by probing -------------------------------------------------------------

test("summ detail with fewer than four values", {
  v <- summ(data.frame(x = c(2, 1)), x, detail = TRUE)$table
  same(unlist(v[paste0("smallest", 1:4)], use.names = FALSE), c(1, 2, NA, NA))
  same(unlist(v[paste0("largest", 4:1)], use.names = FALSE), c(NA, NA, 1, 2))
  fits(summ(data.frame(x = 1), detail = TRUE))
})

test("merging two empty data sets", {
  empty <- data.frame(id = integer())
  same(nrow(quiet(empty, empty, by = id)), 0L)
})

test("duplicates with invalid bytes", {
  bad <- data.frame(s = c("a\xff", "a\xff", "b"))
  same(duplicates(bad, action = "tag", generate = "t")$t, c(1L, 1L, 0L))
})

test("time differences in different units are not mixed", {
  a <- data.frame(x = as.difftime(1, units = "days"))
  b <- data.frame(x = as.difftime(2, units = "hours"))
  expect_error_like(append_data(a, b), "different")
  same(append_data(a, a)$x, as.difftime(c(1, 1), units = "days"))
})

test("a report on grouped data without rows says so", {
  if (requireNamespace("dplyr", quietly = TRUE)) {
    x <- summ(dplyr::group_by(mtcars[0, ], am), mpg)
    stopifnot(has(shown(x), "no observations"))
  }
})

finish()
