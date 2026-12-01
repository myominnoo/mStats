library(mStats)
options(width = 80)

failures <- character()
passed <- 0L

test <- function(name, code) {
  result <- tryCatch({
    force(code)
    NULL
  }, error = function(e) conditionMessage(e))
  if (is.null(result)) {
    passed <<- passed + 1L
    cat("ok   ", name, "\n", sep = "")
  } else {
    failures <<- c(failures, name)
    cat("FAIL ", name, ": ", result, "\n", sep = "")
  }
}

expect_error_like <- function(code, pattern) {
  message <- tryCatch({
    force(code)
    NULL
  }, error = function(e) conditionMessage(e))
  if (is.null(message)) stop("expected an error matching '", pattern, "'")
  if (!grepl(pattern, message)) {
    stop("error '", message, "' does not match '", pattern, "'")
  }
}

shown <- function(x) capture.output(print(x))
has <- function(lines, text) any(grepl(text, lines, fixed = TRUE))
one <- function(x, ...) codebook(data.frame(x = x), ...)$variables
near <- function(a, b) isTRUE(all.equal(a, b))

people <- data.frame(
  id = sprintf("P%02d", 1:12),
  age = c(21, 25, 25, 31, 34, 38, 41, 47, 52, 58, 63, NA),
  sex = rep(c(1, 2), 6),
  smoker = rep(c(TRUE, FALSE, FALSE), 4),
  group = factor(rep(c("control", "case"), each = 6),
                 levels = c("control", "case")),
  visit = as.Date("2026-01-01") + 0:11
)
attr(people, "label") <- "Clinic sample"
attr(people$age, "label") <- "Age in years"
attr(people$sex, "label") <- "Sex"
attr(people$sex, "labels") <- c(male = 1, female = 2)

test("one summary row per variable", {
  x <- codebook(people)
  stopifnot(inherits(x, "mstats_codebook"),
            identical(x$variables$name, names(people)),
            identical(x$n, nrow(people)), identical(x$k, ncol(people)),
            identical(x$label, "Clinic sample"))
})

test("kinds follow the number of unique values", {
  v <- codebook(people)$variables
  stopifnot(identical(v$kind, c("examples", "continuous", "tabulation",
                                "tabulation", "tabulation", "date")))
})

test("tabulate sets the categorical threshold, default 9", {
  stopifnot(one(1:9)$kind == "tabulation", one(1:10)$kind == "continuous",
            one(1:10, tabulate = 10)$kind == "tabulation",
            one(c(1:9, NA))$kind == "tabulation")
})

test("counts of observations, missing and unique values", {
  v <- one(c(5, 5, 6, NA, NA))
  stopifnot(identical(v$obs, 3L), identical(v$missing, 2L),
            identical(v$unique, 2L))
})

test("empty strings count as missing, as in Stata", {
  v <- one(c("a", "", NA, "a"))
  stopifnot(identical(v$missing, 2L), identical(v$unique, 1L))
})

# Hand-computed with Stata's percentile rule: average the two neighbours when
# n * p is a whole number, otherwise take the next observation up.
test("percentiles use Stata's definition", {
  v <- one(1:10)
  stopifnot(near(c(v$p10, v$p25, v$p50, v$p75, v$p90),
                 c(1.5, 3, 5.5, 8, 9.5)))
})

test("mean, standard deviation and range", {
  v <- one(c(2, 4, 4, 4, 5, 5, 7, 9, NA), tabulate = 0)
  stopifnot(near(v$mean, 5), near(v$sd, sqrt(32 / 7)),
            near(v$min, 2), near(v$max, 9))
})

test("units are the largest power of ten dividing every value", {
  stopifnot(near(one(c(10, 20, 150))$units, 10),
            near(one(c(1, 2, 3))$units, 1),
            near(one(c(1.5, 2.25))$units, 0.01),
            near(one(c(0.1, 0.2, 0.3))$units, 0.1),
            near(one(c(0, 0))$units, 1),
            near(one(c(123456789012, 5))$units, 1),
            is.na(one(c(pi, 1))$units))
})

test("infinite values do not break the report", {
  x <- codebook(data.frame(x = c(1:20, Inf)))
  stopifnot(is.infinite(x$variables$max), near(x$variables$units, 1))
  stopifnot(has(shown(x), "Inf"))
})

test("tabulation lists values, labels, counts and missing", {
  d <- data.frame(s = c(2, 1, 2, NA))
  attr(d$s, "labels") <- c(male = 1, female = 2)
  t <- codebook(d)$values
  stopifnot(identical(names(t), c("name", "value", "label", "freq")),
            identical(t$value, c("1", "2", ".")),
            identical(t$label, c("male", "female", "")),
            identical(t$freq, c(1L, 2L, 1L)))
})

test("factors tabulate codes with their level names", {
  t <- codebook(people, group)$values
  stopifnot(identical(t$value, c("1", "2")),
            identical(t$label, c("control", "case")),
            identical(t$freq, c(6L, 6L)))
})

test("many unique strings give four examples without counts", {
  t <- codebook(data.frame(s = sprintf("v%02d", 1:20)))$values
  stopifnot(identical(t$value, c("v04", "v08", "v12", "v16")),
            all(is.na(t$freq)))
})

test("all missing, zero rows and zero columns", {
  v <- one(c(NA_real_, NA))
  stopifnot(identical(v$obs, 0L), identical(v$unique, 0L), is.na(v$mean),
            is.na(v$min))
  stopifnot(nrow(codebook(mtcars[0, ])$variables) == ncol(mtcars))
  invisible(shown(codebook(mtcars[0, ])))
  invisible(shown(codebook(data.frame(a = NA_character_))))
  stopifnot(nrow(codebook(mtcars[, 0])$variables) == 0L)
  invisible(shown(codebook(mtcars[, 0], compact = TRUE)))
})

test("dates report a range", {
  v <- codebook(people, visit)$variables
  stopifnot(identical(v$first, "2026-01-01"), identical(v$last, "2026-01-12"),
            is.na(v$mean))
})

test("unsupported column types are listed without failing", {
  d <- data.frame(id = 1:2)
  d$l <- list(1:2, 3)
  d$m <- matrix(1:4, 2)
  x <- codebook(d)
  stopifnot(identical(x$variables$kind[2:3], c("other", "other")))
  invisible(shown(x))
})

test("tidyselect helpers choose variables", {
  stopifnot(identical(codebook(mtcars, starts_with("d"))$variables$name,
                      c("disp", "drat")),
            identical(codebook(mtcars, wt, "mpg")$variables$name,
                      c("wt", "mpg")),
            identical(ncol(mtcars) - 1L,
                      nrow(codebook(mtcars, -mpg)$variables)))
  wanted <- c("cyl", "hp")
  stopifnot(identical(codebook(mtcars, all_of(wanted))$variables$name, wanted))
})

test("unknown variables, options and inputs are rejected", {
  expect_error_like(codebook(mtcars, mpgg), "mpgg")
  expect_error_like(codebook(mtcars, compat = TRUE), "unknown argument 'compat'")
  expect_error_like(codebook(1:3), "data frame")
  expect_error_like(codebook(mtcars, tabulate = -1), "tabulate")
  expect_error_like(codebook(mtcars, tabulate = 1.5), "tabulate")
  expect_error_like(codebook(mtcars, header = NA), "'header' must be")
  expect_error_like(codebook(mtcars, compact = TRUE, problems = TRUE),
                    "compact")
  expect_error_like(codebook(mtcars, compact = TRUE, header = TRUE), "compact")
})

test("detailed report shows each section", {
  out <- shown(codebook(people))
  for (text in c("Age in years", "Type: ", "Range: [21,63]", "Units: 1",
                 "Unique values: ", "Missing: 1/12", "Mean: ", "Std. dev.: ",
                 "Percentiles:", "Tabulation:", "female", "Examples:",
                 "2026-01-12")) {
    if (!has(out, text)) stop("missing from report: ", text)
  }
  stopifnot(!has(out, "Clinic sample"))
})

test("header adds the dataset summary", {
  out <- shown(codebook(people, age, header = TRUE))
  stopifnot(has(out, "Dataset: people"), has(out, "Clinic sample"),
            has(out, "Observations: 12"), has(out, "Variables: 6"))
})

test("piped data is named without printing the whole object", {
  out <- shown(mtcars |> head() |> codebook(mpg, header = TRUE))
  stopifnot(all(nchar(out) <= 80), sum(grepl("Dataset:", out)) == 1L)
})

test("compact prints one line per variable", {
  out <- shown(codebook(mtcars, compact = TRUE))
  stopifnot(has(out, "Obs"), has(out, "Unique"), has(out, "Mean"),
            length(grep("^mpg ", out)) == 1L,
            length(out) <= ncol(mtcars) + 5L)
  row <- strsplit(grep("^mpg ", out, value = TRUE), " +")[[1]]
  stopifnot(identical(row[2:6], c("32", "25", "20.09062", "10.4", "33.9")))
})

test("problems lists variables by problem", {
  d <- data.frame(constant = 1, empty = NA, partly = c(1, 2),
                  lead = c(" a", "b"), embedded = c("a b", "c"),
                  clean = c("x", "y"),
                  day = as.Date("2026-01-01") + c(0, 0.5))
  attr(d$partly, "labels") <- c(one = 1)
  p <- codebook(d, problems = TRUE)$problems
  found <- function(problem) p$name[p$problem == problem]
  stopifnot(identical(found("constant or all missing"), c("constant", "empty")),
            identical(found("incompletely value-labelled"), "partly"),
            identical(found("leading or trailing blanks"), "lead"),
            identical(found("embedded blanks"), "embedded"),
            identical(found("non-integer dates"), "day"))
  stopifnot(has(shown(codebook(d, problems = TRUE)), "embedded blanks"))
  clean <- codebook(data.frame(a = 1:2), problems = TRUE)
  stopifnot(nrow(clean$problems) == 0L, has(shown(clean), "No problems"))
})

test("summary converts to a data frame", {
  x <- codebook(mtcars)
  stopifnot(identical(as.data.frame(x), x$variables))
})

test("nothing printed is wider than the console", {
  d <- people
  attr(d$age, "label") <- paste(rep("long label", 30), collapse = " ")
  d$a_very_long_variable_name_indeed_yes <- paste(strrep("z", 200), 1:12)
  attr(d$sex, "labels") <- setNames(c(1, 2), c(strrep("m", 150), "f"))
  for (width in c(80, 40)) {
    old <- options(width = width)
    outputs <- list(shown(codebook(d, header = TRUE)),
                    shown(codebook(d, compact = TRUE)),
                    shown(codebook(d, problems = TRUE)))
    options(old)
    for (out in outputs) stopifnot(all(nchar(out, type = "width") <= width))
  }
})

test("text with invalid bytes is reported, not fatal", {
  d <- data.frame(s = c("a\xff", "b", "b"))
  x <- codebook(d)
  stopifnot(identical(x$variables$obs, 3L), identical(x$variables$unique, 2L),
            identical(x$values$value, c("a<ff>", "b")))
  invisible(shown(x))
  invisible(shown(codebook(d, compact = TRUE)))
  invisible(shown(codebook(d, problems = TRUE)))
})

test("values carry no thousands separators, so ranges stay readable", {
  out <- shown(codebook(data.frame(id = 2147483000 + 0:9)))
  stopifnot(has(out, "Range: [2147483000,2147483009]"))
})

test("units agree between a short and a long column", {
  stopifnot(near(one(c(rep(10, 5000), 2.5))$units, 0.1),
            near(one(rep(c(20, 40), 5000))$units, 10))
})

test("print returns its input invisibly", {
  x <- codebook(mtcars)
  capture.output(r <- withVisible(print(x)))
  stopifnot(!r$visible, identical(r$value, x))
})

if (requireNamespace("dplyr", quietly = TRUE) &&
    requireNamespace("tibble", quietly = TRUE)) {
  test("works with tibbles and dplyr verbs", {
    x <- mtcars |>
      tibble::as_tibble() |>
      dplyr::filter(cyl == 4) |>
      codebook(mpg)
    stopifnot(identical(x$n, 11L))
    tidy <- tibble::as_tibble(codebook(mtcars))
    stopifnot(nrow(dplyr::filter(tidy, unique <= 3)) == 4L)
  })

  test("grouped data is reported group by group", {
    x <- mtcars |> dplyr::group_by(am) |> codebook(mpg, am, cyl)
    v <- x$variables
    stopifnot(identical(names(v)[1:2], c("am", "name")),
              identical(v$name, c("mpg", "cyl", "mpg", "cyl")),
              identical(v$am, c(0, 0, 1, 1)),
              identical(v$obs, c(19L, 19L, 13L, 13L)),
              near(v$mean[c(1, 3)], as.vector(tapply(mtcars$mpg, mtcars$am, mean))),
              identical(names(x$values)[1], "am"))
    out <- shown(x)
    stopifnot(has(out, "-> am = 0"), has(out, "-> am = 1"))
    invisible(shown(mtcars |> dplyr::group_by(am) |> codebook(compact = TRUE)))
    invisible(shown(mtcars |> dplyr::group_by(am) |> codebook(problems = TRUE)))
  })

  test("a grouping column may share a name with a summary column", {
    d <- data.frame(name = c("a", "b"), v = 1:2)
    x <- d |> dplyr::group_by(name) |> codebook()
    stopifnot(!anyDuplicated(names(x$variables)),
              !anyDuplicated(names(x$values)))
  })
} else {
  cat("SKIP dplyr tests: dplyr or tibble not installed\n")
}

cat("\n", passed, " passed, ", length(failures), " failed\n", sep = "")
if (length(failures)) {
  stop("failed tests: ", paste(failures, collapse = "; "))
}
