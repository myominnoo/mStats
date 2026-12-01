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

typed <- data.frame(
  dbl = c(1.5, 2, NA),
  int = 1:3,
  lgl = c(TRUE, FALSE, NA),
  chr = c("a", "café", NA),
  empty = NA_character_,
  fct = factor(c("x", "y", "z")),
  day = as.Date("2026-01-01") + 0:2,
  time = as.POSIXct("2026-01-01 10:00:00", tz = "UTC") + 0:2
)

labelled <- data.frame(sex = c(1, 2, 1), age = c(30, 40, 50))
attr(labelled, "label") <- "Study cohort"
attr(labelled$sex, "label") <- "Sex of participant"
attr(labelled$sex, "labels") <- c(male = 1, female = 2)

long <- data.frame(a_very_long_variable_name = 1, abcdefghij = 2)

test("counts match nrow and ncol", {
  x <- describe(mtcars)
  stopifnot(inherits(x, "mstats_describe"),
            identical(x$n, nrow(mtcars)), identical(x$k, ncol(mtcars)))
})

test("variable table has one row per variable in order", {
  v <- describe(mtcars)$variables
  stopifnot(identical(names(v),
              c("position", "name", "type", "value_labels", "label")),
            identical(v$name, names(mtcars)),
            identical(v$position, seq_along(mtcars)))
})

test("storage types, with string width in bytes", {
  v <- describe(typed)$variables
  stopifnot(identical(v$type, c("double", "int", "logical", "str5", "str1",
                                "factor", "date", "datetime")))
})

test("dataset and variable labels", {
  x <- describe(labelled)
  stopifnot(identical(x$label, "Study cohort"),
            identical(x$variables$label, c("Sex of participant", "")))
})

test("value labels are not mistaken for a variable label", {
  d <- data.frame(sex = c(1, 2))
  attr(d$sex, "labels") <- c(male = 1)
  stopifnot(identical(describe(d)$variables$label, ""))
})

test("value label counts", {
  stopifnot(identical(describe(labelled)$variables$value_labels,
                      c(2L, NA_integer_)),
            identical(describe(typed, fct)$variables$value_labels, 3L))
})

test("variable list keeps requested order and original positions", {
  x <- describe(mtcars, wt, "mpg")
  stopifnot(identical(x$variables$name, c("wt", "mpg")),
            identical(x$variables$position, c(6L, 1L)),
            identical(x$k, ncol(mtcars)))
})

test("variables named like options can be selected", {
  d <- data.frame(short = 1, simple = 2)
  stopifnot(identical(describe(d, simple)$variables$name, "simple"))
})

test("dots forwarded from another function", {
  f <- function(...) describe(mtcars, ...)
  stopifnot(identical(f(mpg, cyl)$variables$name, c("mpg", "cyl")))
})

test("works at the end of a pipe", {
  stopifnot(identical((mtcars |> describe(mpg))$variables$name, "mpg"))
})

test("unknown variable is named in the error", {
  expect_error_like(describe(mtcars, mpgg), "mpgg")
})

test("tidyselect helpers, ranges and external vectors", {
  wanted <- c("cyl", "hp")
  stopifnot(
    identical(describe(mtcars, starts_with("d"))$variables$name,
              c("disp", "drat")),
    identical(describe(mtcars, mpg:disp)$variables$name,
              c("mpg", "cyl", "disp")),
    identical(describe(mtcars, all_of(wanted))$variables$name, wanted))
})

test("result converts to a data frame", {
  x <- describe(mtcars)
  stopifnot(identical(as.data.frame(x), x$variables))
})

test("misspelled option is rejected", {
  expect_error_like(describe(mtcars, shrt = TRUE), "unknown argument 'shrt'")
})

test("arithmetic is not a selection", {
  expect_error_like(describe(mtcars, mpg + 1), "mpg")
})

test("input must be a data frame", {
  expect_error_like(describe(1:3), "data frame")
})

test("options must be TRUE or FALSE", {
  expect_error_like(describe(mtcars, short = NA), "'short' must be TRUE or FALSE")
  expect_error_like(describe(mtcars, numbers = "yes"),
                    "'numbers' must be TRUE or FALSE")
})

test("simple cannot be combined with other options", {
  expect_error_like(describe(mtcars, simple = TRUE, short = TRUE), "simple")
  expect_error_like(describe(mtcars, simple = TRUE, numbers = TRUE), "simple")
})

test("numbers cannot be combined with fullnames", {
  expect_error_like(describe(mtcars, numbers = TRUE, fullnames = TRUE),
                    "numbers")
})

test("zero rows and zero columns", {
  none <- describe(mtcars[0, 0])
  stopifnot(identical(none$n, 0L), identical(none$k, 0L),
            nrow(none$variables) == 0L)
  stopifnot(has(shown(none), "Observations:"))
  norows <- describe(data.frame(a = character()))
  stopifnot(identical(norows$variables$type, "str1"))
})

test("printed header and table", {
  out <- shown(describe(labelled))
  stopifnot(has(out, "Observations: "), has(out, "Variables: "),
            has(out, "Study cohort"), has(out, "Storage"),
            has(out, "Variable label"), has(out, "Sex of participant"))
})

test("large counts use thousands separators", {
  out <- shown(describe(data.frame(a = seq_len(1234567))))
  stopifnot(has(out, "1,234,567"))
})

test("short prints only the header", {
  out <- shown(describe(mtcars, short = TRUE))
  stopifnot(has(out, "Observations:"), !has(out, "mpg"), !has(out, "Storage"))
})

test("simple prints only names", {
  out <- shown(describe(mtcars, simple = TRUE))
  words <- scan(text = out, what = "", quiet = TRUE)
  stopifnot(setequal(words, names(mtcars)), length(words) == ncol(mtcars))
})

test("variable list prints the table without the dataset header", {
  out <- shown(describe(mtcars, mpg))
  stopifnot(has(out, "mpg"), !has(out, "Observations:"), !has(out, "cyl"))
})

test("long names are abbreviated to 15 characters", {
  out <- shown(describe(long))
  stopifnot(has(out, "a_very_long_v~e"),
            !has(out, "a_very_long_variable_name"), has(out, "abcdefghij"))
})

test("fullnames shows whole names", {
  stopifnot(has(shown(describe(long, fullnames = TRUE)),
                "a_very_long_variable_name"))
})

test("numbers shows positions and abbreviates to 8 characters", {
  out <- shown(describe(long, numbers = TRUE))
  stopifnot(has(out, "1. "), has(out, "2. "), has(out, "abcdef~j"))
})

test("long labels wrap within the console width", {
  d <- data.frame(a = 1)
  attr(d$a, "label") <- paste(rep("word", 60), collapse = " ")
  out <- shown(describe(d))
  words <- sum(lengths(regmatches(out, gregexpr("word", out))))
  stopifnot(all(nchar(out, type = "width") <= 80), words == 60L)
})

test("wide characters wrap by display width without losing any", {
  d <- data.frame(a = 1)
  attr(d$a, "label") <- strrep("漢", 60)
  out <- shown(describe(d))
  kept <- sum(lengths(regmatches(out, gregexpr("漢", out))))
  stopifnot(all(nchar(out, type = "width") <= 80), kept == 60L)
})

test("every printed line fits an 80 column console", {
  for (x in list(describe(typed), describe(mtcars, simple = TRUE),
                 describe(long, fullnames = TRUE))) {
    stopifnot(all(nchar(shown(x), type = "width") <= 80))
  }
})

test("print returns its input invisibly", {
  x <- describe(mtcars)
  capture.output(r <- withVisible(print(x)))
  stopifnot(!r$visible, identical(r$value, x))
})

cat("\n", passed, " passed, ", length(failures), " failed\n", sep = "")
if (length(failures)) {
  stop("failed tests: ", paste(failures, collapse = "; "))
}
