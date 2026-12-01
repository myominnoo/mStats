# A small test runner on base R, shared by the newer test files.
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
near <- function(a, b) isTRUE(all.equal(a, b, check.attributes = FALSE))
same <- function(a, b) {
  if (!identical(a, b)) {
    stop("got ", paste(deparse(a), collapse = ""), ", wanted ",
         paste(deparse(b), collapse = ""))
  }
}
# every printed line fits the console, at 80 and 40 columns
fits <- function(x) {
  for (width in c(80, 40)) {
    old <- options(width = width)
    out <- shown(x)
    options(old)
    wide <- out[nchar(out, type = "width") > width]
    if (length(wide)) stop("wider than ", width, ": ", wide[1])
  }
}

finish <- function() {
  cat("\n", passed, " passed, ", length(failures), " failed\n", sep = "")
  if (length(failures)) {
    stop("failed tests: ", paste(failures, collapse = "; "), call. = FALSE)
  }
}
