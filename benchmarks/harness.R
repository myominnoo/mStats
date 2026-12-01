# Records comparisons. The pass rules are fixed here, before any case runs:
#   stata   a value printed in Stata's documentation: must agree to the last
#           printed digit (difference at most half a unit of that digit)
#   nist    a NIST certified value: agreement to at least `digits` significant
#           digits (log relative error), 9 unless a case states otherwise
#   package another R package or base R: relative difference at most 1e-6,
#           unless a case states otherwise

bench <- new.env()
bench$rows <- list()
bench$context <- list(id = "", command = "", source = "")

block <- function(id, command, source, code) {
  bench$context <- list(id = id, command = command, source = source)
  tryCatch(
    force(code),
    error = function(e) {
      record("error", "run", "", conditionMessage(e), FALSE)
    })
  invisible()
}

record <- function(kind, quantity, expected, actual, pass) {
  bench$rows[[length(bench$rows) + 1L]] <- data.frame(
    id = bench$context$id, command = bench$context$command,
    kind = kind, source = bench$context$source, quantity = quantity,
    expected = as.character(expected), actual = as.character(actual),
    pass = isTRUE(pass))
}

# half a unit in the last digit of a number written as text
half_unit <- function(text) {
  text <- gsub("[, ]", "", text)
  mantissa <- sub("[eE].*$", "", text)
  exponent <- if (grepl("[eE]", text)) {
    as.numeric(sub("^.*[eE]", "", text))
  } else 0
  decimals <- if (grepl(".", mantissa, fixed = TRUE)) {
    nchar(sub("^[^.]*[.]", "", mantissa))
  } else 0
  0.5 * 10^(exponent - decimals)
}

# stata("label", "printed value", computed, ...) in name = c(text, value) pairs
stata <- function(quantity, printed, actual) {
  if (length(actual) != length(printed)) {
    record("stata", quantity, paste(printed, collapse = " "),
           paste("got", length(actual), "values"), FALSE)
    return(invisible())
  }
  for (i in seq_along(printed)) {
    value <- as.numeric(gsub("[, ]", "", printed[i]))
    got <- as.numeric(actual[i])
    pass <- is.finite(got) &&
      abs(got - value) <= half_unit(printed[i]) * (1 + 1e-6)
    label <- if (length(printed) > 1L) paste0(quantity, " [", i, "]") else {
      quantity
    }
    record("stata", label, printed[i], format(got, digits = 12), pass)
  }
}

# exact agreement, for text and counts
same_as <- function(quantity, expected, actual, kind = "stata") {
  record(kind, quantity, paste(expected, collapse = " "),
         paste(actual, collapse = " "),
         identical(as.character(expected), as.character(actual)))
}

certified <- function(quantity, expected, actual, digits = 9) {
  for (i in seq_along(expected)) {
    e <- expected[i]
    a <- actual[i]
    error <- if (e == 0) abs(a) else abs((a - e) / e)
    agreement <- if (error == 0) 15 else min(15, -log10(error))
    record("nist", if (length(expected) > 1L) {
      paste0(quantity, " [", i, "]")
    } else quantity, format(e, digits = 15),
    paste0(format(a, digits = 15), " (", format(round(agreement, 1)),
           " digits, need ", digits, ")"),
    is.finite(agreement) && agreement >= digits)
  }
}

against <- function(quantity, reference, actual, tolerance = 1e-6) {
  reference <- as.numeric(reference)
  actual <- as.numeric(actual)
  if (length(reference) != length(actual)) {
    record("package", quantity, length(reference), length(actual), FALSE)
    return(invisible())
  }
  difference <- ifelse(reference == actual, 0,
                       abs(actual - reference) / pmax(abs(reference), 1e-8))
  worst <- if (anyNA(difference)) {
    if (identical(is.na(reference), is.na(actual))) {
      max(c(0, difference), na.rm = TRUE)
    } else Inf
  } else max(c(0, difference))
  record("package", quantity,
         paste(length(reference), "values within", format(tolerance)),
         paste("largest relative difference", format(worst, digits = 3)),
         worst <= tolerance)
}

# Stata's default storage type for generated variables is float
single <- function(x) {
  readBin(writeBin(as.numeric(x), raw(), size = 4), "numeric", length(x),
          size = 4)
}

# data -------------------------------------------------------------------------

stata_data <- function(name) {
  as.data.frame(haven::read_dta(
    file.path("benchmarks", "cache", "data", "stata", paste0(name, ".dta"))))
}

nist_lines <- function(name) {
  readLines(file.path("benchmarks", "cache", "data", "nist",
                      paste0(name, ".dat")))
}

results <- function() do.call(rbind, bench$rows)
