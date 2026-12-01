# describe: modelled on Stata's `describe` for data in memory.
#
# describe() only collects facts and returns them; print.mstats_describe() only
# lays them out. Display options travel with the object, so printing it again
# gives the same report.

describe <- function(data, ..., short = FALSE, simple = FALSE,
                     numbers = FALSE, fullnames = FALSE) {
  check_data(data)
  options <- list(short = short, simple = simple,
                  numbers = numbers, fullnames = fullnames)
  check_describe_options(options)
  selected <- select_columns(data, ...)
  positions <- if (is.null(selected)) seq_along(data) else selected
  columns <- lapply(positions, function(i) data[[i]])

  variables <- data.frame(
    position = positions,
    name = names(data)[positions],
    type = vapply(columns, storage_type, character(1)),
    value_labels = vapply(columns, count_value_labels, integer(1)),
    label = vapply(columns, text_label, character(1))
  )

  structure(
    list(n = nrow(data), k = ncol(data), label = text_label(data),
         variables = variables, varlist = !is.null(selected),
         options = options),
    class = "mstats_describe"
  )
}

print.mstats_describe <- function(x, ...) {
  width <- getOption("width")
  if (x$options$simple) {
    cat(name_columns(x$variables$name, width), sep = "\n")
    return(invisible(x))
  }
  # As in Stata, asking for particular variables leaves out the dataset header.
  if (!x$varlist || x$options$short) cat(header_lines(x, width), sep = "\n")
  if (!x$options$short) {
    cat(variable_lines(x$variables, x$options, width), sep = "\n")
  }
  invisible(x)
}

as.data.frame.mstats_describe <- function(x, row.names = NULL,
                                          optional = FALSE, ...) {
  x$variables
}

# collecting -------------------------------------------------------------------

check_describe_options <- function(options) {
  check_flags(options)
  if (options$simple &&
      (options$short || options$numbers || options$fullnames)) {
    stop("'simple' cannot be combined with other options", call. = FALSE)
  }
  if (options$numbers && options$fullnames) {
    stop("'numbers' cannot be combined with 'fullnames'", call. = FALSE)
  }
}

count_value_labels <- function(x) {
  if (is.factor(x)) return(nlevels(x))
  labels <- attr(x, "labels", exact = TRUE)
  if (is.null(labels)) NA_integer_ else length(labels)
}

# printing ---------------------------------------------------------------------

header_lines <- function(x, width) {
  counts <- format(c(x$n, x$k), big.mark = ",", trim = TRUE,
                   scientific = FALSE)
  counts <- formatC(counts, width = max(nchar(counts)))
  c("Contains data",
    paste0(" Observations: ", counts[1]),
    paste0("    Variables: ", counts[2]),
    if (nzchar(x$label)) wrap_text(paste("Label:", x$label), width))
}

variable_lines <- function(variables, options, width) {
  names <- variables$name
  if (options$numbers) {
    number <- format(paste0(variables$position, "."), justify = "right")
    names <- paste(number, abbreviate_name(names, 8L))
  } else if (!options$fullnames) {
    names <- abbreviate_name(names, 15L)
  }
  values <- ifelse(is.na(variables$value_labels), "",
                   as.character(variables$value_labels))

  columns <- list(c("Variable", "name", names),
                  c("Storage", "type", variables$type),
                  c("Value", "labels", values))
  columns <- lapply(columns, pad)
  left <- paste0(columns[[1]], "  ", columns[[2]], "  ", columns[[3]], "  ")
  labels <- c("", "Variable label", variables$label)
  rows <- Map(beside, left, labels, width)

  rule <- strrep("-", width)
  heading <- 1:2
  c(rule, unlist(rows[heading]), rule, unlist(rows[-heading]), rule)
}

# Names laid out down the columns.
name_columns <- function(names, width) {
  if (!length(names)) return(character())
  cells <- pad(names)
  per_row <- max(1L, (width + 2L) %/% (text_width(cells[1]) + 2L))
  rows <- ceiling(length(cells) / per_row)
  row <- rep_len(seq_len(rows), length(cells))
  trimws(vapply(split(cells, row), paste, character(1), collapse = "  "),
         "right")
}
