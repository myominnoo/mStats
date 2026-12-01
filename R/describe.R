# describe: modelled on Stata's `describe` for data in memory.
#
# describe() only collects facts and returns them; print.mstats_describe() only
# lays them out. Display options travel with the object, so printing it again
# gives the same report.

describe <- function(data, ..., short = FALSE, simple = FALSE,
                     numbers = FALSE, fullnames = FALSE) {
  if (!is.data.frame(data)) stop("`data` must be a data frame", call. = FALSE)
  options <- list(short = short, simple = simple,
                  numbers = numbers, fullnames = fullnames)
  check_describe_options(options)
  selected <- select_variables(as.list(substitute(list(...)))[-1], names(data))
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

# collecting -------------------------------------------------------------------

check_describe_options <- function(options) {
  for (name in names(options)) {
    value <- options[[name]]
    if (!isTRUE(value) && !isFALSE(value)) {
      stop("'", name, "' must be TRUE or FALSE", call. = FALSE)
    }
  }
  if (options$simple &&
      (options$short || options$numbers || options$fullnames)) {
    stop("'simple' cannot be combined with other options", call. = FALSE)
  }
  if (options$numbers && options$fullnames) {
    stop("'numbers' cannot be combined with 'fullnames'", call. = FALSE)
  }
}

# Turns bare names or strings into column positions; NULL when none were given.
select_variables <- function(dots, available) {
  # a trailing comma leaves an empty argument, which deparses to ""
  given <- vapply(seq_along(dots), function(i) {
    any(nzchar(deparse(dots[[i]])))
  }, logical(1))
  dots <- dots[given]
  if (!length(dots)) return(NULL)

  named <- names(dots)[nzchar(names(dots))]
  if (length(named)) {
    stop("unknown argument '", named[1], "'", call. = FALSE)
  }
  vapply(dots, function(expr) {
    if (!is.symbol(expr) && !(is.character(expr) && length(expr) == 1L)) {
      stop("`...` takes variable names, not ", deparse(expr)[1], call. = FALSE)
    }
    name <- as.character(expr)
    position <- match(name, available)
    if (is.na(position)) {
      stop("variable '", name, "' not found", call. = FALSE)
    }
    position
  }, integer(1), USE.NAMES = FALSE)
}

storage_type <- function(x) {
  if (inherits(x, "AsIs")) class(x) <- setdiff(class(x), "AsIs")
  if (is.factor(x)) return("factor")
  if (inherits(x, "Date")) return("date")
  if (inherits(x, "POSIXt")) return("datetime")
  if (!is.null(dim(x))) return("matrix")
  labelled <- inherits(x, c("haven_labelled", "labelled"))
  if (is.object(x) && !labelled) return(class(x)[1])
  if (is.character(x)) {
    bytes <- nchar(enc2utf8(x[!is.na(x)]), type = "bytes")
    return(paste0("str", max(1L, bytes)))
  }
  if (is.integer(x)) return("int")
  typeof(x)
}

count_value_labels <- function(x) {
  if (is.factor(x)) return(nlevels(x))
  labels <- attr(x, "labels", exact = TRUE)
  if (is.null(labels)) NA_integer_ else length(labels)
}

# `exact = TRUE` matters: attr(x, "label") would otherwise match "labels".
text_label <- function(x) {
  label <- attr(x, "label", exact = TRUE)
  if (is.character(label) && length(label) == 1L && !is.na(label)) label else ""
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
  space <- width - nchar(left[1], type = "width")

  rows <- lapply(seq_along(left), function(i) {
    if (!nzchar(labels[i])) return(trimws(left[i], "right"))
    if (space >= 14L) {
      text <- wrap_text(labels[i], space)
      indent <- c(left[i], rep(strrep(" ", nchar(left[i], "width")),
                               length(text) - 1L))
      paste0(indent, text)
    } else {
      # too little room beside the columns: put the label underneath
      c(trimws(left[i], "right"),
        paste0("    ", wrap_text(labels[i], width - 4L)))
    }
  })

  rule <- strrep("-", width)
  heading <- 1:2
  c(rule, unlist(rows[heading]), rule, unlist(rows[-heading]), rule)
}

# Names laid out down the columns.
name_columns <- function(names, width) {
  if (!length(names)) return(character())
  cells <- pad(names)
  per_row <- max(1L, (width + 2L) %/% (nchar(cells[1], "width") + 2L))
  rows <- ceiling(length(cells) / per_row)
  row <- rep_len(seq_len(rows), length(cells))
  trimws(vapply(split(cells, row), paste, character(1), collapse = "  "),
         "right")
}

# Stata's abbreviation: keep the start and the last character around a "~".
abbreviate_name <- function(x, n) {
  long <- nchar(x) > n
  x[long] <- paste0(substr(x[long], 1L, n - 2L), "~",
                    substring(x[long], nchar(x[long])))
  x
}

pad <- function(x) {
  widths <- nchar(x, type = "width")
  paste0(x, strrep(" ", max(widths) - widths))
}

# strwrap() leaves words longer than the line intact, so cut those as well.
wrap_text <- function(x, width) {
  unlist(lapply(strwrap(x, width = width + 1L), cut_to_width, width = width))
}

# Cuts by display width, since one character may fill two console columns.
cut_to_width <- function(line, width) {
  characters <- strsplit(line, "")[[1]]
  pieces <- character()
  current <- ""
  for (character in characters) {
    longer <- paste0(current, character)
    if (nzchar(current) && nchar(longer, type = "width") > width) {
      pieces <- c(pieces, current)
      current <- character
    } else {
      current <- longer
    }
  }
  c(pieces, current)
}
