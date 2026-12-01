# codebook: modelled on Stata's `codebook`.
#
# codebook() summarises every chosen column once, for each group of rows, and
# returns plain data frames. print.mstats_codebook() only lays the summaries out.

codebook <- function(data, ..., tabulate = 9, header = FALSE, compact = FALSE,
                     problems = FALSE) {
  name <- data_name(substitute(data))
  check_data(data)
  options <- list(header = header, compact = compact, problems = problems)
  check_codebook_options(options, tabulate)
  selected <- select_columns(data, ...)
  positions <- if (is.null(selected)) seq_along(data) else selected
  groups <- group_rows(data)
  positions <- positions[!names(data)[positions] %in% names(groups$keys)]

  reports <- lapply(seq_along(groups$rows), function(g) {
    columns <- lapply(positions, function(i) {
      summarise_column(data[[i]], names(data)[i], groups$rows[[g]], tabulate)
    })
    list(title = group_title(groups$keys, g), columns = columns)
  })

  structure(
    list(variables = bind_reports(reports, groups$keys, "summary"),
         values = bind_reports(reports, groups$keys, "values"),
         problems = bind_reports(reports, groups$keys, "problems"),
         name = name, label = text_label(data), n = nrow(data), k = ncol(data),
         reports = reports, options = options),
    class = "mstats_codebook"
  )
}

print.mstats_codebook <- function(x, ...) {
  width <- getOption("width")
  if (x$options$header) cat(dataset_lines(x, width), sep = "\n")
  for (report in x$reports) {
    if (nzchar(report$title)) {
      cat("", wrap_text(paste("->", report$title), width), sep = "\n")
    }
    lines <- if (x$options$compact) {
      compact_lines(report$columns, width)
    } else if (x$options$problems) {
      problem_lines(report$columns, width)
    } else {
      unlist(lapply(report$columns, detail_lines, width = width))
    }
    cat(lines, sep = "\n")
  }
  invisible(x)
}

as.data.frame.mstats_codebook <- function(x, row.names = NULL,
                                          optional = FALSE, ...) {
  x$variables
}

# arguments and groups ---------------------------------------------------------

check_codebook_options <- function(options, tabulate) {
  check_flags(options)
  if (!is.numeric(tabulate) || length(tabulate) != 1L || is.na(tabulate) ||
      tabulate < 0 || tabulate != round(tabulate)) {
    stop("'tabulate' must be a whole number, 0 or more", call. = FALSE)
  }
  if (options$compact && (options$header || options$problems)) {
    stop("'compact' cannot be combined with 'header' or 'problems'",
         call. = FALSE)
  }
}

data_name <- function(expression) {
  text <- deparse(expression, nlines = 2L)
  if (identical(text, ".")) return("<piped data>")
  if (length(text) == 1L) text else "<expression>"
}

# Row numbers for each dplyr group, or one set holding every row.
group_rows <- function(data) {
  if (!inherits(data, "grouped_df")) {
    return(list(keys = NULL, rows = list(seq_len(nrow(data)))))
  }
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("grouped data needs the dplyr package", call. = FALSE)
  }
  groups <- as.data.frame(dplyr::group_data(data))
  list(keys = groups[names(groups) != ".rows"], rows = groups$.rows)
}

group_title <- function(keys, g) {
  if (is.null(keys)) return("")
  values <- vapply(keys, function(key) format(key[g]), character(1))
  paste(names(keys), values, sep = " = ", collapse = ", ")
}

# summarising ------------------------------------------------------------------

# What the report treats a column as.
column_class <- function(x) {
  type <- storage_type(x)
  if (type %in% c("factor", "date", "datetime", "logical")) return(type)
  if (grepl("^str[0-9]+$", type)) return("string")
  if (type %in% c("int", "double", "difftime")) return("numeric")
  "other"
}

summarise_column <- function(x, name, rows, tabulate) {
  class <- column_class(x)
  summary <- data.frame(
    name = name, type = storage_type(x), label = text_label(x),
    kind = "other", n = length(rows), obs = NA_integer_,
    missing = NA_integer_, unique = NA_integer_,
    mean = NA_real_, sd = NA_real_, min = NA_real_, max = NA_real_,
    p10 = NA_real_, p25 = NA_real_, p50 = NA_real_, p75 = NA_real_,
    p90 = NA_real_, units = NA_real_,
    first = NA_character_, last = NA_character_
  )
  if (class == "other") {
    return(list(summary = summary, values = value_rows(name),
                problems = problem_rows(name), class = class))
  }

  # metadata comes from the whole column, because subsetting can drop it
  labels <- value_labels(x, class)
  values <- plain_values(x, class)[rows]
  absent <- is.na(values)
  if (class == "string") absent <- absent | values %in% ""
  present <- values[!absent]
  distinct <- sort(unique(present), method = "radix")

  summary$obs <- length(present)
  summary$missing <- sum(absent)
  summary$unique <- length(distinct)
  summary$kind <- if (class %in% c("date", "datetime")) {
    "date"
  } else if (length(distinct) <= tabulate) {
    "tabulation"
  } else if (class == "string" || !is.null(labels)) {
    "examples"
  } else {
    "continuous"
  }

  if (class %in% c("numeric", "logical") && length(present)) {
    summary$mean <- mean(present)
    summary$sd <- sd(present)
    summary$min <- min(present)
    summary$max <- max(present)
    # type 2 is the percentile definition Stata uses by default
    summary[c("p10", "p25", "p50", "p75", "p90")] <-
      as.list(quantile(present, c(.1, .25, .5, .75, .9), type = 2,
                       names = FALSE))
    summary$units <- units_of(present)
  }
  if (summary$kind == "date" && length(distinct)) {
    summary$first <- format_time(distinct[1], x, class)
    summary$last <- format_time(distinct[length(distinct)], x, class)
  }

  table <- switch(
    summary$kind,
    tabulation = tabulation(name, present, distinct, sum(absent), labels, class),
    examples = examples(name, present, labels),
    value_rows(name)
  )
  list(summary = summary, values = table, class = class,
       problems = find_problems(name, class, present, distinct,
                                attr(x, "labels", exact = TRUE)))
}

# The column as an unclassed vector: factor codes, days, seconds or values.
plain_values <- function(x, class) {
  switch(
    class,
    factor = as.integer(x),
    string = valid_text(as.character(unclass(x))),
    datetime = as.numeric(as.POSIXct(x)),
    logical = as.integer(x),
    as.vector(unclass(x))
  )
}

# Sorting and printing fail on invalid bytes, so show those as <xx>.
valid_text <- function(x) {
  broken <- !is.na(x) & !validEnc(x)
  x[broken] <- iconv(x[broken], "UTF-8", "UTF-8", sub = "byte")
  x
}

# A named vector from label text to value, or NULL.
value_labels <- function(x, class) {
  if (class == "factor") {
    return(stats_labels(seq_along(levels(x)), levels(x)))
  }
  if (class == "logical") return(stats_labels(0:1, c("FALSE", "TRUE")))
  attr(x, "labels", exact = TRUE)
}

stats_labels <- function(values, text) {
  names(values) <- text
  values
}

label_of <- function(values, labels) {
  if (is.null(labels)) return(rep("", length(values)))
  text <- names(labels)[match(values, unname(labels))]
  ifelse(is.na(text), "", text)
}

value_rows <- function(name, value = character(), label = character(),
                       freq = integer()) {
  data.frame(name = rep(name, length(value)), value = value, label = label,
             freq = freq)
}

tabulation <- function(name, present, distinct, missing, labels, class) {
  counts <- tabulate_counts(present, distinct)
  shown <- format_values(distinct)
  text <- label_of(distinct, labels)
  if (missing > 0L) {
    shown <- c(shown, if (class == "string") "\"\"" else ".")
    text <- c(text, "")
    counts <- c(counts, missing)
  }
  value_rows(name, shown, text, counts)
}

tabulate_counts <- function(present, distinct) {
  tabulate(match(present, distinct), nbins = length(distinct))
}

# Four values taken a fifth, two fifths, ... of the way through the sorted data.
examples <- function(name, present, labels) {
  sorted <- sort(present, method = "radix")
  chosen <- sorted[ceiling(length(sorted) * c(.2, .4, .6, .8))]
  value_rows(name, format_values(chosen), label_of(chosen, labels),
             rep(NA_integer_, length(chosen)))
}

# The largest power of ten that every value is a whole multiple of.
units_of <- function(x) {
  x <- x[is.finite(x)]
  if (!length(x)) return(NA_real_)
  if (all(x == 0)) return(1)
  first <- x[seq_len(min(length(x), 1000L))]
  for (power in 15:-10) {
    # a few values rule out most powers without scanning a long column
    if (all_multiples(first, 10^power) && all_multiples(x, 10^power)) {
      return(10^power)
    }
  }
  NA_real_
}

all_multiples <- function(x, unit) {
  scaled <- x / unit
  tolerance <- pmax(1e-8, abs(scaled) * 1e-14)
  whole <- abs(scaled - round(scaled)) < tolerance
  # a value rounding to zero is not a multiple unless it is zero
  all(whole & (round(scaled) != 0 | x == 0))
}

format_time <- function(value, x, class) {
  if (class == "date") return(format(.Date(value)))
  zone <- attr(as.POSIXct(x), "tzone")[1]
  format(.POSIXct(value, tz = if (is.null(zone)) "" else zone),
         "%Y-%m-%d %H:%M:%S")
}

problem_rows <- function(name, problem = character()) {
  data.frame(problem = problem, name = rep(name, length(problem)))
}

problem_kinds <- c("constant or all missing", "incompletely value-labelled",
                   "leading or trailing blanks", "embedded blanks",
                   "non-integer dates")

find_problems <- function(name, class, present, distinct, labels) {
  matches <- function(pattern) {
    class == "string" && any(grepl(pattern, distinct, useBytes = TRUE))
  }
  found <- c(
    length(distinct) <= 1L,
    !is.null(labels) && any(!distinct %in% labels),
    matches("^[[:space:]]|[[:space:]]$"),
    matches("[^[:space:]][[:space:]]+[^[:space:]]"),
    class == "date" && any(present != floor(present))
  )
  problem_rows(name, problem_kinds[found])
}

# One data frame across groups and columns, led by the grouping columns.
bind_reports <- function(reports, keys, part) {
  pieces <- list()
  for (g in seq_along(reports)) {
    for (column in reports[[g]]$columns) {
      rows <- column[[part]]
      if (!is.null(keys)) rows <- with_keys(keys[rep(g, nrow(rows)), ,
                                                 drop = FALSE], rows)
      pieces[[length(pieces) + 1L]] <- rows
    }
  }
  if (!length(pieces)) {
    empty <- summarise_column(logical(), "", integer(), 9)[[part]]
    pieces <- list(empty[0, , drop = FALSE])
  }
  result <- do.call(rbind, pieces)
  rownames(result) <- NULL
  result
}

with_keys <- function(keys, rows) {
  # keep a grouping column distinct from a summary column of the same name
  clash <- names(keys) %in% names(rows)
  names(keys)[clash] <- paste0("group_", names(keys)[clash])
  rownames(keys) <- NULL
  cbind(keys, rows)
}

# printing ---------------------------------------------------------------------

format_values <- function(x) {
  if (is.character(x)) return(x)
  vapply(x, function(value) {
    if (is.na(value)) return(".")
    # no thousands separator: it would be ambiguous in ranges and wrong in IDs
    format(value, digits = 7, trim = TRUE)
  }, character(1))
}

one_line <- function(x) gsub("[\r\n\t]+", " ", x)

dataset_lines <- function(x, width) {
  unlist(lapply(c(
    paste("Dataset:", x$name),
    if (nzchar(x$label)) paste("Label:", x$label),
    paste("Observations:", format(x$n, big.mark = ",")),
    paste("Variables:", format(x$k, big.mark = ","))
  ), fit_text, width = width))
}

# A right-aligned key followed by its value.
field <- function(key, value, width) {
  beside(paste0(formatC(key, width = 15L), " "), value, width)
}

title_lines <- function(name, label, width) {
  label <- one_line(label)
  gap <- width - text_width(name) - text_width(label)
  if (!nzchar(label)) return(wrap_text(name, width))
  if (gap >= 2L) return(paste0(name, strrep(" ", gap), label))
  c(wrap_text(name, width), wrap_text(label, width))
}

type_name <- function(class, type) {
  switch(
    class,
    numeric = paste0("Numeric (", type, ")"),
    string = paste0("String (", type, ")"),
    date = "Date",
    datetime = "Date and time",
    factor = "Factor",
    logical = "Logical",
    type
  )
}

detail_lines <- function(column, width) {
  s <- column$summary
  rule <- strrep("-", width)
  show <- function(value) format_values(value)
  lines <- c(rule, title_lines(s$name, s$label, width), rule,
             field("Type:", type_name(column$class, s$type), width))
  if (s$kind == "other") {
    return(c(lines, field("Note:", "no summary for this type", width), ""))
  }
  if (s$kind == "continuous") {
    lines <- c(lines, field(
      "Range:", paste0("[", show(s$min), ",", show(s$max), "]"), width))
    if (!is.na(s$units)) {
      lines <- c(lines, field("Units:", show(s$units), width))
    }
  }
  if (s$kind == "date" && !is.na(s$first)) {
    lines <- c(lines, field("Range:", paste0("[", s$first, ", ", s$last, "]"),
                            width))
  }
  lines <- c(lines,
             field("Unique values:", show(s$unique), width),
             field("Missing:", paste0(show(s$missing), "/", show(s$n)), width))
  if (s$kind == "continuous") {
    percentiles <- unlist(s[c("p10", "p25", "p50", "p75", "p90")])
    lines <- c(lines,
               field("Mean:", show(s$mean), width),
               field("Std. dev.:", show(s$sd), width),
               percentile_lines(show(percentiles), width))
  }
  c(lines, value_lines(column, width), "")
}

percentile_lines <- function(values, width) {
  names <- c("10%", "25%", "50%", "75%", "90%")
  cell <- max(text_width(c(names, values)))
  row <- function(x) {
    paste0("    ", paste(formatC(x, width = cell), collapse = "  "))
  }
  table <- c(row(names), row(values))
  if (max(text_width(table)) > width) {
    table <- paste0("    ", formatC(names, width = 3L), "  ", values)
  }
  c("", "    Percentiles:", table)
}

value_lines <- function(column, width) {
  table <- column$values
  if (!nrow(table)) return(character())
  value <- one_line(table$value)
  if (column$class == "string") {
    quoted <- value != "\"\""
    value[quoted] <- paste0("\"", value[quoted], "\"")
  }
  label <- one_line(table$label)
  if (any(nzchar(label))) {
    if (max(text_width(value)) <= 20L) value <- pad(value)
    value <- trimws(paste0(value, "  ", label), "right")
  }
  counted <- column$summary$kind == "tabulation"
  if (counted) {
    freq <- pad(c("Freq.", format_values(table$freq)), "left")
    left <- paste0("    ", freq, "  ")
    value <- c("Value", value)
    heading <- "    Tabulation:"
  } else {
    left <- rep("    ", length(value))
    heading <- "    Examples:"
  }
  rows <- Map(function(start, text) {
    space <- width - text_width(start)
    text <- fit_text(text, space)
    indent <- strrep(" ", text_width(start))
    paste0(c(start, rep(indent, length(text) - 1L)), text)
  }, left, value)
  c("", heading, unlist(rows, use.names = FALSE))
}

compact_lines <- function(columns, width) {
  part <- function(field) {
    vapply(columns, function(column) {
      format_values(column$summary[[field]])
    }, character(1))
  }
  names <- vapply(columns, function(c) c$summary$name, character(1))
  labels <- vapply(columns, function(c) one_line(c$summary$label),
                   character(1))
  headings <- c("Obs", "Unique", "Mean", "Min", "Max")
  fields <- c("obs", "unique", "mean", "min", "max")
  numbers <- Map(function(heading, field) {
    pad(c(heading, part(field)), "left")
  }, headings, fields)
  left <- do.call(paste, c(list(pad(c("Variable", abbreviate_name(names, 15L)))),
                           unname(numbers), sep = "  "))
  rule <- strrep("-", width)

  if (text_width(left[1]) > width) {
    # a narrow console: write each variable out as running text
    rows <- lapply(seq_along(columns), function(i) {
      values <- vapply(numbers, function(n) trimws(n[i + 1L]), character(1))
      wrap_text(paste(c(names[i], paste(headings, values), labels[i]),
                      collapse = " "), width)
    })
    return(c(rule, unlist(rows), rule))
  }
  rows <- Map(beside, paste0(left, "  "), c("Label", labels), width)
  c(rule, rows[[1]], rule, unlist(rows[-1], use.names = FALSE), rule)
}

problem_lines <- function(columns, width) {
  found <- lapply(columns, function(column) column$problems)
  found <- do.call(rbind, c(list(problem_rows("")), found))
  if (!nrow(found)) return("No problems found")
  unlist(lapply(intersect(problem_kinds, found$problem), function(problem) {
    names <- found$name[found$problem == problem]
    c(wrap_text(paste0(problem, ":"), width),
      paste0("    ", wrap_text(paste(names, collapse = " "), width - 4L)))
  }))
}
