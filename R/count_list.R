# count_obs and list_obs: modelled on Stata's `count` and `list`.

count_obs <- function(data, ...) {
  check_data(data)
  conditions <- rlang::enquos(...)
  if (any(nzchar(names(conditions)))) {
    stop("conditions must not be named (use `==` to compare)", call. = FALSE)
  }
  keep <- rep(TRUE, nrow(data))
  for (condition in conditions) {
    value <- rlang::eval_tidy(condition, data = data)
    if (!is.logical(value) || !length(value) %in% c(1L, nrow(data))) {
      stop("each condition must give TRUE or FALSE for every row",
           call. = FALSE)
    }
    # a missing comparison does not count; Stata would treat `.` as very large
    keep <- keep & value %in% TRUE
  }
  result <- by_group(data, function(rows) {
    list(table = data.frame(n = sum(keep[rows])))
  })
  new_report("mstats_count", list(table = result$table), result$reports)
}

print.mstats_count <- function(x, ...) {
  print_report(x, function(report, width) {
    paste0("  ", format_values(report$table$n))
  })
}

list_obs <- function(data, ..., rows = NULL, noobs = FALSE, nolabel = FALSE,
                     abbreviate = 8, string = NULL, separator = 5,
                     sum = FALSE, mean = FALSE, N = FALSE, max_rows = 100) {
  check_data(data)
  check_flags(list(noobs = noobs, nolabel = nolabel, sum = sum, mean = mean,
                   N = N))
  check_count(abbreviate, "abbreviate")
  check_count(separator, "separator")
  if (!is.null(string)) check_count(string, "string")
  if (!identical(max_rows, Inf)) check_count(max_rows, "max_rows")
  if (!is.null(rows) && (!is.numeric(rows) || anyNA(rows) ||
                         !all(rows %in% seq_len(nrow(data))))) {
    stop("'rows' must be row numbers between 1 and ", nrow(data),
         call. = FALSE)
  }
  groups <- group_rows(data)
  positions <- report_columns(data, select_columns(data, ...), groups)
  result <- by_group(data, function(members) {
    shown <- if (is.null(rows)) members else intersect(rows, members)
    table <- take_rows(data, shown, positions)
    list(table = table, observations = shown)
  })
  new_report("mstats_list",
             list(table = result$table, data = result$table,
                  options = list(noobs = noobs, nolabel = nolabel,
                                 abbreviate = abbreviate, string = string,
                                 separator = separator, sum = sum,
                                 mean = mean, N = N, max_rows = max_rows)),
             result$reports)
}

# What one column looks like in a listing.
display_values <- function(x, nolabel) {
  class <- column_class(x)
  if (class == "factor") {
    values <- if (nolabel) format_values(as.integer(x)) else as.character(x)
    values[is.na(values)] <- "."
    return(values)
  }
  if (class == "string") {
    values <- valid_text(as.character(unclass(x)))
    values[is.na(values)] <- ""
  } else if (class %in% c("date", "datetime")) {
    values <- format(x)
    values[is.na(x)] <- "."
  } else if (class %in% c("numeric", "logical")) {
    values <- format_values(as.vector(unclass(x)))
  } else {
    return(rep("<other>", NROW(x)))
  }
  labels <- attr(x, "labels", exact = TRUE)
  if (!nolabel && !is.null(labels)) {
    text <- label_of(as.vector(unclass(x)), labels)
    values[nzchar(text)] <- text[nzchar(text)]
  }
  values
}

print.mstats_list <- function(x, ...) {
  o <- x$options
  print_report(x, function(report, width) {
    table <- report$table
    total <- nrow(table)
    shown <- seq_len(min(total, o$max_rows))
    if (!length(table)) return("(no variables)")
    columns <- lapply(seq_along(table), function(i) {
      column <- table[[i]]
      values <- display_values(take(column, shown), o$nolabel)
      if (!is.null(o$string) && column_class(column) == "string") {
        long <- nchar(values) > o$string
        values[long] <- paste0(substr(values[long], 1L, o$string), "..")
      }
      numbers <- numeric_values(column)
      summaries <- character()
      for (name in c("sum", "mean", "N")) {
        if (!o[[name]]) next
        summaries <- c(summaries, if (is.null(numbers)) "" else {
          format_values(switch(name, sum = base::sum(numbers),
                               mean = base::mean(numbers),
                               N = length(numbers)))
        })
      }
      heading <- names(table)[i]
      if (o$abbreviate > 0) {
        heading <- abbreviate_name(heading, max(3L, o$abbreviate))
      }
      c(heading, values, summaries)
    })
    summary_names <- c("Sum", "Mean", "N")[c(o$sum, o$mean, o$N)]
    if (!o$noobs || length(summary_names)) {
      first <- c("", format_values(report$observations[shown]), summary_names)
      columns <- c(list(first), columns)
    }
    rules <- if (o$separator > 0) {
      which(shown %% o$separator == 0)
    } else integer()
    if (length(summary_names)) rules <- c(rules, length(shown))
    stub <- if (!o$noobs || length(summary_names)) 1L else 0L
    lines <- table_lines(columns, width - 2L, stub = stub, left = integer(),
                         rules = rules)
    # frame the rows the way Stata's list does
    lines <- ifelse(startsWith(lines, "-"), paste0("+", lines),
                    paste0("| ", lines))
    c(lines, if (total > length(shown)) {
      wrap_text(paste0("(", total - length(shown), " more observations; ",
                       "raise max_rows to see them)"), width)
    })
  })
}
