# dtable: modelled on Stata's `dtable` (Stata 18), the descriptive "Table 1".
#
# Continuous variables show mean (SD); categorical ones show n (%) of the
# column's non-missing values. The last grouping variable gives the columns,
# as `dtable ..., by(group)` does, and a Total column follows.

dtable <- function(data, ..., factor = NULL, test = FALSE,
                   continuous_test = c("regress", "kwallis"),
                   factor_test = c("pearson", "fisher"),
                   total = TRUE, nolabel = FALSE, digits = 3L) {
  check_data(data)
  check_flags(list(test = test, total = total, nolabel = nolabel))
  continuous_test <- match.arg(continuous_test)
  factor_test <- match.arg(factor_test)
  if (!is.numeric(digits) || length(digits) != 1L || digits < 0) {
    stop("'digits' must be a non-negative number", call. = FALSE)
  }
  by <- if (inherits(data, "grouped_df")) dplyr::group_vars(data) else character()
  if (length(by) > 1L) {
    stop("dtable takes one grouping variable for its columns; ",
         "group by a single variable", call. = FALSE)
  }
  if (test && !length(by)) {
    stop("'test' compares groups: group the data with dplyr::group_by() first",
         call. = FALSE)
  }
  positions <- select_columns(data, ...)
  if (is.null(positions)) positions <- seq_along(data)
  positions <- positions[!names(data)[positions] %in% by]
  if (!length(positions)) stop("`dtable` needs at least one variable", call. = FALSE)
  factor <- rlang::enquo(factor)
  forced <- if (rlang::quo_is_null(factor)) character() else
    names(data)[select_columns(data, !!factor)]

  n <- nrow(data)
  if (length(by)) {
    columns <- categorise(data[[by]], by, nolabel)
    codes <- present_codes(columns, seq_len(n), FALSE)
    column_rows <- lapply(codes, function(code) which(columns$code == code))
    column_names <- category_names(columns$value[codes], columns$label[codes])
    group <- columns$code
    group[group == columns$missing_code] <- NA
  } else {
    column_rows <- list()
    column_names <- character()
    group <- NULL
  }
  if (total || !length(by)) {
    column_rows <- c(column_rows, list(seq_len(n)))
    column_names <- c(column_names, "Total")
  }

  sample <- data.frame(variable = "N", level = "", column = column_names,
                       kind = "sample",
                       n = lengths(column_rows), mean = NA_real_,
                       sd = NA_real_,
                       percent = 100 * lengths(column_rows) / n,
                       stringsAsFactors = FALSE)
  pieces <- list(sample)
  tests <- list()
  for (i in positions) {
    name <- names(data)[i]
    x <- data[[i]]
    class <- column_class(x)
    is_factor <- name %in% forced || class %in% c("factor", "string", "logical") ||
      !is.null(attr(x, "labels", exact = TRUE))
    if (!is_factor && class != "numeric") {
      stop("cannot summarize variable '", name, "'", call. = FALSE)
    }
    if (is_factor) {
      category <- categorise(x, name, nolabel)
      levels <- present_codes(category, seq_len(n), FALSE)
      level_names <- category_names(category$value[levels], category$label[levels])
      piece <- do.call(rbind, lapply(seq_along(column_rows), function(j) {
        code <- category$code[column_rows[[j]]]
        code <- code[code != category$missing_code]
        count <- tabulate(match(code, levels), nbins = length(levels))
        data.frame(variable = name, level = level_names,
                   column = column_names[j], kind = "factor", n = count,
                   mean = NA_real_, sd = NA_real_,
                   percent = if (length(code)) 100 * count / length(code) else NA_real_,
                   stringsAsFactors = FALSE)
      }))
      if (test) {
        tests[[name]] <- factor_comparison(category, group, factor_test)
      }
    } else {
      values <- as.numeric(unclass(x))
      piece <- do.call(rbind, lapply(seq_along(column_rows), function(j) {
        v <- values[column_rows[[j]]]
        v <- v[!is.na(v)]
        data.frame(variable = name, level = "", column = column_names[j],
                   kind = "continuous", n = length(v),
                   mean = if (length(v)) mean(v) else NA_real_,
                   sd = if (length(v) > 1L) stats::sd(v) else NA_real_,
                   percent = NA_real_, stringsAsFactors = FALSE)
      }))
      if (test) {
        tests[[name]] <- continuous_comparison(values, group, continuous_test)
      }
    }
    pieces[[length(pieces) + 1L]] <- piece
  }
  table <- do.call(rbind, pieces)
  rownames(table) <- NULL
  tests <- if (length(tests)) {
    out <- cbind(variable = names(tests), do.call(rbind, tests))
    rownames(out) <- NULL
    out
  }
  new_report("mstats_dtable",
             list(table = table, tests = tests, by = by,
                  columns = column_names, digits = as.integer(digits)),
             list(list(title = "")))
}

continuous_comparison <- function(values, group, method) {
  keep <- !is.na(values) & !is.na(group)
  y <- values[keep]
  g <- factor(group[keep])
  if (nlevels(g) < 2L) {
    return(data.frame(test = method, statistic = NA_real_,
                      df1 = NA_real_, df2 = NA_real_, p = NA_real_))
  }
  if (method == "regress") {
    n <- length(y)
    k <- nlevels(g)
    means <- tapply(y, g, mean)
    between <- sum(tabulate(g) * (means - mean(y))^2)
    within <- sum((y - means[g])^2)
    f <- (between / (k - 1)) / (within / (n - k))
    data.frame(test = "regress", statistic = f, df1 = k - 1, df2 = n - k,
               p = stats::pf(f, k - 1, n - k, lower.tail = FALSE))
  } else {
    # without the correction for ties, as Stata's dtable reports it
    n <- length(y)
    r <- rank(y)
    h <- 12 / (n * (n + 1)) * sum(tapply(r, g, sum)^2 / tabulate(g)) -
      3 * (n + 1)
    df <- nlevels(g) - 1
    data.frame(test = "kwallis", statistic = h, df1 = df, df2 = NA_real_,
               p = stats::pchisq(h, df, lower.tail = FALSE))
  }
}

factor_comparison <- function(category, group, method) {
  keep <- category$code != category$missing_code & !is.na(group)
  counts <- table(category$code[keep], group[keep])
  if (nrow(counts) < 2L || ncol(counts) < 2L) {
    return(data.frame(test = method, statistic = NA_real_, df1 = NA_real_,
                      df2 = NA_real_, p = NA_real_))
  }
  if (method == "pearson") {
    expected <- outer(rowSums(counts), colSums(counts)) / sum(counts)
    chi2 <- sum((counts - expected)^2 / expected)
    df <- (nrow(counts) - 1) * (ncol(counts) - 1)
    data.frame(test = "pearson", statistic = chi2, df1 = df, df2 = NA_real_,
               p = stats::pchisq(chi2, df, lower.tail = FALSE))
  } else {
    result <- stats::fisher.test(counts, simulate.p.value = FALSE,
                                 workspace = 2e7)
    data.frame(test = "fisher", statistic = NA_real_, df1 = NA_real_,
               df2 = NA_real_, p = result$p.value)
  }
}

print.mstats_dtable <- function(x, ...) {
  print_report(x, function(report, width) dtable_lines(x, width))
  invisible(x)
}

dtable_lines <- function(x, width) {
  table <- x$table
  digits <- x$digits
  cell <- function(row) {
    if (row$kind == "continuous") {
      if (!row$n) return(".")
      sd <- if (is.na(row$sd)) "." else formatC(row$sd, format = "f", digits = digits)
      paste0(formatC(row$mean, format = "f", digits = digits), " (", sd, ")")
    } else {
      pct <- if (is.na(row$percent)) "." else formatC(row$percent, format = "f", digits = 1)
      paste0(row$n, " (", pct, "%)")
    }
  }
  key <- paste(table$variable, table$level, sep = "\r")
  rows <- unique(key)
  stub <- character()
  cells <- matrix("", length(rows), length(x$columns))
  rule <- integer()
  last_variable <- ""
  out_row <- 0L
  stub_out <- character()
  cell_out <- list()
  for (r in seq_along(rows)) {
    pick <- table[key == rows[r], , drop = FALSE]
    variable <- pick$variable[1]
    level <- pick$level[1]
    values <- vapply(seq_along(x$columns), function(j) {
      one <- pick[pick$column == x$columns[j], , drop = FALSE]
      if (!nrow(one)) "" else cell(one[1, ])
    }, character(1))
    if (pick$kind[1] == "factor") {
      if (variable != last_variable) {
        stub_out <- c(stub_out, variable)
        cell_out[[length(cell_out) + 1L]] <- rep("", length(x$columns))
      }
      stub_out <- c(stub_out, paste0("  ", level))
    } else {
      stub_out <- c(stub_out, variable)
    }
    cell_out[[length(cell_out) + 1L]] <- values
    last_variable <- variable
  }
  cells <- do.call(rbind, cell_out)
  columns <- c(list(c("", stub_out)),
               lapply(seq_along(x$columns), function(j) c(x$columns[j], cells[, j])))
  if (!is.null(x$tests)) {
    p <- rep("", length(stub_out))
    variables <- unique(table$variable[table$variable != "N"])
    for (k in seq_along(variables)) {
      at <- match(variables[k], stub_out)
      value <- x$tests$p[k]
      p[at] <- if (is.na(value)) "." else formatC(value, format = "f", digits = 3)
    }
    columns <- c(columns, list(c("Test", p)))
  }
  heading <- if (length(x$by)) paste(x$by, collapse = " ") else ""
  lines <- table_lines(columns, width, rules = 1L)
  if (nzchar(heading)) c(paste0("by ", heading), lines) else lines
}
