# tab: modelled on Stata's `tabulate`.
#
# Each variable gets its own one-way table, as Stata's tab1 does. For two-way
# tables, group the data first: the last grouping variable runs across the
# columns, and any earlier grouping variables split the output into panels,
# as `by a: tabulate b c` does.

tab <- function(data, ..., missing = FALSE, sort = FALSE, nolabel = FALSE,
                row = FALSE, col = FALSE, cell = FALSE, expected = FALSE,
                nofreq = FALSE, chi2 = FALSE, lrchi2 = FALSE, V = FALSE,
                exact = FALSE) {
  check_data(data)
  options <- list(missing = missing, sort = sort, nolabel = nolabel,
                  row = row, col = col, cell = cell, expected = expected,
                  nofreq = nofreq, chi2 = chi2, lrchi2 = lrchi2, V = V,
                  exact = exact)
  check_flags(options)
  positions <- select_columns(data, ...)
  if (!length(positions)) stop("`tab` needs at least one variable", call. = FALSE)

  by <- if (inherits(data, "grouped_df")) dplyr::group_vars(data) else character()
  two_way <- length(by) > 0L
  across <- if (two_way) by[length(by)]
  pairs <- c("row", "col", "cell", "expected", "chi2", "lrchi2", "V", "exact")
  if (!two_way && any(unlist(options[pairs]))) {
    stop("'", pairs[unlist(options[pairs])][1], "' needs a two-way table: ",
         "group the data with dplyr::group_by() first", call. = FALSE)
  }
  if (two_way && sort) stop("'sort' is for one-way tables", call. = FALSE)
  positions <- positions[!names(data)[positions] %in% by]
  if (!length(positions)) {
    stop("tabulate a variable other than the grouping variables", call. = FALSE)
  }

  # panels come from the grouping variables before the last one
  # (dplyr is only needed, and only called, for grouped data)
  panels <- if (two_way) dplyr::ungroup(data) else data
  if (length(by) > 1L) {
    panels <- dplyr::group_by(panels, dplyr::across(dplyr::all_of(by[-length(by)])))
  }
  if (two_way) {
    columns <- categorise(data[[across]], across, nolabel)
  }
  pieces <- lapply(positions, function(i) {
    name <- names(data)[i]
    category <- categorise(data[[i]], name, nolabel)
    result <- by_group(panels, function(rows) {
      report <- if (two_way) {
        two_way_table(list(category, columns), rows, options)
      } else {
        one_way_table(category, rows, options)
      }
      c(report, list(variables = c(name, across)))
    })
    result$table <- cbind(variable = rep(name, nrow(result$table)),
                          result$table)
    result
  })
  reports <- unlist(lapply(pieces, `[[`, "reports"), recursive = FALSE)
  stats <- lapply(reports, function(r) {
    if (!is.null(r$stats)) cbind(variable = r$variables[1], r$stats)
  })
  stats <- if (two_way) do.call(rbind, stats)
  new_report("mstats_tab",
             list(table = do.call(rbind, lapply(pieces, `[[`, "table")),
                  stats = stats, options = options,
                  variables = names(data)[positions], by = by),
             reports)
}

# Every row's category number, with the categories in ascending order.
categorise <- function(x, name, nolabel) {
  class <- column_class(x)
  if (class == "other") {
    stop("cannot tabulate variable '", name, "'", call. = FALSE)
  }
  values <- plain_values(x, class)
  absent <- is.na(values)
  if (class == "string") absent <- absent | values %in% ""
  distinct <- base::sort(unique(values[!absent]), method = "radix")
  shown <- if (class %in% c("date", "datetime")) {
    vapply(distinct, format_time, character(1), x = x, class = class)
  } else format_values(distinct)
  labels <- label_of(distinct, value_labels(x, class))
  if (nolabel) labels <- rep("", length(distinct))
  # as in Stata, an empty string sorts first and a numeric missing sorts last
  first <- class == "string"
  missing_code <- if (first) 1L else length(distinct) + 1L
  code <- match(values, distinct) + as.integer(first)
  code[absent] <- missing_code
  ordered <- function(x, gap) if (first) c(gap, x) else c(x, gap)
  list(code = code, name = name,
       value = ordered(shown, if (first) "" else "."),
       label = ordered(labels, ""), missing_code = missing_code)
}

# The categories that occur in these rows.
present_codes <- function(category, rows, keep_missing) {
  codes <- base::sort(unique(category$code[rows]))
  if (!keep_missing) codes <- codes[codes != category$missing_code]
  codes
}

one_way_table <- function(category, rows, options) {
  codes <- present_codes(category, rows, options$missing)
  freq <- tabulate(match(category$code[rows], codes), nbins = length(codes))
  if (options$sort) {
    order <- order(-freq, codes)
    codes <- codes[order]
    freq <- freq[order]
  }
  percent <- 100 * freq / sum(freq)
  table <- data.frame(value = category$value[codes],
                      label = category$label[codes], freq = freq,
                      percent = percent, cumulative = cumsum(percent))
  list(table = table, stats = NULL, total = sum(freq))
}

two_way_table <- function(categories, rows, options) {
  first <- categories[[1]]
  second <- categories[[2]]
  if (!options$missing) {
    rows <- rows[first$code[rows] != first$missing_code &
                   second$code[rows] != second$missing_code]
  }
  r <- present_codes(first, rows, options$missing)
  k <- present_codes(second, rows, options$missing)
  i <- match(first$code[rows], r)
  j <- match(second$code[rows], k)
  counts <- matrix(tabulate((j - 1L) * length(r) + i,
                            nbins = length(r) * length(k)),
                   length(r), length(k))
  n <- base::sum(counts)
  expected <- outer(rowSums(counts), colSums(counts)) / n
  # long form, one row per cell, ordered by row category then column category
  at_i <- rep(seq_along(r), each = length(k))
  at_j <- rep(seq_along(k), times = length(r))
  at <- cbind(at_i, at_j)
  table <- data.frame(
    row_value = first$value[r][at_i], row_label = first$label[r][at_i],
    col_value = second$value[k][at_j], col_label = second$label[k][at_j],
    freq = counts[at], expected = expected[at],
    row_percent = 100 * counts[at] / rowSums(counts)[at_i],
    col_percent = 100 * counts[at] / colSums(counts)[at_j],
    cell_percent = 100 * counts[at] / n
  )
  list(table = table, counts = counts, stats = association(counts, options),
       rows = list(value = first$value[r], label = first$label[r]),
       cols = list(value = second$value[k], label = second$label[k]))
}

association <- function(counts, options) {
  stats <- data.frame(n = base::sum(counts))
  testable <- nrow(counts) > 1L && ncol(counts) > 1L
  expected <- outer(rowSums(counts), colSums(counts)) / base::sum(counts)
  df <- (nrow(counts) - 1L) * (ncol(counts) - 1L)
  pearson <- if (testable) {
    base::sum((counts - expected)^2 / expected)
  } else NA_real_
  tail_p <- function(value) pchisq(value, df, lower.tail = FALSE)
  if (options$chi2) {
    stats$chi2 <- pearson
    stats$df <- df
    stats$p <- tail_p(pearson)
  }
  if (options$lrchi2) {
    used <- counts > 0
    stats$lrchi2 <- if (testable) {
      2 * base::sum(counts[used] * log(counts[used] / expected[used]))
    } else NA_real_
    stats$df <- df
    stats$p_lr <- tail_p(stats$lrchi2)
  }
  if (options$V) {
    stats$cramers_v <- if (!testable) {
      NA_real_
    } else if (all(dim(counts) == 2L)) {
      # signed for a 2 x 2 table, as Stata reports it
      (counts[1, 1] * as.numeric(counts[2, 2]) -
         counts[1, 2] * as.numeric(counts[2, 1])) /
        sqrt(prod(as.numeric(c(rowSums(counts), colSums(counts)))))
    } else {
      sqrt(pearson / base::sum(counts) / (min(dim(counts)) - 1L))
    }
  }
  if (options$exact) {
    fisher <- function(side) {
      if (!testable) return(NA_real_)
      tryCatch(
        fisher.test(counts, alternative = side, workspace = 2e7)$p.value,
        error = function(e) {
          warning("Fisher's exact test failed: ", conditionMessage(e),
                  call. = FALSE)
          NA_real_
        })
    }
    stats$p_exact <- fisher("two.sided")
    if (all(dim(counts) == 2L)) {
      stats$p_exact_one_sided <- min(fisher("greater"), fisher("less"))
    }
  }
  stats
}

category_names <- function(value, label) ifelse(nzchar(label), label, value)

print.mstats_tab <- function(x, ...) {
  print_report(x, function(report, width) {
    if (length(report$variables) == 1L) {
      one_way_lines(report, report$variables, width)
    } else {
      two_way_lines(report, report$variables, x$options, width)
    }
  })
}

one_way_lines <- function(report, variable, width) {
  table <- report$table
  if (!nrow(table)) return("no observations")
  columns <- list(
    c(variable, category_names(table$value, table$label), "Total"),
    c("Freq.", format_values(table$freq), format_values(report$total)),
    c("Percent", format_fixed(table$percent, 2), "100.00"),
    c("Cum.", format_fixed(table$cumulative, 2), "")
  )
  table_lines(columns, width, left = integer(), rules = nrow(table))
}

two_way_lines <- function(report, variables, options, width) {
  counts <- report$counts
  if (!length(counts)) return("no observations")
  n <- base::sum(counts)
  expected <- outer(rowSums(counts), colSums(counts)) / n
  full <- rbind(cbind(counts, rowSums(counts)), c(colSums(counts), n))
  fitted <- rbind(cbind(expected, rowSums(counts)), c(colSums(counts), n))
  items <- list()
  if (!options$nofreq) items$frequency <- apply(full, 2, format_values)
  as_percent <- function(x) matrix(format_fixed(x, 2), nrow(full))
  if (options$expected) {
    items$expected <- matrix(format_fixed(fitted, 1), nrow(full))
  }
  if (options$row) {
    items$`row percentage` <- as_percent(100 * full / full[, ncol(full)])
  }
  if (options$col) {
    items$`column percentage` <-
      as_percent(100 * sweep(full, 2, full[nrow(full), ], "/"))
  }
  if (options$cell) items$`cell percentage` <- as_percent(100 * full / n)

  lines <- character()
  if (length(items)) {
    items <- lapply(items, matrix, nrow = nrow(full), ncol = ncol(full))
    each <- length(items)
    stub <- c(category_names(report$rows$value, report$rows$label), "Total")
    stub <- c(variables[1], as.vector(rbind(
      stub, matrix("", each - 1L, length(stub)))))
    heads <- c(category_names(report$cols$value, report$cols$label), "Total")
    columns <- lapply(seq_along(heads), function(j) {
      cells <- do.call(rbind, lapply(items, function(item) item[, j]))
      c(heads[j], as.vector(cells))
    })
    rules <- seq_len(nrow(full)) * each
    if (each == 1L) rules <- nrow(counts)
    lines <- c(
      if (each > 1L) {
        wrap_text(paste("Key:", paste(names(items), collapse = ", ")), width)
      },
      wrap_text(paste("Columns:", variables[2]), width),
      table_lines(c(list(stub), columns), width, left = integer(),
                  rules = rules))
  }
  c(lines, association_lines(report$stats, options, width))
}

association_lines <- function(stats, options, width) {
  number <- function(x) format_fixed(x, 4)
  p <- function(x) format_fixed(x, 3)
  lines <- c(
    if (options$chi2) {
      paste0("Pearson chi2(", stats$df, ") = ", number(stats$chi2),
             "   Pr = ", p(stats$p))
    },
    if (options$lrchi2) {
      paste0("Likelihood-ratio chi2(", stats$df, ") = ", number(stats$lrchi2),
             "   Pr = ", p(stats$p_lr))
    },
    if (options$V) paste("Cramer's V =", number(stats$cramers_v)),
    if (options$exact) paste("Fisher's exact =", p(stats$p_exact)),
    if (options$exact && !is.null(stats$p_exact_one_sided)) {
      paste("1-sided Fisher's exact =", p(stats$p_exact_one_sided))
    }
  )
  unlist(lapply(lines, fit_text, width = width))
}
