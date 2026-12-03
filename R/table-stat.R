# table_stat: modelled on Stata's `table`.
#
# One or more statistics for each category of a row variable. Group the data
# first to put a second variable across the columns: the last grouping
# variable runs across, and any earlier grouping variables split the output
# into panels, as with `tab`. `base::table` keeps its own name, so this
# command is called `table_stat`.

table_stat <- function(data, row, var = NULL, statistic = "freq",
                       total = TRUE, missing = FALSE) {
  check_data(data)
  check_flags(list(total = total, missing = missing))
  statistic <- unique(as.character(statistic))
  known <- c("freq", "percent", names(stat_functions))
  unknown <- setdiff(statistic, known)
  if (!length(statistic) || length(unknown)) {
    stop("unknown statistic: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  by <- if (inherits(data, "grouped_df")) dplyr::group_vars(data) else character()
  across <- if (length(by)) by[length(by)]
  panels <- if (length(by)) dplyr::ungroup(data) else data
  if (length(by) > 1L) {
    panels <- dplyr::group_by(panels, dplyr::across(dplyr::all_of(by[-length(by)])))
  }
  plain <- if (length(by)) dplyr::ungroup(data) else data

  one <- function(quosure, what) {
    chosen <- unname(tidyselect::eval_select(quosure, plain))
    if (length(chosen) != 1L) {
      stop("`", what, "` must name exactly one variable", call. = FALSE)
    }
    chosen
  }
  row_at <- one(rlang::enquo(row), "row")
  var_quosure <- rlang::enquo(var)
  var_at <- if (!rlang::quo_is_null(var_quosure)) one(var_quosure, "var")
  needs_var <- setdiff(statistic, c("freq", "percent"))
  if (length(needs_var) && is.null(var_at)) {
    stop("`", needs_var[1], "` summarises a numeric variable: name it in `var`",
         call. = FALSE)
  }
  values <- NULL
  if (!is.null(var_at)) {
    values <- numeric_values_all(plain[[var_at]])
    if (is.null(values)) {
      stop("`var` must be numeric", call. = FALSE)
    }
  }
  if (!is.null(across) && identical(names(plain)[row_at], across)) {
    stop("the row variable is also the grouping variable", call. = FALSE)
  }

  first <- categorise(plain[[row_at]], names(plain)[row_at], FALSE)
  second <- if (!is.null(across)) categorise(plain[[across]], across, FALSE)

  result <- by_group(panels, function(rows) {
    if (!missing) {
      rows <- rows[first$code[rows] != first$missing_code]
      if (!is.null(second)) {
        rows <- rows[second$code[rows] != second$missing_code]
      }
    }
    r <- present_codes(first, rows, missing)
    k <- if (!is.null(second)) present_codes(second, rows, missing)
    row_sets <- c(lapply(r, function(code) rows[first$code[rows] == code]),
                  if (total) list(rows))
    col_sets <- if (is.null(second)) list(rows) else {
      c(lapply(k, function(code) rows[second$code[rows] == code]),
        if (total) list(rows))
    }
    row_names <- c(first$value[r], if (total) "Total")
    row_labels <- c(first$label[r], if (total) "")
    col_names <- if (is.null(second)) "" else c(second$value[k], if (total) "Total")
    col_labels <- if (is.null(second)) "" else c(second$label[k], if (total) "")
    n_all <- length(rows)

    cells <- expand.grid(i = seq_along(row_sets), j = seq_along(col_sets))
    cells <- cells[order(cells$i, cells$j), ]
    stats <- t(vapply(seq_len(nrow(cells)), function(m) {
      index <- intersect(row_sets[[cells$i[m]]], col_sets[[cells$j[m]]])
      vapply(statistic, function(s) {
        if (s == "freq") return(length(index))
        if (s == "percent") return(100 * length(index) / n_all)
        stat_functions[[s]](values[index][!is.na(values[index])])
      }, numeric(1))
    }, numeric(length(statistic))))
    if (length(statistic) == 1L) stats <- matrix(stats, ncol = 1L)
    colnames(stats) <- statistic
    table <- data.frame(row_value = row_names[cells$i],
                        row_label = row_labels[cells$i],
                        col_value = col_names[cells$j],
                        col_label = col_labels[cells$j],
                        stats, check.names = FALSE, stringsAsFactors = FALSE)
    list(table = table, rows = list(value = row_names, label = row_labels),
         cols = list(value = col_names, label = col_labels))
  })
  new_report("mstats_table_stat",
             list(table = result$table, statistic = statistic,
                  row = names(plain)[row_at], across = across,
                  var = if (!is.null(var_at)) names(plain)[var_at], by = by),
             result$reports)
}

# Numeric values with missing ones kept, so they stay aligned with the rows.
numeric_values_all <- function(x) {
  if (!column_class(x) %in% c("numeric", "logical")) return(NULL)
  as.numeric(unclass(x))
}

print.mstats_table_stat <- function(x, ...) {
  print_report(x, function(report, width) {
    table_stat_lines(report, x, width)
  })
}

table_stat_lines <- function(report, x, width) {
  table <- report$table
  if (!nrow(table)) return("no observations")
  names_of <- function(value, label) category_names(value, label)
  stats <- x$statistic
  heading <- function(s) switch(s, freq = "Freq.", percent = "Percent", s)
  show <- function(s, v) {
    if (s %in% c("freq", "n", "count")) format_values(v) else format_fixed(v, if (s == "percent") 2 else 3)
  }
  row_ids <- unique(table$row_value)
  col_ids <- unique(table$col_value)
  stub_names <- names_of(report$rows$value, report$rows$label)
  if (is.null(x$across)) {
    columns <- c(list(c(x$row, stub_names)),
                 lapply(stats, function(s) c(heading(s), show(s, table[[s]]))))
    return(table_lines(columns, width, left = integer(),
                       rules = if ("Total" %in% row_ids) nrow(table) - 1L
                               else integer()))
  }
  each <- length(stats)
  stub <- as.vector(rbind(stub_names, matrix("", each - 1L, length(stub_names))))
  heads <- names_of(report$cols$value, report$cols$label)
  columns <- lapply(col_ids, function(cv) {
    sub <- table[table$col_value == cv, , drop = FALSE]
    cells <- do.call(rbind, lapply(stats, function(s) show(s, sub[[s]])))
    c(heads[match(cv, col_ids)], as.vector(cells))
  })
  rules <- if ("Total" %in% row_ids) (length(row_ids) - 1L) * each else integer()
  c(if (each > 1L) {
      wrap_text(paste("Key:", paste(vapply(stats, heading, ""), collapse = ", ")), width)
    },
    wrap_text(paste("Columns:", x$across), width),
    table_lines(c(list(c(x$row, stub)), columns), width, left = integer(),
                rules = rules))
}
