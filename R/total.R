# Estimate unweighted population totals, modelled on Stata's `total`.

total <- function(data, ..., by = NULL, level = 95) {
  check_data(data)
  z_value(level)
  grouped <- group_rows(data)
  by_at <- some_columns(data, rlang::enquo(by))
  by_at <- setdiff(by_at, match(names(grouped$keys), names(data)))
  selected <- report_columns(data, select_columns(data, ...), grouped)
  selected <- setdiff(selected, by_at)
  if (!length(selected)) stop("select at least one numeric variable",
                              call. = FALSE)
  for (i in selected) {
    x <- data[[i]]
    if (!(is.numeric(x) && !is.complex(x)) && !is.logical(x)) {
      stop("'", names(data)[i], "' must be numeric", call. = FALSE)
    }
    if (any(!is.finite(x) & !is.na(x))) {
      stop("'", names(data)[i], "' cannot contain infinite values",
           call. = FALSE)
    }
  }

  result <- by_group(data, function(rows) {
    over_groups <- list(rows)
    over_labels <- ""
    if (length(by_at)) {
      keys <- data[rows, by_at, drop = FALSE]
      complete <- stats::complete.cases(keys)
      rows <- rows[complete]
      if (length(rows)) {
        keys <- data[rows, by_at, drop = FALSE]
        id <- interaction(keys, drop = TRUE, lex.order = TRUE, sep = "\034")
        over_groups <- split(rows, id, drop = TRUE)
        over_labels <- vapply(over_groups, function(members) {
          first <- members[1]
          paste(paste0(names(data)[by_at], " = ",
                       vapply(by_at, function(j) {
                         value_label_text(data[[j]], data[[j]][first])
                       }, character(1))), collapse = ", ")
        }, character(1))
      } else {
        over_groups <- list()
        over_labels <- character()
      }
    }
    tables <- lapply(selected, function(i) {
      do.call(rbind, lapply(seq_along(over_groups), function(g) {
        members <- over_groups[[g]]
        x <- as.numeric(data[[i]][members])
        x <- x[!is.na(x)]
        n <- length(x)
        estimate <- sum(x)
        se <- if (n > 1L) sqrt(n * stats::var(x)) else NA_real_
        critical <- if (n > 1L) stats::qt(1 - (1 - level / 100) / 2,
                                           df = n - 1L) else NA_real_
        data.frame(variable = names(data)[i], over = over_labels[g], obs = n,
                   total = estimate, se = se,
                   lower = estimate - critical * se,
                   upper = estimate + critical * se,
                   stringsAsFactors = FALSE)
      }))
    })
    empty <- data.frame(variable = character(), over = character(),
                        obs = integer(), total = numeric(), se = numeric(),
                        lower = numeric(), upper = numeric())
    list(table = if (length(tables) && any(vapply(
      tables, function(x) if (is.null(x)) 0L else nrow(x), integer(1)
    ))) do.call(rbind, tables) else empty,
    stats = data.frame(observations = length(rows)))
  })
  new_report("mstats_total",
             list(table = result$table,
                  stats = if (length(result$reports)) do.call(
                    rbind, lapply(result$reports, `[[`, "stats")) else
                    data.frame(observations = integer()),
                  level = level), result$reports)
}

print.mstats_total <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    columns <- list(c("Variable", t$variable))
    if (any(nzchar(t$over))) columns <- c(columns, list(c("Over", t$over)))
    columns <- c(columns, list(c("Obs", format_values(t$obs)),
                               c("Total", format_values(t$total)),
                               c("Std. err.", format_values(t$se)),
                               c(paste0("[", x$level, "% CI lower"),
                                 format_values(t$lower)),
                               c(paste0("[", x$level, "% CI upper"),
                                 format_values(t$upper))))
    table_lines(columns, width)
  })
}
