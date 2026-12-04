# Ratio of sample totals, modelled on Stata's `ratio`.

ratio <- function(data, numerator, denominator, by = NULL, level = 95) {
  check_data(data)
  z_value(level)
  y <- numeric_column(data, rlang::enquo(numerator), "numerator")
  x <- numeric_column(data, rlang::enquo(denominator), "denominator")
  if (any(!is.finite(y$values) & !is.na(y$values)) ||
      any(!is.finite(x$values) & !is.na(x$values))) {
    stop("numerator and denominator cannot contain infinite values",
         call. = FALSE)
  }
  grouped <- group_rows(data)
  by_at <- some_columns(data, rlang::enquo(by))
  by_at <- setdiff(by_at, match(names(grouped$keys), names(data)))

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
    estimates <- lapply(seq_along(over_groups), function(g) {
      members <- over_groups[[g]]
      keep <- !is.na(y$values[members]) & !is.na(x$values[members])
      y_value <- y$values[members][keep]
      x_value <- x$values[members][keep]
      n <- length(y_value)
      y_total <- sum(y_value)
      x_total <- sum(x_value)
      estimate <- if (x_total == 0) NA_real_ else y_total / x_total
      se <- if (n > 1L && is.finite(estimate)) {
        sqrt(n * stats::var(y_value - estimate * x_value)) / abs(x_total)
      } else NA_real_
      critical <- if (n > 1L) stats::qt(1 - (1 - level / 100) / 2,
                                       df = n - 1L) else NA_real_
      data.frame(numerator = y$name, denominator = x$name,
                 over = over_labels[g], obs = n, ratio = estimate, se = se,
                 lower = estimate - critical * se,
                 upper = estimate + critical * se,
                 stringsAsFactors = FALSE)
    })
    empty <- data.frame(numerator = character(), denominator = character(),
                        over = character(), obs = integer(), ratio = numeric(),
                        se = numeric(), lower = numeric(), upper = numeric())
    list(table = if (length(estimates)) do.call(rbind, estimates) else empty,
         stats = data.frame(observations = sum(!is.na(y$values[rows]) &
                                                !is.na(x$values[rows]))))
  })
  new_report("mstats_ratio",
             list(table = result$table,
                  stats = if (length(result$reports)) do.call(
                    rbind, lapply(result$reports, `[[`, "stats")) else
                    data.frame(observations = integer()),
                  level = level), result$reports)
}

print.mstats_ratio <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    columns <- list(c("Ratio", paste(t$numerator, "/", t$denominator)))
    if (any(nzchar(t$over))) columns <- c(columns, list(c("Over", t$over)))
    columns <- c(columns, list(c("Obs", format_values(t$obs)),
                               c("Estimate", format_values(t$ratio)),
                               c("Linearized SE", format_values(t$se)),
                               c(paste0("[", x$level, "% CI lower"),
                                 format_values(t$lower)),
                               c(paste0("[", x$level, "% CI upper"),
                                 format_values(t$upper))))
    table_lines(columns, width)
  })
}
