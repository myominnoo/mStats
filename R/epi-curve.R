# epi_curve: counts of onsets by time interval, for an epidemic curve.
#
# Group the data first to split the counts by a second variable. Every
# interval between the first and last onset is listed, including those with
# no cases, so the table plots as a continuous curve.

epi_curve <- function(data, onset, interval = "day") {
  check_data(data)
  interval <- match.arg(interval, c("hour", "day", "week", "month", "year"))
  plain <- if (inherits(data, "grouped_df")) dplyr::ungroup(data) else data
  at <- unname(tidyselect::eval_select(rlang::enquo(onset), plain))
  if (length(at) != 1L) {
    stop("`onset` must name exactly one variable", call. = FALSE)
  }
  x <- plain[[at]]
  if (!inherits(x, c("Date", "POSIXct"))) {
    stop("`onset` must be a date or date-time variable", call. = FALSE)
  }
  if (inherits(x, "Date") && interval == "hour") {
    stop("`onset` has dates only; use interval = \"day\" or longer",
         call. = FALSE)
  }
  starts <- interval_start(x, interval)
  if (all(is.na(starts))) stop("`onset` has no observed values", call. = FALSE)
  grid <- interval_grid(starts, interval)
  by <- if (inherits(data, "grouped_df")) dplyr::group_vars(data) else character()

  result <- by_group(data, function(rows) {
    seen <- starts[rows]
    counts <- as.integer(table(factor(as.character(seen[!is.na(seen)]),
                                      levels = as.character(grid))))
    table <- data.frame(period = grid, cases = counts,
                        cumulative = cumsum(counts))
    list(table = table, missing = sum(is.na(seen)))
  })
  new_report("mstats_epi_curve",
             list(table = result$table, interval = interval,
                  onset = names(plain)[at], by = by,
                  n_missing = sum(is.na(starts))),
             result$reports)
}

# First moment of the interval that holds each value.
interval_start <- function(x, interval) {
  if (inherits(x, "Date")) {
    out <- switch(interval,
      day = x,
      week = x - ((as.integer(format(x, "%u")) - 1L)),
      month = as.Date(format(x, "%Y-%m-01")),
      year = as.Date(format(x, "%Y-01-01")))
    return(out)
  }
  tz <- attr(x, "tzone")
  if (is.null(tz)) tz <- ""
  d <- as.POSIXlt(x, tz = tz)
  out <- switch(interval,
    hour = as.POSIXct(format(x, "%Y-%m-%d %H:00:00", tz = tz), tz = tz),
    day = as.POSIXct(format(x, "%Y-%m-%d", tz = tz), tz = tz),
    week = as.POSIXct(format(x - (as.integer(format(x, "%u", tz = tz)) - 1L) * 86400,
                             "%Y-%m-%d", tz = tz), tz = tz),
    month = as.POSIXct(format(x, "%Y-%m-01", tz = tz), tz = tz),
    year = as.POSIXct(format(x, "%Y-01-01", tz = tz), tz = tz))
  out
}

# Every interval start from the first to the last observed one.
interval_grid <- function(starts, interval) {
  first <- min(starts, na.rm = TRUE)
  last <- max(starts, na.rm = TRUE)
  step <- switch(interval, hour = "hour", day = "day", week = "week",
                 month = "month", year = "year")
  seq(first, last, by = step)
}

print.mstats_epi_curve <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    columns <- list(c(x$interval, format(t$period)),
                    c("Cases", format_values(t$cases)),
                    c("Cumulative", format_values(t$cumulative)))
    c(wrap_text(paste0("Onsets by ", x$interval, ": ", x$onset), width),
      table_lines(columns, width, left = 1L),
      if (report$missing > 0L) {
        paste0("(", report$missing, " observations with missing onset)")
      })
  })
}
