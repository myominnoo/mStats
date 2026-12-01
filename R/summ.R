# summ: modelled on Stata's `summarize`.

summ <- function(data, ..., detail = FALSE, separator = 5) {
  check_data(data)
  check_flags(list(detail = detail))
  check_count(separator, "separator")
  positions <- report_columns(data, select_columns(data, ...), group_rows(data))
  result <- by_group(data, function(rows) {
    table <- lapply(positions, function(i) {
      summary_row(data[[i]], names(data)[i], rows, detail)
    })
    empty <- summary_row(numeric(), "", integer(), detail)[0, ]
    list(table = do.call(rbind, c(list(empty), table)),
         labels = vapply(positions, function(i) text_label(data[[i]]),
                         character(1)))
  })
  new_report("mstats_summ",
             list(table = result$table, detail = detail,
                  separator = separator),
             result$reports)
}

check_count <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 ||
      x != round(x)) {
    stop("'", name, "' must be a whole number, 0 or more", call. = FALSE)
  }
}

summary_row <- function(x, name, rows, detail) {
  values <- numeric_values(x)
  if (!is.null(values)) {
    values <- as.numeric(unclass(x))[rows]
    values <- values[!is.na(values)]
  }
  row <- data.frame(
    variable = name, obs = length(values),
    mean = or_na(values, mean(values)), sd = sd_of(values),
    min = or_na(values, min(values)), max = or_na(values, max(values))
  )
  if (!detail) return(row)
  sorted <- sort(as.numeric(values))
  extremes <- c(sorted[1:4], sorted[length(sorted) - 3:0])
  extremes[is.na(extremes)] <- NA_real_
  if (length(sorted) < 4L) {
    extremes <- c(sorted[1:4], rep(NA_real_, 4L - length(sorted)), sorted)
  }
  row$sum <- or_na(values, sum(values))
  row$variance <- sd_of(values)^2
  row$skewness <- skewness_of(values)
  row$kurtosis <- kurtosis_of(values)
  points <- c(1, 5, 10, 25, 50, 75, 90, 95, 99)
  row[paste0("p", points)] <- as.list(percentile(values, points))
  row[c(paste0("smallest", 1:4), paste0("largest", 4:1))] <-
    as.list(extremes)
  row
}

sd_of <- function(x) if (length(x) > 1L) sd(x) else NA_real_

print.mstats_summ <- function(x, ...) {
  print_report(x, function(report, width) {
    if (x$detail) {
      unlist(lapply(seq_len(nrow(report$table)), function(i) {
        summary_detail(report$table[i, ], report$labels[i], width)
      }))
    } else {
      summary_table(report$table, x$separator, width)
    }
  })
}

summary_table <- function(table, separator, width) {
  columns <- list(
    c("Variable", abbreviate_name(table$variable, 12L)),
    c("Obs", format_values(table$obs)),
    c("Mean", format_values(table$mean)),
    c("Std. dev.", format_values(table$sd)),
    c("Min", format_values(table$min)),
    c("Max", format_values(table$max))
  )
  # as in Stata, a variable without observations shows only its count
  for (i in 3:6) columns[[i]][c(FALSE, table$obs == 0L)] <- ""
  rules <- if (separator > 0) {
    which(seq_len(nrow(table)) %% separator == 0)
  } else integer()
  table_lines(columns, width, left = integer(), rules = rules)
}

summary_detail <- function(row, label, width) {
  title <- if (nzchar(label)) label else row$variable
  if (row$obs == 0L) {
    return(c("", wrap_text(paste(row$variable, "- no observations"), width)))
  }
  value <- function(name) format_values(row[[name]])
  points <- c("p1", "p5", "p10", "p25", "p50", "p75", "p90", "p95", "p99")
  percent <- paste0(sub("p", "", points), "%")
  percentiles <- vapply(points, value, character(1))
  extreme <- c(vapply(paste0("smallest", 1:4), value, character(1)),
               vapply(paste0("largest", 4:1), value, character(1)))
  statistic <- c("Obs", "Sum", "Mean", "Std. dev.", "Variance", "Skewness",
                 "Kurtosis")
  amount <- vapply(c("obs", "sum", "mean", "sd", "variance", "skewness",
                     "kurtosis"), value, character(1))

  left <- list(c("", percent[1:5], "", percent[6:9]),
               c("Percentiles", percentiles[1:5], "", percentiles[6:9]),
               c("Smallest", extreme[1:4], "", "Largest", extreme[5:8]))
  right <- list(c("", "", "", statistic[1:2], statistic[3:4], "",
                  statistic[5:7]),
                c("", "", "", amount[1:2], amount[3:4], "", amount[5:7]))
  left <- lapply(left, pad, side = "left")
  right <- list(pad(right[[1]]), pad(right[[2]], "left"))
  lines <- paste(left[[1]], left[[2]], left[[3]], "  ", right[[1]],
                 right[[2]], sep = "  ")
  if (max(text_width(lines)) > width) {
    # narrow console: one statistic per line
    names <- c(statistic, percent, paste("Smallest", 1:4),
               paste("Largest", 4:1))
    lines <- paste(pad(names), pad(c(amount, percentiles, extreme), "left"),
                   sep = "  ")
    lines <- shorten_hard(lines, width)
  }
  rule <- strrep("-", min(width, max(text_width(lines))))
  c("", wrap_text(title, width), rule, trimws(lines, "right"), rule)
}
