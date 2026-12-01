# ttest, prtest and their immediate forms, modelled on Stata.

# a numeric variable named by an argument, as plain numbers
numeric_column <- function(data, quo, name) {
  position <- epi_column(data, quo, name)
  if (!column_class(data[[position]]) %in% c("numeric", "logical")) {
    stop("'", name, "' must be numeric", call. = FALSE)
  }
  list(values = as.numeric(unclass(data[[position]])),
       name = names(data)[position], position = position)
}

# the two groups defined by a `by` variable
two_groups <- function(data, position, rows) {
  group <- categorise(data[[position]], names(data)[position], FALSE)
  present <- present_codes(group, rows, FALSE)
  if (length(present) != 2L) {
    stop("'by' must have exactly two groups, found ", length(present),
         call. = FALSE)
  }
  list(first = rows[group$code[rows] == present[1]],
       second = rows[group$code[rows] == present[2]],
       names = category_names(group$value, group$label)[present])
}

mean_row <- function(name, n, mean, sd, level) {
  se <- sd / sqrt(n)
  half <- if (isTRUE(n > 1)) {
    stats::qt(1 - (1 - level / 100) / 2, n - 1) * se
  } else NA_real_
  data.frame(variable = name, obs = n, mean = mean, se = se, sd = sd,
             lower = mean - half, upper = mean + half)
}

difference_row <- function(name, n, difference, se, df, level, sd = NA_real_) {
  half <- stats::qt(1 - (1 - level / 100) / 2, df) * se
  data.frame(variable = name, obs = n, mean = difference, se = se, sd = sd,
             lower = difference - half, upper = difference + half)
}

t_statistics <- function(t, df) {
  data.frame(t = t, df = df,
             p_lower = stats::pt(t, df),
             p = 2 * stats::pt(-abs(t), df),
             p_upper = stats::pt(t, df, lower.tail = FALSE))
}

one_sample_t <- function(name, n, mean, sd, mu, level) {
  se <- sd / sqrt(n)
  list(table = mean_row(name, n, mean, sd, level),
       stats = t_statistics((mean - mu) / se, if (n > 1) n - 1 else NA_real_),
       null = paste("mean =", format_values(mu)))
}

two_sample_t <- function(names, n, mean, sd, unequal, welch, level) {
  v <- sd^2
  difference <- mean[1] - mean[2]
  if (unequal || welch) {
    each <- v / n
    se <- sqrt(sum(each))
    df <- if (welch) {
      -2 + sum(each)^2 / sum(each^2 / (n + 1))
    } else sum(each)^2 / sum(each^2 / (n - 1))
  } else {
    df <- sum(n) - 2
    se <- sqrt(sum((n - 1) * v) / df * sum(1 / n))
  }
  total <- sum(n)
  pooled_mean <- sum(n * mean) / total
  pooled_sd <- sqrt(sum((n - 1) * v + n * (mean - pooled_mean)^2) /
                      (total - 1))
  table <- rbind(mean_row(names[1], n[1], mean[1], sd[1], level),
                 mean_row(names[2], n[2], mean[2], sd[2], level),
                 mean_row("Combined", total, pooled_mean, pooled_sd, level),
                 difference_row("diff", NA_real_, difference, se, df, level))
  list(table = table, stats = t_statistics(difference / se, df),
       null = "diff = 0", welch = welch, unequal = unequal)
}

paired_t <- function(names, x, y, level) {
  d <- x - y
  n <- length(d)
  one <- function(v, name) mean_row(name, length(v), or_na(v, mean(v)),
                                    sd_of(v), level)
  table <- rbind(one(x, names[1]), one(y, names[2]), one(d, "diff"))
  se <- sd_of(d) / sqrt(n)
  list(table = table,
       stats = t_statistics(or_na(d, mean(d)) / se,
                            if (n > 1) n - 1 else NA_real_),
       null = "mean(diff) = 0")
}

report_t <- function(report, level, kind = "mstats_ttest") {
  new_report(kind, list(table = report$table, stats = report$stats,
                        level = level), list(c(list(title = ""), report)))
}

ttest <- function(data, x, y = NULL, by = NULL, mu = NULL, unpaired = FALSE,
                  unequal = FALSE, welch = FALSE, level = 95) {
  check_data(data)
  check_flags(list(unpaired = unpaired, unequal = unequal, welch = welch))
  z_value(level)
  first <- numeric_column(data, rlang::enquo(x), "x")
  second <- if (!rlang::quo_is_null(rlang::enquo(y))) {
    numeric_column(data, rlang::enquo(y), "y")
  }
  by_at <- some_columns(data, rlang::enquo(by))
  forms <- c(!is.null(second), length(by_at) > 0L, !is.null(mu))
  if (sum(forms) != 1L) {
    stop("give exactly one of 'y', 'by' or 'mu'", call. = FALSE)
  }
  if (!is.null(mu) && (!is.numeric(mu) || length(mu) != 1L || is.na(mu))) {
    stop("'mu' must be one number", call. = FALSE)
  }
  independent <- length(by_at) > 0L || unpaired
  if ((unequal || welch) && !independent) {
    stop("'unequal' and 'welch' need two independent samples", call. = FALSE)
  }
  summarise_t <- function(a, b, names) {
    two_sample_t(names, c(length(a), length(b)),
                 c(or_na(a, mean(a)), or_na(b, mean(b))),
                 c(sd_of(a), sd_of(b)), unequal, welch, level)
  }
  present <- function(v) v[!is.na(v)]
  result <- by_group(data, function(rows) {
    if (length(by_at)) {
      rows <- rows[!is.na(first$values[rows])]
      groups <- two_groups(data, by_at, rows)
      summarise_t(first$values[groups$first], first$values[groups$second],
                  groups$names)
    } else if (!is.null(second)) {
      a <- first$values[rows]
      b <- second$values[rows]
      names <- c(first$name, second$name)
      if (unpaired) return(summarise_t(present(a), present(b), names))
      both <- !is.na(a) & !is.na(b)
      paired_t(names, a[both], b[both], level)
    } else {
      a <- present(first$values[rows])
      one_sample_t(first$name, length(a), or_na(a, mean(a)), sd_of(a), mu,
                   level)
    }
  })
  new_report("mstats_ttest",
             list(table = result$table,
                  stats = collect_stats(result$reports), level = level),
             result$reports)
}

check_numbers <- function(...) {
  values <- list(...)
  ok <- vapply(values, function(v) {
    is.numeric(v) && length(v) == 1L && is.finite(v)
  }, TRUE)
  if (!all(ok)) stop("every argument must be one finite number", call. = FALSE)
}

# ttesti(n, mean, sd, mu) or ttesti(n1, mean1, sd1, n2, mean2, sd2)
ttesti <- function(..., unequal = FALSE, welch = FALSE, level = 95) {
  values <- list(...)
  do.call(check_numbers, values)
  z_value(level)
  v <- unlist(values)
  if (length(v) == 4L) {
    report_t(one_sample_t("x", v[1], v[2], v[3], v[4], level), level)
  } else if (length(v) == 6L) {
    report_t(two_sample_t(c("x", "y"), v[c(1, 4)], v[c(2, 5)], v[c(3, 6)],
                          unequal, welch, level), level)
  } else {
    stop("give 4 numbers (one sample) or 6 (two samples)", call. = FALSE)
  }
}

print.mstats_ttest <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    s <- report$stats
    columns <- list(c("Variable", t$variable), c("Obs", format_values(t$obs)),
                    c("Mean", format_values(t$mean)),
                    c("Std. err.", format_values(t$se)),
                    c("Std. dev.", format_values(t$sd)),
                    c(paste0("[", x$level, "% CI"), format_values(t$lower)),
                    c("]", format_values(t$upper)))
    for (i in 2:5) columns[[i]][c(FALSE, is.na(t[[c("obs", "sd")[1 + (i == 5)]]]))] <- ""
    kind <- if (isTRUE(report$welch)) {
      "Welch's degrees of freedom"
    } else if (isTRUE(report$unequal)) {
      "Satterthwaite's degrees of freedom"
    } else "Degrees of freedom"
    lines <- c(
      paste("H0:", report$null),
      paste0("t = ", format_fixed(s$t, 4), "   ", kind, " = ",
             format_values(s$df)),
      paste0("Pr(T < t) = ", format_fixed(s$p_lower, 4)),
      paste0("Pr(|T| > |t|) = ", format_fixed(s$p, 4)),
      paste0("Pr(T > t) = ", format_fixed(s$p_upper, 4)))
    c(table_lines(columns, width, left = integer()),
      unlist(lapply(lines, fit_text, width = width)))
  })
}

# proportions ------------------------------------------------------------------

proportion_row <- function(name, n, p, level) {
  se <- sqrt(p * (1 - p) / n)
  z <- z_value(level)
  data.frame(variable = name, obs = n, mean = p, se = se, lower = p - z * se,
             upper = p + z * se)
}

z_statistics <- function(z) {
  data.frame(z = z, p_lower = stats::pnorm(z), p = 2 * stats::pnorm(-abs(z)),
             p_upper = stats::pnorm(z, lower.tail = FALSE))
}

one_sample_pr <- function(name, n, p, p0, level) {
  if (!is.numeric(p0) || length(p0) != 1L || is.na(p0) || p0 <= 0 || p0 >= 1) {
    stop("the null proportion must be between 0 and 1", call. = FALSE)
  }
  list(table = proportion_row(name, n, p, level),
       stats = z_statistics((p - p0) / sqrt(p0 * (1 - p0) / n)),
       null = paste("p =", format_values(p0)))
}

two_sample_pr <- function(names, n, p, level) {
  z <- z_value(level)
  difference <- p[1] - p[2]
  se <- sqrt(sum(p * (1 - p) / n))
  pooled <- sum(n * p) / sum(n)
  se0 <- sqrt(pooled * (1 - pooled) * sum(1 / n))
  table <- rbind(
    proportion_row(names[1], n[1], p[1], level),
    proportion_row(names[2], n[2], p[2], level),
    data.frame(variable = "diff", obs = NA_real_, mean = difference, se = se,
               lower = difference - z * se, upper = difference + z * se))
  stats <- z_statistics(divide(difference, se0))
  stats$se_null <- se0
  list(table = table, stats = stats, null = "diff = 0")
}

binary_values <- function(column) {
  values <- column$values
  if (any(!values %in% c(0, 1, NA))) {
    stop("'", column$name, "' must hold only 0 and 1", call. = FALSE)
  }
  values
}

prtest <- function(data, x, y = NULL, by = NULL, p = NULL, level = 95) {
  check_data(data)
  z_value(level)
  first <- numeric_column(data, rlang::enquo(x), "x")
  a_all <- binary_values(first)
  second <- if (!rlang::quo_is_null(rlang::enquo(y))) {
    numeric_column(data, rlang::enquo(y), "y")
  }
  b_all <- if (!is.null(second)) binary_values(second)
  by_at <- some_columns(data, rlang::enquo(by))
  if (sum(!is.null(second), length(by_at) > 0L, !is.null(p)) != 1L) {
    stop("give exactly one of 'y', 'by' or 'p'", call. = FALSE)
  }
  present <- function(v) v[!is.na(v)]
  compare <- function(a, b, names) {
    two_sample_pr(names, c(length(a), length(b)),
                  c(or_na(a, mean(a)), or_na(b, mean(b))), level)
  }
  result <- by_group(data, function(rows) {
    if (length(by_at)) {
      rows <- rows[!is.na(a_all[rows])]
      groups <- two_groups(data, by_at, rows)
      compare(a_all[groups$first], a_all[groups$second], groups$names)
    } else if (!is.null(second)) {
      compare(present(a_all[rows]), present(b_all[rows]),
              c(first$name, second$name))
    } else {
      a <- present(a_all[rows])
      one_sample_pr(first$name, length(a), or_na(a, mean(a)), p, level)
    }
  })
  stats <- lapply(result$reports, `[[`, "stats")
  new_report("mstats_prtest",
             list(table = result$table,
                  stats = if (length(stats)) do.call(rbind, stats),
                  level = level), result$reports)
}

# prtesti(n, p, p0) or prtesti(n1, p1, n2, p2); count = TRUE for counts
prtesti <- function(..., count = FALSE, level = 95) {
  values <- list(...)
  do.call(check_numbers, values)
  check_flags(list(count = count))
  v <- unlist(values)
  if (!length(v) %in% c(3L, 4L)) {
    stop("give 3 numbers (one sample) or 4 (two samples)", call. = FALSE)
  }
  if (length(v) == 3L) {
    if (count) v[2] <- v[2] / v[1]
    report <- function() one_sample_pr("x", v[1], v[2], v[3], level)
  } else {
    if (count) v[c(2, 4)] <- v[c(2, 4)] / v[c(1, 3)]
    report <- function() {
      two_sample_pr(c("x", "y"), v[c(1, 3)], v[c(2, 4)], level)
    }
  }
  if (any(v[c(2, if (length(v) == 4L) 4)] < 0 |
          v[c(2, if (length(v) == 4L) 4)] > 1)) {
    stop("proportions must be between 0 and 1", call. = FALSE)
  }
  report_t(report(), level, "mstats_prtest")
}

print.mstats_prtest <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    s <- report$stats
    columns <- list(c("Variable", t$variable), c("Obs", format_values(t$obs)),
                    c("Mean", format_values(t$mean)),
                    c("Std. err.", format_values(t$se)),
                    c(paste0("[", x$level, "% CI"), format_values(t$lower)),
                    c("]", format_values(t$upper)))
    lines <- c(
      paste("H0:", report$null),
      paste0("z = ", format_fixed(s$z, 4)),
      paste0("Pr(Z < z) = ", format_fixed(s$p_lower, 4)),
      paste0("Pr(|Z| > |z|) = ", format_fixed(s$p, 4)),
      paste0("Pr(Z > z) = ", format_fixed(s$p_upper, 4)))
    c(table_lines(columns, width, left = integer()),
      unlist(lapply(lines, fit_text, width = width)))
  })
}
