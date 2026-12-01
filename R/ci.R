# ci_means, ci_proportions, ci_variances and immediate forms: Stata's `ci`.

interval_row <- function(variable, obs, estimate, se, lower, upper,
                         one_sided = FALSE) {
  data.frame(variable = variable, obs = obs, estimate = estimate, se = se,
             lower = lower, upper = upper, one_sided = one_sided)
}

mean_interval <- function(name, n, mean, sd, level) {
  m <- mean_row(name, n, mean, sd, level)
  interval_row(name, n, m$mean, m$se, m$lower, m$upper)
}

# exact Poisson limits for `events` seen over `exposure`
poisson_interval <- function(name, events, exposure, level) {
  tail <- (1 - level / 100) / 2
  rate <- divide(events, exposure)
  lower <- if (events > 0) stats::qchisq(tail, 2 * events) / 2 else 0
  # with no events the interval is one-sided at half the error rate
  upper <- stats::qchisq(1 - tail, 2 * events + 2) / 2
  interval_row(name, exposure, rate, sqrt(rate / exposure), lower / exposure,
               upper / exposure, events == 0)
}

proportion_interval <- function(name, k, n, method, level) {
  p <- divide(k, n)
  z <- z_value(level)
  tail <- (1 - level / 100) / 2
  limits <- if (!isTRUE(n > 0)) c(NA_real_, NA_real_) else switch(method,
    exact = binomial_exact(k, n, level),
    wald = p + c(-1, 1) * z * sqrt(p * (1 - p) / n),
    wilson = (k + z^2 / 2 +
                c(-1, 1) * z * sqrt(n * p * (1 - p) + z^2 / 4)) / (n + z^2),
    agresti = {
      m <- n + z^2
      q <- (k + z^2 / 2) / m
      q + c(-1, 1) * z * sqrt(q * (1 - q) / m)
    },
    jeffreys = c(if (k == 0) 0 else stats::qbeta(tail, k + 0.5, n - k + 0.5),
                 if (k == n) 1 else {
                   stats::qbeta(1 - tail, k + 0.5, n - k + 0.5)
                 }))
  interval_row(name, n, p, sqrt(p * (1 - p) / n), limits[1], limits[2],
               method == "exact" && isTRUE(k == 0 || k == n))
}

variance_interval <- function(name, n, variance, sd, bonett, kurtosis, level) {
  tail <- (1 - level / 100) / 2
  z <- z_value(level)
  limits <- c(NA_real_, NA_real_)
  if (isTRUE(n > 1) && !bonett) {
    limits <- (n - 1) * variance / stats::qchisq(c(1 - tail, tail), n - 1)
  } else if (isTRUE(n > 4) && is.finite(kurtosis)) {
    c_n <- n / (n - z)
    se <- c_n * sqrt((kurtosis - (n - 3) / n) / (n - 1))
    limits <- exp(log(c_n * variance) + c(-1, 1) * z * se)
  }
  if (sd) {
    interval_row(name, n, sqrt(variance), NA_real_, sqrt(limits[1]),
                 sqrt(limits[2]))
  } else {
    interval_row(name, n, variance, NA_real_, limits[1], limits[2])
  }
}

# Bonett's kurtosis estimate, centred on a trimmed mean
bonett_kurtosis <- function(x) {
  n <- length(x)
  if (n <= 4L) return(NA_real_)
  centre <- mean(x, trim = 1 / (2 * sqrt(n - 4)))
  n * sum((x - centre)^4) / sum((x - mean(x))^2)^2
}

ci_report <- function(table, level, kind, method) {
  new_report("mstats_ci",
             list(table = table, level = level, kind = kind, method = method),
             list(list(title = "", table = table)))
}

# one row per variable (and group), computed by `row(values, name, rows)`
ci_data <- function(data, selected, row, level, kind, method) {
  positions <- report_columns(data, selected, group_rows(data))
  positions <- positions[vapply(positions, function(i) {
    column_class(data[[i]]) %in% c("numeric", "logical")
  }, TRUE)]
  result <- by_group(data, function(rows) {
    pieces <- lapply(positions, function(i) {
      row(as.numeric(unclass(data[[i]]))[rows], names(data)[i], rows)
    })
    empty <- interval_row("", 0, 0, 0, 0, 0)[0, ]
    list(table = do.call(rbind, c(list(empty), pieces)))
  })
  new_report("mstats_ci",
             list(table = result$table, level = level, kind = kind,
                  method = method), result$reports)
}

ci_means <- function(data, ..., poisson = FALSE, exposure = NULL,
                     level = 95) {
  check_data(data)
  check_flags(list(poisson = poisson))
  z_value(level)
  selected <- select_columns(data, ...)
  time <- if (!rlang::quo_is_null(rlang::enquo(exposure))) {
    column <- numeric_column(data, rlang::enquo(exposure), "exposure")
    poisson <- TRUE
    if (!is.null(selected)) selected <- setdiff(selected, column$position)
    column$values
  }
  ci_data(data, selected, function(values, name, rows) {
    t <- if (is.null(time)) rep(1, length(values)) else time[rows]
    keep <- !is.na(values) & !is.na(t)
    values <- values[keep]
    if (poisson) {
      if (any(values < 0)) {
        stop("'", name, "' cannot be negative with 'poisson'", call. = FALSE)
      }
      poisson_interval(name, sum(values), sum(t[keep]), level)
    } else {
      mean_interval(name, length(values), or_na(values, mean(values)),
                    sd_of(values), level)
    }
  }, level, if (poisson) "poisson" else "mean",
  if (poisson) "Poisson exact" else "")
}

proportion_method <- function(exact, wald, wilson, agresti, jeffreys) {
  flags <- list(exact = exact, wald = wald, wilson = wilson,
                agresti = agresti, jeffreys = jeffreys)
  check_flags(flags)
  chosen <- names(which(unlist(flags)))
  if (length(chosen) > 1L) {
    stop("choose one kind of interval", call. = FALSE)
  }
  if (length(chosen)) chosen else "exact"
}

ci_proportions <- function(data, ..., exact = FALSE, wald = FALSE,
                           wilson = FALSE, agresti = FALSE, jeffreys = FALSE,
                           level = 95) {
  check_data(data)
  z_value(level)
  method <- proportion_method(exact, wald, wilson, agresti, jeffreys)
  selected <- select_columns(data, ...)
  positions <- report_columns(data, selected, group_rows(data))
  binary <- positions[vapply(positions, function(i) {
    column_class(data[[i]]) %in% c("numeric", "logical") &&
      all(as.numeric(unclass(data[[i]])) %in% c(0, 1, NA))
  }, TRUE)]
  if (!length(binary)) stop("no 0/1 variables", call. = FALSE)
  ci_data(data, binary, function(values, name, rows) {
    values <- values[!is.na(values)]
    proportion_interval(name, sum(values), length(values), method, level)
  }, level, "proportion", method)
}

ci_variances <- function(data, ..., sd = FALSE, bonett = FALSE, level = 95) {
  check_data(data)
  check_flags(list(sd = sd, bonett = bonett))
  z_value(level)
  ci_data(data, select_columns(data, ...), function(values, name, rows) {
    values <- values[!is.na(values)]
    variance_interval(name, length(values), sd_of(values)^2, sd, bonett,
                      bonett_kurtosis(values), level)
  }, level, if (sd) "sd" else "variance", if (bonett) "Bonett" else "")
}

cii_means <- function(n, mean, sd, poisson = FALSE, level = 95) {
  check_flags(list(poisson = poisson))
  z_value(level)
  if (poisson) {
    # cii_means(exposure, events, poisson = TRUE)
    check_numbers(n, mean)
    ci_report(poisson_interval("x", mean, n, level), level, "poisson",
              "Poisson exact")
  } else {
    check_numbers(n, mean, sd)
    ci_report(mean_interval("x", n, mean, sd, level), level, "mean", "")
  }
}

cii_proportions <- function(n, k, exact = FALSE, wald = FALSE, wilson = FALSE,
                            agresti = FALSE, jeffreys = FALSE, level = 95) {
  check_numbers(n, k)
  method <- proportion_method(exact, wald, wilson, agresti, jeffreys)
  # as in Stata, a value between 0 and 1 is a proportion rather than a count
  if (k > 0 && k < 1) k <- k * n
  if (k < 0 || k > n) stop("'k' must lie between 0 and 'n'", call. = FALSE)
  ci_report(proportion_interval("x", k, n, method, level), level,
            "proportion", method)
}

cii_variances <- function(n, variance, kurtosis = NULL, sd = FALSE,
                          bonett = FALSE, level = 95) {
  check_numbers(n, variance)
  check_flags(list(sd = sd, bonett = bonett))
  if (bonett && is.null(kurtosis)) {
    stop("'bonett' needs the kurtosis", call. = FALSE)
  }
  # with sd = TRUE the second argument is a standard deviation
  if (sd) variance <- variance^2
  ci_report(variance_interval("x", n, variance, sd, bonett,
                              if (is.null(kurtosis)) NA_real_ else kurtosis,
                              level), level, if (sd) "sd" else "variance",
            if (bonett) "Bonett" else "")
}

print.mstats_ci <- function(x, ...) {
  heads <- switch(x$kind, mean = c("Obs", "Mean"),
                  poisson = c("Exposure", "Mean"),
                  proportion = c("Obs", "Proportion"),
                  variance = c("Obs", "Variance"), sd = c("Obs", "Std. dev."))
  print_report(x, function(report, width) {
    t <- report$table
    columns <- list(c("Variable", t$variable),
                    c(heads[1], format_values(t$obs)),
                    c(heads[2], format_values(t$estimate)))
    if (!x$kind %in% c("variance", "sd")) {
      columns <- c(columns, list(c("Std. err.", format_values(t$se))))
    }
    columns <- c(columns, list(
      c(paste0("[", x$level, "% CI"), format_values(t$lower)),
      c("]", paste0(format_values(t$upper),
                    ifelse(t$one_sided, "*", "")))))
    c(if (nzchar(x$method)) x$method,
      table_lines(columns, width, left = integer()),
      if (any(t$one_sided)) {
        fit_text(paste0("(*) one-sided, ", 100 - (100 - x$level) / 2,
                        "% interval"), width)
      })
  })
}
