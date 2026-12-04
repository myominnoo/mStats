# Brier score decomposition, modelled on Stata's [R] brier.

brier <- function(data, outcome, forecast, group = 10) {
  check_data(data)
  if (!is.numeric(group) || length(group) != 1L || is.na(group) ||
      !is.finite(group) || group < 1 || group != floor(group)) {
    stop("'group' must be one positive integer", call. = FALSE)
  }
  y_name <- some_columns(data, rlang::enquo(outcome))
  f_name <- some_columns(data, rlang::enquo(forecast))
  if (length(y_name) != 1L || length(f_name) != 1L) {
    stop("name one binary outcome and one forecast probability", call. = FALSE)
  }
  y_raw <- data[[y_name]]
  f_raw <- data[[f_name]]
  if (!(is.numeric(y_raw) || is.logical(y_raw)) ||
      !(is.numeric(f_raw) && !is.complex(f_raw))) {
    stop("outcome must be binary numeric or logical; forecast must be numeric",
         call. = FALSE)
  }
  if (any(!is.na(y_raw) & !y_raw %in% c(0, 1))) {
    stop("outcome must contain only 0, 1, or missing values", call. = FALSE)
  }
  if (any(!is.na(f_raw) & (!is.finite(f_raw) | f_raw < 0 | f_raw > 1))) {
    stop("forecast values must be finite probabilities between 0 and 1",
         call. = FALSE)
  }

  result <- by_group(data, function(rows) {
    keep <- !is.na(y_raw[rows]) & !is.na(f_raw[rows])
    y <- as.numeric(y_raw[rows][keep])
    f <- as.numeric(f_raw[rows][keep])
    n <- length(y)
    if (n < 2L || !any(y == 1) || !any(y == 0)) {
      stop("each analysis group needs at least two observations and both outcome values",
           call. = FALSE)
    }
    ybar <- mean(y)
    fbar <- mean(f)
    brier_score <- mean((y - f)^2)
    expected <- mean(f * (1 - f))
    variance <- sum(f * (1 - f) * (1 - 2 * f)^2) / n^2
    z <- (brier_score - expected) / sqrt(variance)
    p <- stats::pnorm(z, lower.tail = FALSE)
    parts <- delong_parts(f, y == 1, rep(1, n))
    roc_test <- stats::wilcox.test(f[y == 1], f[y == 0],
                                   alternative = "greater", exact = FALSE,
                                   correct = FALSE)

    # Stata's xtile-style groups use empirical quantile cutpoints; a tie at a
    # boundary stays on the lower side and is never divided between groups.
    breaks <- if (group > 1L) stats::quantile(
      f, probs = seq_len(group - 1L) / group, type = 1, names = FALSE
    ) else numeric()
    breaks <- unique(breaks)
    bin <- findInterval(f, breaks, left.open = TRUE) + 1L
    bins <- split(seq_len(n), bin)
    grouped <- lapply(bins, function(i) {
      c(n = length(i), f = mean(f[i]), d = mean(y[i]))
    })
    nk <- vapply(grouped, `[[`, numeric(1), "n")
    fk <- vapply(grouped, `[[`, numeric(1), "f")
    dk <- vapply(grouped, `[[`, numeric(1), "d")
    # split() may sort group labels; match the group vector to its names.
    fit_group <- vapply(seq_len(n), function(i) {
      fk[match(as.character(bin[i]), names(bins))]
    }, numeric(1))
    brier_s <- mean((y - fit_group)^2)
    sanders <- sum(nk * dk * (1 - dk)) / n
    oiv <- ybar * (1 - ybar)
    murphy <- sum(nk * (dk - ybar)^2) / n
    relinsm <- sum(nk * (dk - fk)^2) / n
    var_f <- mean((f - fbar)^2)
    f0 <- mean(f[y == 0])
    f1 <- mean(f[y == 1])
    # The minimum variance retains only variation between the two outcome-
    # specific mean forecasts; the remaining within-outcome variation is excess.
    var_fmin <- ((1 - ybar) * (f0 - fbar)^2 +
                 ybar * (f1 - fbar)^2)
    var_fex <- var_f - var_fmin
    relinla <- (fbar - ybar)^2
    cov_2f <- 2 * (f1 - f0) * ybar * (1 - ybar)
    correlation <- if (stats::sd(y) > 0 && stats::sd(f) > 0) {
      stats::cor(y, f)
    } else NA_real_
    tab <- data.frame(
      observations = n, groups = length(bins), mean_outcome = ybar,
      mean_forecast = fbar, correlation = correlation,
      roc_area = parts$area, roc_p = unname(roc_test$p.value),
      brier = brier_score, spiegelhalter_z = z, spiegelhalter_p = p,
      brier_s = brier_s, sanders = sanders, oiv = oiv, murphy = murphy,
      relinsm = relinsm, var_f = var_f, var_fex = var_fex,
      var_fmin = var_fmin, relinla = relinla, cov_2f = cov_2f
    )
    list(table = tab, stats = data.frame(observations = n))
  })
  new_report("mstats_brier",
             list(table = result$table, stats = if (length(result$reports)) {
               do.call(rbind, lapply(result$reports, `[[`, "stats"))
             } else data.frame(observations = integer()),
             group = as.integer(group)), result$reports)
}

print.mstats_brier <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    labels <- c("Mean outcome", "Mean forecast", "Correlation", "ROC area",
                "ROC p-value", "Brier score", "Spiegelhalter z",
                "Spiegelhalter p-value", "Sanders-modified Brier score",
                "Sanders resolution", "Outcome index variance",
                "Murphy resolution", "Reliability-in-the-small",
                "Forecast variance", "Excess forecast variance",
                "Minimum forecast variance", "Reliability-in-the-large",
                "2*Forecast-Outcome-Covar")
    values <- unlist(t[1, c("mean_outcome", "mean_forecast", "correlation",
                            "roc_area", "roc_p", "brier", "spiegelhalter_z",
                            "spiegelhalter_p", "brier_s", "sanders", "oiv",
                            "murphy", "relinsm", "var_f", "var_fex",
                            "var_fmin", "relinla", "cov_2f")], use.names = FALSE)
    table_lines(list(c("Statistic", labels), c("Value", format_values(values))),
                width)
  })
}
