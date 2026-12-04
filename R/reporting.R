# Stable data interfaces for analysis and publication tools.

report_table <- function(x) {
  if (!inherits(x, "mstats_report")) {
    stop("`x` must be an mStats report", call. = FALSE)
  }
  if (is.null(x$table)) {
    stop("this report has no table component", call. = FALSE)
  }
  x$table
}

report_stats <- function(x) {
  if (!inherits(x, "mstats_report")) {
    stop("`x` must be an mStats report", call. = FALSE)
  }
  if (is.null(x$stats)) {
    stop("this report has no statistics component", call. = FALSE)
  }
  x$stats
}

# broom generics are optional; NAMESPACE registers these methods when broom is
# installed, and neither method requires broom at run time.
tidy.mstats_fit <- function(x, conf.int = FALSE, conf.level = 0.95,
                            exponentiate = FALSE, ...) {
  if (!inherits(x, "mstats_fit")) {
    stop("`x` must be an mStats fitted model", call. = FALSE)
  }
  if (!is.logical(conf.int) || length(conf.int) != 1L || is.na(conf.int) ||
      !is.logical(exponentiate) || length(exponentiate) != 1L ||
      is.na(exponentiate)) {
    stop("`conf.int` and `exponentiate` must be TRUE or FALSE",
         call. = FALSE)
  }
  if (!is.numeric(conf.level) || length(conf.level) != 1L ||
      is.na(conf.level) || conf.level <= 0 || conf.level >= 1) {
    stop("`conf.level` must be between 0 and 1", call. = FALSE)
  }
  tab <- x$table
  required <- c("term", "estimate", "se", "statistic", "p", "lower", "upper")
  if (!all(required %in% names(tab))) {
    stop("the fitted model has no coefficient table", call. = FALSE)
  }

  estimate <- tab$estimate
  std.error <- tab$se
  # Some commands display exponentiated coefficients. Recover the link-scale
  # values before applying broom's explicit `exponentiate` option.
  if (isTRUE(x$eform)) {
    coefficient <- x$coefficients[match(tab$term, names(x$coefficients))]
    displayed_as_ratio <- !is.na(coefficient) & is.finite(estimate) &
      estimate > 0 & abs(log(estimate) - coefficient) < 1e-7
    estimate[displayed_as_ratio] <- log(estimate[displayed_as_ratio])
    std.error[displayed_as_ratio] <-
      std.error[displayed_as_ratio] / tab$estimate[displayed_as_ratio]
  }

  out <- data.frame(
    term = tab$term,
    estimate = estimate,
    std.error = std.error,
    statistic = tab$statistic,
    p.value = tab$p,
    stringsAsFactors = FALSE
  )

  if (conf.int) {
    critical <- if (is.finite(x$df) && x$df > 0) {
      stats::qt(1 - (1 - conf.level) / 2, df = x$df)
    } else {
      stats::qnorm(1 - (1 - conf.level) / 2)
    }
    out$conf.low <- estimate - critical * std.error
    out$conf.high <- estimate + critical * std.error
  }
  if (exponentiate) {
    out$estimate <- exp(out$estimate)
    if (conf.int) {
      out$conf.low <- exp(out$conf.low)
      out$conf.high <- exp(out$conf.high)
    }
    out$std.error <- out$std.error * out$estimate
  }
  out
}

glance.mstats_fit <- function(x, ...) {
  if (!inherits(x, "mstats_fit")) {
    stop("`x` must be an mStats fitted model", call. = FALSE)
  }
  s <- x$stats
  value <- function(name) {
    result <- s[[name]]
    if (is.null(result) || !length(result)) NA_real_ else as.numeric(result[[1]])
  }
  n <- value("n")
  ll <- value("ll")
  df <- length(x$coefficients)
  aic <- value("aic")
  bic <- value("bic")
  if (is.na(aic) && is.finite(ll)) aic <- -2 * ll + 2 * df
  if (is.na(bic) && is.finite(ll) && is.finite(n) && n > 0) {
    bic <- -2 * ll + log(n) * df
  }
  statistic <- value("chi2")
  if (is.na(statistic)) statistic <- value("f")
  r2 <- value("r2")
  adjusted <- value("r2_adjusted")
  if (is.na(r2)) r2 <- value("r2_pseudo")
  data.frame(
    nobs = n,
    logLik = ll,
    AIC = aic,
    BIC = bic,
    df = df,
    df.residual = if (is.na(value("df_residual"))) x$df else value("df_residual"),
    statistic = statistic,
    p.value = value("p"),
    r.squared = r2,
    adj.r.squared = adjusted,
    sigma = if (is.null(x$sigma)) NA_real_ else x$sigma,
    stringsAsFactors = FALSE
  )
}
