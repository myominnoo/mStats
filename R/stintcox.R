# Semiparametric Cox regression for single-record interval-censored data.
utils::globalVariables(".stint_y")

stintcox <- function(data, lower, upper, ..., bs_samples = 100L,
                     weight = NULL, nohr = FALSE, level = 95) {
  check_flags(list(nohr = nohr))
  z_value(level)
  if (!requireNamespace("icenReg", quietly = TRUE)) {
    stop("install the optional 'icenReg' package to use stintcox()",
         call. = FALSE)
  }
  if (!is.numeric(bs_samples) || length(bs_samples) != 1L ||
      is.na(bs_samples) || bs_samples < 0 || bs_samples != as.integer(bs_samples)) {
    stop("'bs_samples' must be a nonnegative integer", call. = FALSE)
  }
  check_data(data)
  lower_quo <- rlang::enquo(lower)
  upper_quo <- rlang::enquo(upper)
  lower_name <- epi_column(data, lower_quo, "lower")
  upper_name <- epi_column(data, upper_quo, "upper")
  if (identical(lower_name, upper_name)) {
    stop("'lower' and 'upper' must be different variables", call. = FALSE)
  }
  lo <- plain_column(data[[lower_name]])
  hi <- plain_column(data[[upper_name]])
  if (!is.numeric(lo) || !is.numeric(hi)) {
    stop("interval endpoints must be numeric", call. = FALSE)
  }
  if (any(lo < 0, na.rm = TRUE) || any(hi <= 0, na.rm = TRUE)) {
    stop("finite interval endpoints must be nonnegative and upper endpoints positive",
         call. = FALSE)
  }
  keep <- !(is.na(lo) & is.na(hi)) & !(lo == 0 & is.na(hi))
  if (!any(keep)) stop("no observations with interval endpoints", call. = FALSE)
  work <- data[keep, , drop = FALSE]
  lo <- lo[keep]
  hi <- hi[keep]
  if (any(lo > hi, na.rm = TRUE)) {
    stop("lower endpoints cannot exceed upper endpoints", call. = FALSE)
  }
  lo[is.na(lo) | lo == 0] <- 0
  hi[is.na(hi)] <- Inf
  narrow <- is.finite(hi) & hi > lo & hi - lo < 1e-6
  lo[narrow] <- hi[narrow]
  work$.stint_y <- survival::Surv(lo, hi, type = "interval2")
  formula <- model_formula(c(list(rlang::expr(.stint_y)), rlang::exprs(...)),
                           parent.frame())
  m <- prepare_ml(work, formula, NULL, rlang::enquo(weight), "default", FALSE)
  fitted <- icenReg::ic_sp(m$formula, data = m$data, model = "ph",
                           weights = m$w, bs_samples = as.integer(bs_samples))
  estimates <- fitted$coefficients
  p <- length(estimates)
  names(estimates) <- names(fitted$coefficients)
  variance <- if (bs_samples) fitted$var else {
    matrix(NA_real_, p, p)
  }
  dimnames(variance) <- list(names(estimates), names(estimates))
  table <- coefficient_table(estimates, variance, Inf, level, !nohr,
                             m$omitted)
  model_terms <- which(names(estimates) != "(Intercept)")
  df_model <- length(model_terms)
  chi2 <- if (df_model && bs_samples) {
    wald_chi2(estimates, variance, model_terms)$chi2
  } else NULL
  stats <- list(n = sum(m$w), ll = fitted$llk, df_model = df_model,
                chi2 = chi2,
                p = if (is.null(chi2)) NULL else {
                  stats::pchisq(chi2, df_model, lower.tail = FALSE)
                }, test = if (bs_samples) "Wald" else NULL)
  counts <- c(
    uncensored = sum(m$w[is.finite(lo[m$rows]) &
                           is.finite(hi[m$rows]) &
                           lo[m$rows] == hi[m$rows]]),
    left_censored = sum(m$w[lo[m$rows] == 0 & is.finite(hi[m$rows])]),
    right_censored = sum(m$w[is.finite(lo[m$rows]) & !is.finite(hi[m$rows])]),
    interval_censored = sum(m$w[lo[m$rows] > 0 & is.finite(hi[m$rows]) &
                                 hi[m$rows] > lo[m$rows]]))
  stats <- c(stats, as.list(counts))
  count_notes <- paste0(c("Uncensored = ", "Left-censored = ",
                          "Right-censored = ", "Interval-censored = "),
                        format_values(counts))
  note <- paste0(
    "Single-record data only. Standard errors use ", bs_samples,
    " icenReg bootstrap samples; use set.seed() for reproducibility. " ,
    "Estimation and standard errors differ from Stata's EM and OPG methods."
  )
  new_fit("stintcox", "Interval-censored Cox regression", m,
          list(coefficients = estimates, vcov = variance), table,
          stats, Inf, level, !nohr, if (nohr) "Coefficient" else "Haz. ratio",
          notes = c(count_notes, note), distribution = "semiparametric",
          bootstrap_samples = as.integer(bs_samples), icenreg_fit = fitted)
}

predict_stintcox <- function(fit, x, type) {
  if ("(Intercept)" %in% colnames(x)) {
    x <- x[, colnames(x) != "(Intercept)", drop = FALSE]
  }
  eta <- unname(drop(x %*% fit$coefficients))
  if (type == "xb") eta else exp(eta)
}
