# Parametric regression for interval-censored event times.
utils::globalVariables(".stint_y")

stintreg <- function(data, lower, upper, ..., distribution = "weibull",
                     time = FALSE, nohr = FALSE, tratio = FALSE,
                     vce = "default", cluster = NULL, weight = NULL,
                     noconstant = FALSE, level = 95) {
  check_flags(list(time = time, nohr = nohr, tratio = tratio,
                   noconstant = noconstant))
  z <- z_value(level)
  choices <- c("exponential", "weibull", "lognormal", "loglogistic")
  if (!is.character(distribution) || length(distribution) != 1L ||
      !distribution %in% choices) {
    stop("'distribution' must be one of ", paste(choices, collapse = ", "),
         call. = FALSE)
  }
  if (time && !distribution %in% c("exponential", "weibull")) {
    stop("'time' is available only for exponential and Weibull models",
         call. = FALSE)
  }
  if (nohr && !distribution %in% c("exponential", "weibull")) {
    stop("'nohr' is available only for exponential and Weibull models",
         call. = FALSE)
  }
  if (nohr && time) {
    stop("'nohr' applies only to the proportional-hazards parameterization",
         call. = FALSE)
  }
  if (tratio && !time && distribution %in% c("exponential", "weibull")) {
    stop("'tratio' for exponential and Weibull models requires 'time = TRUE'",
         call. = FALSE)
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
  # Stata treats a zero lower endpoint as left censoring.  survreg's interval2
  # representation uses -Inf and Inf for unbounded endpoints.
  lo[is.na(lo) | lo == 0] <- -Inf
  hi[is.na(hi)] <- Inf
  interval <- is.finite(lo) & is.finite(hi) & hi > lo & hi - lo < 1e-6
  lo[interval] <- hi[interval]
  work$.stint_y <- survival::Surv(lo, hi, type = "interval2")
  formula <- model_formula(c(list(rlang::expr(.stint_y)), rlang::exprs(...)),
                           parent.frame())
  m <- prepare_ml(work, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant)
  fit_data <- m$data
  fit_args <- list(
    formula = m$formula, data = fit_data, weights = m$w,
    robust = m$type %in% c("robust", "cluster"),
    dist = switch(distribution, exponential = "exponential",
                  weibull = "weibull", lognormal = "lognormal",
                  loglogistic = "loglogistic"),
    control = survival::survreg.control(maxiter = 200))
  if (m$type == "cluster") fit_args$cluster <- m$extra$cluster
  fitted <- do.call(survival::survreg, fit_args)

  p <- length(fitted$coefficients)
  beta <- unname(fitted$coefficients)
  names(beta) <- names(fitted$coefficients)
  has_scale <- distribution != "exponential"
  log_scale <- log(fitted$scale)
  aft <- time || distribution %in% c("lognormal", "loglogistic")
  if (distribution == "weibull" && !aft) {
    estimates <- c(-beta / fitted$scale, `/ln_p` = -log_scale)
    jacobian <- matrix(0, p + 1L, p + 1L,
                       dimnames = list(names(estimates),
                                       c(names(beta), ".logscale")))
    jacobian[seq_len(p), seq_len(p)] <- -diag(1 / fitted$scale, p)
    jacobian[seq_len(p), p + 1L] <- beta / fitted$scale
    jacobian[p + 1L, p + 1L] <- -1
    variance <- jacobian %*% fitted$var %*% t(jacobian)
  } else {
    estimates <- beta
    jacobian <- diag(p + as.integer(has_scale))
    if (has_scale) {
      ancillary <- switch(distribution, weibull = "/ln_p",
                          lognormal = "/lnsigma", loglogistic = "/lngamma")
      ancillary_value <- if (distribution == "weibull") -log_scale else log_scale
      estimates <- c(estimates, stats::setNames(ancillary_value, ancillary))
      jacobian[p + 1L, p + 1L] <- if (distribution == "weibull") -1 else 1
    }
    variance <- jacobian %*% fitted$var %*% t(jacobian)
  }
  dimnames(variance) <- list(names(estimates), names(estimates))
  ph <- distribution %in% c("exponential", "weibull") && !aft
  eform <- (ph && !nohr) || tratio
  heading <- if (ph) "Haz. ratio" else if (tratio) "Time ratio" else "Coefficient"
  main <- seq_len(p)
  table <- coefficient_table(estimates[main], variance[main, main, drop = FALSE],
                             Inf, level, eform, m$omitted)
  if (has_scale) {
    at <- p + 1L
    value <- estimates[[at]]
    se <- sqrt(variance[at, at])
    limits <- value + c(-1, 1) * z * se
    ancillary <- names(estimates)[at]
    table <- rbind(table, data.frame(
      term = ancillary, estimate = value, se = se, statistic = value / se,
      p = 2 * stats::pnorm(-abs(value / se)), lower = limits[1],
      upper = limits[2]))
    if (distribution != "weibull" || aft) {
      parameter <- exp(value)
      table <- rbind(table, data.frame(
        term = switch(distribution, weibull = "p", lognormal = "sigma",
                      loglogistic = "gamma"),
        estimate = parameter, se = parameter * se,
        statistic = NA_real_, p = NA_real_, lower = exp(limits[1]),
        upper = exp(limits[2])))
    }
    if (distribution == "weibull") {
      inv <- exp(-value)
      table <- rbind(table, data.frame(
        term = "1/p", estimate = inv, se = inv * se, statistic = NA_real_,
        p = NA_real_, lower = exp(-limits[2]), upper = exp(-limits[1])))
    }
  }
  model_terms <- which(names(beta) != "(Intercept)")
  df_model <- length(model_terms)
  test <- if (m$type == "default") "LR" else "Wald"
  chi2 <- if (!df_model) NULL else if (m$type == "default") {
    2 * (fitted$loglik[2] - fitted$loglik[1])
  } else {
    wald_chi2(estimates, variance, model_terms)$chi2
  }
  stats <- list(n = sum(m$w), ll = fitted$loglik[2],
                df_model = df_model, chi2 = chi2,
                p = if (is.null(chi2)) NULL else {
                  stats::pchisq(chi2, df_model, lower.tail = FALSE)
                }, test = test)
  if (!is.null(m$extra$cluster)) {
    stats$clusters <- length(unique(m$extra$cluster))
  }
  counts <- c(
    uncensored = sum(m$w[is.finite(lo[m$rows]) &
                           is.finite(hi[m$rows]) &
                           lo[m$rows] == hi[m$rows]]),
    left_censored = sum(m$w[!is.finite(lo[m$rows])]),
    right_censored = sum(m$w[!is.finite(hi[m$rows])]),
    interval_censored = sum(m$w[is.finite(lo[m$rows]) &
                                 is.finite(hi[m$rows]) &
                                 hi[m$rows] > lo[m$rows]]))
  stats <- c(stats, as.list(counts))
  count_notes <- paste0(c("Uncensored = ", "Left-censored = ",
                          "Right-censored = ", "Interval-censored = "),
                        format_values(counts))
  title <- paste(if (distribution == "lognormal") "Lognormal" else {
    tools::toTitleCase(distribution)
  }, if (aft) "AFT" else "PH", "interval-censored regression")
  new_fit("stintreg", title, m,
          list(coefficients = estimates, vcov = variance), table, stats, Inf,
          level, eform, heading,
          notes = c(vce_note(m$type), count_notes,
                    "Gompertz, generalized gamma, strata, offsets, ancillary covariates, and survey weights are not supported"),
          distribution = list(name = distribution, aft = aft),
          survreg_fit = fitted)
}

predict_stintreg <- function(fit, data, type, x, b) {
  if (type == "xb") {
    return(unname(stats::predict(fit$survreg_fit, newdata = data, type = "lp")))
  }
  unname(stats::predict(fit$survreg_fit, newdata = data, type = "response"))
}
