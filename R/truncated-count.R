# Left-truncated count models, following Stata's tpoisson and tnbreg.

truncation_argument <- function(data, quo, name = "ll") {
  value <- rlang::eval_tidy(quo, data)
  if (!is.numeric(value) || is.complex(value) ||
      !(length(value) %in% c(1L, nrow(data)))) {
    stop("'", name, "' must be one nonnegative integer or a numeric column",
         call. = FALSE)
  }
  if (length(value) == 1L) value <- rep(value, nrow(data))
  if (any(!is.finite(value)) || any(value < 0) || any(value != round(value))) {
    stop("'", name, "' must contain nonnegative whole numbers",
         call. = FALSE)
  }
  as.numeric(value)
}

truncated_poisson_pieces <- function(y, x, offset, lower) {
  list(
    loglik = function(b) {
      eta <- drop(x %*% b) + offset
      mu <- exp(eta)
      stats::dpois(y, mu, log = TRUE) -
        stats::ppois(lower, mu, lower.tail = FALSE, log.p = TRUE)
    },
    score = function(b) {
      eta <- drop(x %*% b) + offset
      mu <- exp(eta)
      log_tail <- stats::ppois(lower, mu, lower.tail = FALSE, log.p = TRUE)
      log_previous <- stats::ppois(lower - 1, mu, lower.tail = FALSE,
                                   log.p = TRUE)
      conditional_mean <- exp(eta + log_previous - log_tail)
      x * (y - conditional_mean)
    })
}

tpoisson <- function(data, ..., irr = FALSE, ll = 0, exposure = NULL,
                     offset = NULL, vce = "default", cluster = NULL,
                     weight = NULL, noconstant = FALSE, level = 95) {
  check_flags(list(irr = irr, noconstant = noconstant))
  z_value(level)
  check_data(data)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  lower <- truncation_argument(data, rlang::enquo(ll))
  m <- prepare_ml(data, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant, rlang::enquo(exposure),
                  rlang::enquo(offset), more = list(truncation = lower))
  if ((is.numeric(m$y) || is.logical(m$y)) && any(m$y != round(m$y))) {
    stop("the outcome must contain whole numbers", call. = FALSE)
  }
  y <- outcome_count(m$y)
  lower <- m$extra$truncation
  if (any(y <= lower)) {
    stop("each observed count must be greater than its lower truncation point",
         call. = FALSE)
  }
  x <- m$x
  w <- m$w
  parts <- truncated_poisson_pieces(y, x, m$offset, lower)
  start <- poisson_start(y, x, m$offset, w)
  fit <- ml_fit(start, parts$loglik, parts$score, w, column_scale(x))
  constant <- "(Intercept)" %in% colnames(x)
  ll0 <- NULL
  if (constant) {
    # Stata sets the null intercept to the ordinary Poisson estimate, then
    # evaluates that intercept under the truncated likelihood.
    null_intercept <- log(sum(w * y) / sum(w * exp(m$offset)))
    null_mean <- exp(null_intercept + m$offset)
    ll0 <- sum(w * (stats::dpois(y, null_mean, log = TRUE) -
      stats::ppois(lower, null_mean, lower.tail = FALSE, log.p = TRUE)))
  }
  fit <- finish_ml(m, fit, parts$score, m$type,
                   which(colnames(x) != "(Intercept)"), ll0)
  table <- coefficient_table(fit$coefficients, fit$vcov, Inf, level, irr,
                             m$omitted)
  shown_limit <- if (length(unique(lower)) == 1L) unique(lower) else "varying"
  new_fit("tpoisson", "Truncated Poisson regression", m, fit, table,
          fit$stats, Inf, level, irr, if (irr) "IRR" else "Coefficient",
          notes = c(vce_note(m$type),
                   paste("Lower truncation point:", shown_limit),
                   "No upper truncation"), lower_limit = lower)
}
