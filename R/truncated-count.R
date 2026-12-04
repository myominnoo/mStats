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

truncated_nb_fit <- function(y, x, w, offset, lower, alpha_start = 0.3) {
  p <- ncol(x)
  loglik <- function(theta) {
    alpha <- exp(theta[p + 1L])
    size <- 1 / alpha
    eta <- drop(x %*% theta[seq_len(p)]) + offset
    mu <- exp(eta)
    spread <- log1p(alpha * mu)
    untruncated <- lgamma(y + size) - lgamma(y + 1) - lgamma(size) -
      size * spread + y * (theta[p + 1L] + eta - spread)
    untruncated - stats::pnbinom(lower, size = size, mu = mu,
      lower.tail = FALSE, log.p = TRUE)
  }
  score <- function(theta) {
    alpha <- exp(theta[p + 1L])
    size <- 1 / alpha
    eta <- drop(x %*% theta[seq_len(p)]) + offset
    mu <- exp(eta)
    probability <- 1 / (1 + alpha * mu)
    log_tail <- stats::pnbinom(lower, size = size, mu = mu,
      lower.tail = FALSE, log.p = TRUE)
    log_previous <- stats::pnbinom(lower - 1, size = size + 1, mu = mu,
      lower.tail = FALSE, log.p = TRUE)
    conditional_mean <- mu * exp(log_previous - log_tail)
    main <- x * (probability * (y - conditional_mean))
    by_size <- digamma(y + size) - digamma(size) - log1p(alpha * mu) + 1 -
      (y + size) / (size + mu)
    step <- 1e-4
    tail_at <- function(log_alpha) {
      a <- exp(log_alpha)
      stats::pnbinom(lower, size = 1 / a, mu = mu,
                     lower.tail = FALSE, log.p = TRUE)
    }
    derivative_tail <- (tail_at(theta[p + 1L] + step) -
                        tail_at(theta[p + 1L] - step)) / (2 * step)
    cbind(main, "/lnalpha" = -size * by_size - derivative_tail)
  }
  initial <- stats::glm.fit(x, y, weights = w, offset = offset,
                            family = stats::poisson())$coefficients
  initial[!is.finite(initial)] <- 0
  mu <- exp(drop(x %*% initial) + offset)
  moment <- sum(w * ((y - mu)^2 - y)) / sum(w * mu^2)
  start <- c(initial,
             "/lnalpha" = log(max(moment, alpha_start * .01)))
  objective <- function(theta) {
    value <- -sum(w * loglik(theta))
    if (is.finite(value)) value else .Machine$double.xmax / 100
  }
  optimized <- stats::optim(start, objective, method = "BFGS", hessian = FALSE,
    control = list(maxit = 1000, reltol = 1e-10))
  information <- stats::optimHess(optimized$par, objective)
  covariance <- scaled_inverse(information)
  if (is.null(covariance)) {
    stop("the truncated negative-binomial variance matrix is singular",
         call. = FALSE)
  }
  names(optimized$par) <- names(start)
  dimnames(covariance) <- list(names(start), names(start))
  fit <- list(coefficients = optimized$par, vcov = covariance,
              loglik = -optimized$value, iterations = optimized$counts[[1L]],
              converged = optimized$convergence == 0L)
  if (!fit$converged || any(diag(covariance) < 0)) {
    warning("estimates may not have converged: check the truncated model",
            call. = FALSE)
  }
  poisson <- truncated_poisson_pieces(y, x, offset, lower)
  poisson_objective <- function(theta) -sum(w * poisson$loglik(theta))
  poisson_fit <- stats::optim(initial, poisson_objective, method = "BFGS",
    control = list(maxit = 1000, reltol = 1e-10))
  poisson_value <- -poisson_fit$value
  list(fit = fit, score = score, loglik = loglik, poisson = poisson_value)
}

tnbreg <- function(data, ..., irr = FALSE, ll = 0, exposure = NULL,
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
  fit_one <- function(design) {
    truncated_nb_fit(y, design, w, m$offset, lower)
  }
  parts <- fit_one(x)
  fit <- parts$fit
  constant <- "(Intercept)" %in% colnames(x)
  ll0 <- if (constant) {
    fit_one(x[, "(Intercept)", drop = FALSE])$fit$loglik
  }
  alpha <- exp(fit$coefficients[[ncol(x) + 1L]])
  comparison <- max(0, 2 * (fit$loglik - parts$poisson))
  fit <- finish_ml(m, fit, parts$score, m$type,
                   which(colnames(x) != "(Intercept)"), ll0)
  p <- ncol(x)
  main <- seq_len(p)
  table <- coefficient_table(fit$coefficients[main],
    fit$vcov[main, main, drop = FALSE], Inf, level, irr, m$omitted)
  lnalpha <- fit$coefficients[[p + 1L]]
  se <- sqrt(fit$vcov[p + 1L, p + 1L])
  half <- z_value(level) * se
  table <- rbind(table, data.frame(
    term = c("/lnalpha", "alpha"), estimate = c(lnalpha, exp(lnalpha)),
    se = c(se, exp(lnalpha) * se), statistic = NA_real_, p = NA_real_,
    lower = c(lnalpha - half, exp(lnalpha - half)),
    upper = c(lnalpha + half, exp(lnalpha + half))))
  fit$stats$alpha <- alpha
  fit$stats$chi2_alpha <- comparison
  fit$stats$p_alpha <- if (comparison > 0) {
    stats::pchisq(comparison, 1, lower.tail = FALSE) / 2
  } else 1
  shown_limit <- if (length(unique(lower)) == 1L) unique(lower) else "varying"
  new_fit("tnbreg", "Truncated negative binomial regression (mean dispersion)",
    m, fit, table, fit$stats, Inf, level, irr,
    if (irr) "IRR" else "Coefficient",
    notes = c(vce_note(m$type), paste("Lower truncation point:", shown_limit),
      paste("LR test of alpha = 0: chibar2(01) =",
            format_fixed(comparison, 2), "Prob >= chibar2 =",
            format_fixed(fit$stats$p_alpha, 3)), "No upper truncation"),
    alpha = alpha, lower_limit = lower)
}
