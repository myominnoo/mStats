# Left-truncated count models, following Stata's tpoisson and tnbreg.

truncation_argument <- function(data, quo, name = "ll",
                                allow_infinite = FALSE) {
  value <- rlang::eval_tidy(quo, data)
  if (!is.numeric(value) || is.complex(value) ||
      !(length(value) %in% c(1L, nrow(data)))) {
    stop("'", name, "' must be one nonnegative integer or a numeric column",
         call. = FALSE)
  }
  if (length(value) == 1L) value <- rep(value, nrow(data))
  valid <- is.finite(value) & value == round(value)
  if (allow_infinite) valid <- valid | value == Inf
  if (any(!valid) || any(value < 0)) {
    stop("'", name, "' must contain nonnegative whole numbers",
         call. = FALSE)
  }
  as.numeric(value)
}

logspace_subtract <- function(log_x, log_y) {
  result <- log_x + log1p(-exp(pmin(0, log_y - log_x)))
  result[log_y == -Inf] <- log_x[log_y == -Inf]
  result
}

truncated_poisson_pieces <- function(y, x, offset, lower, upper = Inf) {
  log_probability <- function(mu, lower, upper) {
    log_above_lower <- stats::ppois(lower, mu, lower.tail = FALSE,
                                    log.p = TRUE)
    log_at_upper <- stats::ppois(upper - 1, mu, lower.tail = FALSE,
                                 log.p = TRUE)
    logspace_subtract(log_above_lower, log_at_upper)
  }
  conditional_mean <- function(mu, lower, upper) {
    log_denominator <- log_probability(mu, lower, upper)
    log_first <- stats::ppois(lower - 1, mu, lower.tail = FALSE, log.p = TRUE)
    log_second <- stats::ppois(upper - 2, mu, lower.tail = FALSE, log.p = TRUE)
    mu * exp(logspace_subtract(log_first, log_second) - log_denominator)
  }
  list(
    loglik = function(b) {
      eta <- drop(x %*% b) + offset
      mu <- exp(eta)
      stats::dpois(y, mu, log = TRUE) -
        log_probability(mu, lower, upper)
    },
    score = function(b) {
      eta <- drop(x %*% b) + offset
      mu <- exp(eta)
      x * (y - conditional_mean(mu, lower, upper))
    })
}

tpoisson <- function(data, ..., irr = FALSE, ll = 0, exposure = NULL,
                     ul = Inf, offset = NULL, vce = "default", cluster = NULL,
                     weight = NULL, noconstant = FALSE, level = 95) {
  check_flags(list(irr = irr, noconstant = noconstant))
  z_value(level)
  check_data(data)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  lower <- truncation_argument(data, rlang::enquo(ll))
  upper <- truncation_argument(data, rlang::enquo(ul), "ul",
                               allow_infinite = TRUE)
  m <- prepare_ml(data, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant, rlang::enquo(exposure),
                  rlang::enquo(offset),
                  more = list(truncation = lower, upper_truncation = upper))
  if ((is.numeric(m$y) || is.logical(m$y)) && any(m$y != round(m$y))) {
    stop("the outcome must contain whole numbers", call. = FALSE)
  }
  y <- outcome_count(m$y)
  lower <- m$extra$truncation
  upper <- m$extra$upper_truncation
  if (any(y <= lower | y >= upper)) {
    stop("each observed count must satisfy 'll < y < ul'",
         call. = FALSE)
  }
  x <- m$x
  w <- m$w
  parts <- truncated_poisson_pieces(y, x, m$offset, lower, upper)
  start <- poisson_start(y, x, m$offset, w)
  fit <- ml_fit(start, parts$loglik, parts$score, w, column_scale(x))
  constant <- "(Intercept)" %in% colnames(x)
  ll0 <- NULL
  if (constant) {
    # Stata sets the null intercept to the ordinary Poisson estimate, then
    # evaluates that intercept under the truncated likelihood.
    null_intercept <- log(sum(w * y) / sum(w * exp(m$offset)))
    null_parts <- truncated_poisson_pieces(
      y, matrix(1, nrow = length(y), ncol = 1L,
               dimnames = list(NULL, "(Intercept)")), m$offset, lower, upper)
    ll0 <- sum(w * null_parts$loglik(null_intercept))
  }
  fit <- finish_ml(m, fit, parts$score, m$type,
                   which(colnames(x) != "(Intercept)"), ll0)
  table <- coefficient_table(fit$coefficients, fit$vcov, Inf, level, irr,
                             m$omitted)
  shown_limit <- if (length(unique(lower)) == 1L) unique(lower) else "varying"
  shown_upper <- if (all(is.infinite(upper))) "none" else if (
    length(unique(upper)) == 1L) unique(upper) else "varying"
  new_fit("tpoisson", "Truncated Poisson regression", m, fit, table,
          fit$stats, Inf, level, irr, if (irr) "IRR" else "Coefficient",
          notes = c(vce_note(m$type),
                   paste("Lower truncation point:", shown_limit),
                   paste("Upper truncation point:", shown_upper)),
          lower_limit = lower, upper_limit = upper)
}

truncated_nb_fit <- function(y, x, w, offset, lower,
                             dispersion = c("mean", "constant"),
                             alpha_start = 0.3) {
  dispersion <- match.arg(dispersion)
  p <- ncol(x)
  if (dispersion == "constant") {
    loglik <- function(theta) {
      delta <- exp(theta[p + 1L])
      eta <- drop(x %*% theta[seq_len(p)]) + offset
      mu <- exp(eta)
      size <- mu / delta
      stats::dnbinom(y, size = size, mu = mu, log = TRUE) -
        stats::pnbinom(lower, size = size, mu = mu,
                       lower.tail = FALSE, log.p = TRUE)
    }
    score <- function(theta) {
      h <- 1e-5 * pmax(1, abs(theta))
      result <- matrix(0, nrow = length(y), ncol = length(theta))
      for (j in seq_along(theta)) {
        step <- replace(numeric(length(theta)), j, h[j])
        result[, j] <- (loglik(theta + step) - loglik(theta - step)) /
          (2 * h[j])
      }
      colnames(result) <- c(colnames(x), "/lndelta")
      result
    }
    initial <- stats::glm.fit(x, y, weights = w, offset = offset,
                              family = stats::poisson())$coefficients
    initial[!is.finite(initial)] <- 0
    start <- c(initial, "/lndelta" = log(alpha_start))
    objective <- function(theta) {
      value <- -sum(w * loglik(theta))
      if (is.finite(value)) value else .Machine$double.xmax / 100
    }
    optimized <- stats::optim(start, objective,
      gr = function(theta) -colSums(w * score(theta)), method = "BFGS",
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
    return(list(fit = fit, score = score, loglik = loglik,
                poisson = -poisson_fit$value))
  }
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
    # E[Y; Y > k] = mu P(Y' > k - 1), where Y' has size + 1 and the same
    # success probability, so its mean is mu (size + 1) / size
    log_previous <- stats::pnbinom(lower - 1, size = size + 1,
      mu = mu * (size + 1) / size, lower.tail = FALSE, log.p = TRUE)
    conditional_mean <- mu * exp(log_previous - log_tail)
    main <- x * (probability * (y - conditional_mean))
    by_size <- digamma(y + size) - digamma(size) - log1p(alpha * mu) + 1 -
      (y + size) / (size + mu)
    step <- 1e-3
    tail_at <- function(log_alpha) {
      a <- exp(log_alpha)
      stats::pnbinom(lower, size = 1 / a, mu = mu,
                     lower.tail = FALSE, log.p = TRUE)
    }
    # five-point central difference: accurate enough for the optimizer's
    # gradient and the Hessian built from it
    at <- theta[p + 1L]
    derivative_tail <- (tail_at(at - 2 * step) - 8 * tail_at(at - step) +
                          8 * tail_at(at + step) - tail_at(at + 2 * step)) /
      (12 * step)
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
  # BFGS finds the region of the optimum; Newton steps on the analytic score
  # then reach the optimum itself, so results agree across platforms
  gradient <- function(theta) -colSums(w * score(theta))
  optimized <- stats::optim(start, objective, gradient, method = "BFGS",
    hessian = FALSE, control = list(maxit = 1000, reltol = 1e-12))
  names(optimized$par) <- names(start)
  fit <- ml_fit(optimized$par, loglik, score, w, c(column_scale(x), 1))
  covariance <- fit$vcov
  if (any(diag(covariance) < 0)) {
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
                   weight = NULL, noconstant = FALSE, level = 95,
                   dispersion = c("mean", "constant")) {
  check_flags(list(irr = irr, noconstant = noconstant))
  dispersion <- match.arg(dispersion)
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
    truncated_nb_fit(y, design, w, m$offset, lower, dispersion)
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
  parameter <- if (dispersion == "mean") "alpha" else "delta"
  log_parameter <- paste0("/ln", parameter)
  log_value <- fit$coefficients[[p + 1L]]
  se <- sqrt(fit$vcov[p + 1L, p + 1L])
  half <- z_value(level) * se
  table <- rbind(table, data.frame(
    term = c(log_parameter, parameter), estimate = c(log_value, exp(log_value)),
    se = c(se, exp(log_value) * se), statistic = NA_real_, p = NA_real_,
    lower = c(log_value - half, exp(log_value - half)),
    upper = c(log_value + half, exp(log_value + half))))
  estimate <- exp(log_value)
  if (dispersion == "mean") fit$stats$alpha <- estimate
  fit$stats$dispersion <- dispersion
  if (dispersion == "constant") fit$stats$delta <- estimate
  fit$stats$chi2_alpha <- comparison
  fit$stats$p_alpha <- if (comparison > 0) {
    stats::pchisq(comparison, 1, lower.tail = FALSE) / 2
  } else 1
  fit$stats$chi2_dispersion <- comparison
  fit$stats$p_dispersion <- fit$stats$p_alpha
  shown_limit <- if (length(unique(lower)) == 1L) unique(lower) else "varying"
  title <- if (dispersion == "mean") {
    "Truncated negative binomial regression (mean dispersion)"
  } else {
    "Truncated negative binomial regression (constant dispersion)"
  }
  new_fit("tnbreg", title,
    m, fit, table, fit$stats, Inf, level, irr,
    if (irr) "IRR" else "Coefficient",
    notes = c(vce_note(m$type), paste("Lower truncation point:", shown_limit),
      paste("LR test of", parameter, "= 0: chibar2(01) =",
            format_fixed(comparison, 2), "Prob >= chibar2 =",
            format_fixed(fit$stats$p_alpha, 3)),
      paste("Dispersion:", dispersion)),
    alpha = if (dispersion == "mean") estimate else NULL,
    delta = if (dispersion == "constant") estimate else NULL,
    lower_limit = lower, dispersion = dispersion)
}
