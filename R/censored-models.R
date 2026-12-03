# Censored normal likelihoods for Stata's tobit and intreg.

censored_normal <- function(m, lower, upper, level, command, title) {
  y <- as.numeric(m$y)
  if (length(lower) != length(y) || length(upper) != length(y)) {
    stop("censoring bounds do not align with the model data", call. = FALSE)
  }
  if (any(lower > upper)) stop("lower bounds cannot exceed upper bounds", call. = FALSE)
  x <- m$x
  w <- m$w
  p <- ncol(x)
  # Exact observations have matching finite bounds.  One infinite bound gives
  # the usual left- or right-censored contribution; finite unequal bounds give
  # an interval probability.
  contribution <- function(theta) {
    mu <- drop(x %*% theta[seq_len(p)]) + m$offset
    sigma <- exp(theta[p + 1L])
    exact <- is.finite(lower) & is.finite(upper) & lower == upper
    left <- is.infinite(lower) & lower < 0
    right <- is.infinite(upper) & upper > 0
    out <- numeric(length(mu))
    out[exact] <- stats::dnorm(lower[exact], mu[exact], sigma, log = TRUE)
    out[left] <- stats::pnorm(upper[left], mu[left], sigma, log.p = TRUE)
    out[right] <- stats::pnorm(lower[right], mu[right], sigma,
                               lower.tail = FALSE, log.p = TRUE)
    interval <- !(exact | left | right)
    if (any(interval)) {
      hi <- stats::pnorm(upper[interval], mu[interval], sigma)
      lo <- stats::pnorm(lower[interval], mu[interval], sigma)
      out[interval] <- log(pmax(hi - lo, .Machine$double.xmin))
    }
    out
  }
  observed <- ifelse(is.finite(lower), lower, upper)
  observed[!is.finite(observed)] <- 0
  first <- stats::lm.wfit(x, observed, w)
  residual <- observed - drop(x %*% first$coefficients)
  start <- c(stats::setNames(first$coefficients, colnames(x)),
             `/lnsigma` = log(sqrt(sum(w * residual^2) / sum(w))))
  start[!is.finite(start)] <- 0
  score <- function(theta) {
    h <- 1e-5 / pmax(c(column_scale(x), 1), 1e-8)
    out <- matrix(0, length(y), length(theta))
    for (j in seq_along(theta)) {
      step <- replace(numeric(length(theta)), j, h[j])
      out[, j] <- (contribution(theta + step) - contribution(theta - step)) /
        (2 * h[j])
    }
    colnames(out) <- names(theta)
    out
  }
  fit <- ml_fit(start, contribution, score, w, c(column_scale(x), 1))
  fit <- finish_ml(m, fit, score, m$type,
                   which(colnames(x) != "(Intercept)"), NULL)
  sigma <- exp(fit$coefficients[[p + 1L]])
  table <- coefficient_table(fit$coefficients, fit$vcov, Inf, level,
                             FALSE, m$omitted)
  new_fit(command, title, m, fit, table,
          c(fit$stats, list(sigma = sigma)), Inf, level,
          notes = vce_note(m$type), lower = lower, upper = upper)
}

tobit <- function(data, ..., ll = -Inf, ul = Inf, vce = "default",
                  cluster = NULL, weight = NULL, noconstant = FALSE,
                  level = 95) {
  if (!is.numeric(ll) || !is.numeric(ul) || length(ll) != 1L ||
      length(ul) != 1L || is.na(ll) || is.na(ul) || ll >= ul) {
    stop("'ll' must be less than 'ul'", call. = FALSE)
  }
  formula <- model_formula(rlang::exprs(...), parent.frame())
  m <- prepare_ml(data, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant)
  y <- as.numeric(m$y)
  if (!is.numeric(m$y)) stop("the outcome must be numeric", call. = FALSE)
  lower <- upper <- y
  lower[y <= ll] <- -Inf
  upper[y <= ll] <- ll
  lower[y >= ul] <- ul
  upper[y >= ul] <- Inf
  censored_normal(m, lower, upper, level, "tobit", "Tobit regression")
}

intreg <- function(data, lower, upper, ..., vce = "default", cluster = NULL,
                   weight = NULL, noconstant = FALSE, level = 95) {
  check_data(data)
  lower_quo <- rlang::enquo(lower)
  upper_quo <- rlang::enquo(upper)
  lower_name <- epi_column(data, lower_quo, "lower")
  upper_name <- epi_column(data, upper_quo, "upper")
  lo <- as.numeric(data[[lower_name]])
  hi <- as.numeric(data[[upper_name]])
  if (!is.numeric(data[[lower_name]]) || !is.numeric(data[[upper_name]])) {
    stop("interval bounds must be numeric", call. = FALSE)
  }
  keep <- !is.na(lo) & !is.na(hi)
  if (!any(keep)) stop("no observations with both interval bounds", call. = FALSE)
  reduced <- data[keep, , drop = FALSE]
  expressions <- c(list(rlang::get_expr(lower_quo)), rlang::exprs(...))
  formula <- model_formula(expressions, parent.frame())
  m <- prepare_ml(reduced, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant)
  rows <- m$rows
  censored_normal(m, lo[keep][rows], hi[keep][rows], level, "intreg",
                  "Interval regression")
}
