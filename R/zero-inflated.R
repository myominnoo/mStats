# Zero-inflated count models, modelled on Stata's zip and zinb.

zero_inflated <- function(data, ..., inflate = NULL,
                          distribution = c("poisson", "nbinomial"),
                          irr = FALSE, exposure = NULL, offset = NULL,
                          vce = "default", cluster = NULL, weight = NULL,
                          noconstant = FALSE, level = 95) {
  distribution <- match.arg(distribution)
  check_flags(list(irr = irr, noconstant = noconstant))
  z_value(level)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  inflate <- inflation_formula(inflate, data)
  more <- if (!is.null(inflate)) {
    stats::setNames(as.list(plain_frame(data, all.vars(inflate))),
                    paste0("inflate_", seq_along(all.vars(inflate))))
  } else list()
  m <- prepare_ml(data, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant, rlang::enquo(exposure),
                  rlang::enquo(offset), more = more)
  y <- outcome_count(m$y)
  x <- m$x
  w <- m$w
  p <- ncol(x)
  z <- inflation_matrix(inflate, data, m$rows, w)
  q <- ncol(z)
  z_names <- paste0("inflate:", sub("(Intercept)", "_cons", colnames(z),
                                    fixed = TRUE))
  at_gamma <- function(theta) theta[length(theta) - q + seq_len(q)]
  pieces <- function(theta) {
    beta <- theta[seq_len(p)]
    eta <- drop(x %*% beta) + m$offset
    mu <- exp(eta)
    pi0 <- stats::plogis(drop(z %*% at_gamma(theta)))
    if (distribution == "poisson") {
      log_f <- y * eta - mu - lgamma(y + 1)
      f0 <- exp(-mu)
      beta_score <- ifelse(y == 0,
                           -mu * (1 - pi0) * f0 / (pi0 + (1 - pi0) * f0),
                           y - mu)
      gamma_score <- ifelse(y == 0,
                            pi0 * (1 - pi0) * (1 - f0) /
                              (pi0 + (1 - pi0) * f0), -pi0)
      loglik <- ifelse(y == 0, log(pi0 + (1 - pi0) * f0),
                       log1p(-pi0) + log_f)
      z_score <- z * gamma_score
      colnames(z_score) <- z_names
      return(list(loglik = loglik, score = cbind(x * beta_score, z_score)))
    }
    alpha <- exp(theta[p + 1L])
    size <- 1 / alpha
    log_f <- stats::dnbinom(y, size = size, mu = mu, log = TRUE)
    log_f0 <- -log1p(alpha * mu) / alpha
    f0 <- exp(log_f0)
    denominator <- pi0 + (1 - pi0) * f0
    beta_score <- ifelse(y == 0,
                         -(1 - pi0) * f0 * mu / (1 + alpha * mu) / denominator,
                         (y - mu) / (1 + alpha * mu))
    gamma_score <- ifelse(y == 0,
                          pi0 * (1 - pi0) * (1 - f0) / denominator, -pi0)
    # A stable central difference for ln(alpha); the remaining score columns
    # are analytic, so only the dispersion direction needs approximation.
    h <- 1e-5
    alpha_loglik <- function(a) {
      aa <- exp(a)
      ff0 <- exp(-log1p(aa * mu) / aa)
      ff <- stats::dnbinom(y, size = 1 / aa, mu = mu, log = TRUE)
      ifelse(y == 0, log(pi0 + (1 - pi0) * ff0), log1p(-pi0) + ff)
    }
    alpha_score <- (alpha_loglik(theta[p + 1L] + h) -
                      alpha_loglik(theta[p + 1L] - h)) / (2 * h)
    z_score <- z * gamma_score
    colnames(z_score) <- z_names
    list(loglik = ifelse(y == 0, log(denominator), log1p(-pi0) + log_f),
         score = cbind(x * beta_score, `/lnalpha` = alpha_score, z_score))
  }
  poisson <- poisson_pieces(y, x, m$offset)
  first <- ml_fit(poisson_start(y, x, m$offset, w), poisson$loglik,
                  poisson$score, w, column_scale(x),
                  hessian = poisson$hessian(w))
  start_gamma <- stats::setNames(c(stats::qlogis(0.1), rep(0, q - 1L)), z_names)
  start <- c(first$coefficients,
             if (distribution == "nbinomial") c(`/lnalpha` = log(0.1)),
             start_gamma)
  fitted <- ml_fit(start, function(theta) pieces(theta)$loglik,
                   function(theta) pieces(theta)$score, w,
                   c(column_scale(x), if (distribution == "nbinomial") 1,
                     column_scale(z)))
  score <- pieces(fitted$coefficients)$score
  fitted <- finish_ml(m, fitted, function(theta) pieces(theta)$score, m$type,
                      which(colnames(x) != "(Intercept)"), NULL)
  count <- seq_len(p)
  table <- coefficient_table(fitted$coefficients[count],
                             fitted$vcov[count, count, drop = FALSE], Inf,
                             level, irr, m$omitted)
  extra <- setdiff(seq_along(fitted$coefficients), count)
  extra_table <- coefficient_table(fitted$coefficients[extra],
                                   fitted$vcov[extra, extra, drop = FALSE],
                                   Inf, level)
  table <- rbind(table, extra_table)
  alpha <- if (distribution == "nbinomial") exp(fitted$coefficients[[p + 1L]])
  new_fit(if (distribution == "poisson") "zip" else "zinb",
          if (distribution == "poisson") "Zero-inflated Poisson regression" else
            "Zero-inflated negative binomial regression", m, fitted, table,
          c(fitted$stats, list(alpha = alpha, inflation = if (q == 1L) stats::plogis(
            fitted$coefficients[[length(fitted$coefficients)]]))), Inf, level,
          irr, if (irr) "IRR" else "Coefficient", notes = c(vce_note(m$type), if (q == 1L)
            "Inflation equation contains an intercept only."),
          distribution = distribution)
}

zip <- function(data, ..., inflate = NULL, irr = FALSE, exposure = NULL, offset = NULL,
                vce = "default", cluster = NULL, weight = NULL,
                noconstant = FALSE, level = 95) {
  zero_inflated(data, ..., inflate = inflate, distribution = "poisson",
                irr = irr,
                exposure = {{ exposure }}, offset = {{ offset }}, vce = vce,
                cluster = {{ cluster }}, weight = {{ weight }},
                noconstant = noconstant, level = level)
}

zinb <- function(data, ..., inflate = NULL, irr = FALSE, exposure = NULL, offset = NULL,
                 vce = "default", cluster = NULL, weight = NULL,
                 noconstant = FALSE, level = 95) {
  zero_inflated(data, ..., inflate = inflate, distribution = "nbinomial",
                irr = irr,
                exposure = {{ exposure }}, offset = {{ offset }}, vce = vce,
                cluster = {{ cluster }}, weight = {{ weight }},
                noconstant = noconstant, level = level)
}

# The inflation equation: a one-sided formula such as `~ female + age`. It
# always has a constant, as in Stata's `inflate()` option.
inflation_formula <- function(inflate, data) {
  if (is.null(inflate)) return(NULL)
  if (!inherits(inflate, "formula") || length(inflate) != 2L) {
    stop("`inflate` must be a one-sided formula such as ~ x1 + x2",
         call. = FALSE)
  }
  used <- all.vars(inflate)
  absent <- setdiff(used, names(data))
  if (length(absent)) {
    stop("variable '", absent[1], "' is not in the data", call. = FALSE)
  }
  stats::update(inflate, ~ .)
}

inflation_matrix <- function(inflate, data, rows, w) {
  if (is.null(inflate)) {
    return(matrix(1, length(rows), 1L, dimnames = list(NULL, "(Intercept)")))
  }
  frame <- plain_frame(data, all.vars(inflate))[rows, , drop = FALSE]
  mf <- stats::model.frame(inflate, frame, na.action = stats::na.pass,
                           drop.unused.levels = TRUE)
  z <- stats::model.matrix(attr(mf, "terms"), mf)
  if (any(!is.finite(z))) stop("inflation predictors must be finite", call. = FALSE)
  z[, independent_columns(z, w), drop = FALSE]
}
