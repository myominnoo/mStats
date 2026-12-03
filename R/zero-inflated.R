# Zero-inflated count models, modelled on Stata's zip and zinb.

zero_inflated <- function(data, ..., distribution = c("poisson", "nbinomial"),
                          irr = FALSE, exposure = NULL, offset = NULL,
                          vce = "default", cluster = NULL, weight = NULL,
                          noconstant = FALSE, level = 95) {
  distribution <- match.arg(distribution)
  check_flags(list(irr = irr, noconstant = noconstant))
  z_value(level)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  m <- prepare_ml(data, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant, rlang::enquo(exposure),
                  rlang::enquo(offset))
  y <- outcome_count(m$y)
  x <- m$x
  w <- m$w
  p <- ncol(x)
  # This first implementation intentionally keeps the inflation equation to
  # an intercept.  It is useful for a structural-zero process while retaining
  # the familiar one-equation mStats interface.
  pieces <- function(theta) {
    beta <- theta[seq_len(p)]
    eta <- drop(x %*% beta) + m$offset
    mu <- exp(eta)
    gamma <- theta[length(theta)]
    pi0 <- stats::plogis(gamma)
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
      return(list(loglik = loglik,
                  score = cbind(x * beta_score, `inflate:_cons` = gamma_score)))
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
    list(loglik = ifelse(y == 0, log(denominator), log1p(-pi0) + log_f),
         score = cbind(x * beta_score, `/lnalpha` = alpha_score,
                       `inflate:_cons` = gamma_score))
  }
  poisson <- poisson_pieces(y, x, m$offset)
  first <- ml_fit(poisson_start(y, x, m$offset, w), poisson$loglik,
                  poisson$score, w, column_scale(x),
                  hessian = poisson$hessian(w))
  start <- c(first$coefficients,
             if (distribution == "nbinomial") `/lnalpha` = log(0.1),
             `inflate:_cons` = stats::qlogis(0.1))
  fitted <- ml_fit(start, function(theta) pieces(theta)$loglik,
                   function(theta) pieces(theta)$score, w,
                   c(column_scale(x), rep(1, length(start) - p)))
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
          c(fitted$stats, list(alpha = alpha, inflation = stats::plogis(
            fitted$coefficients[[length(fitted$coefficients)]]))), Inf, level,
          irr, if (irr) "IRR" else "Coefficient", notes = c(vce_note(m$type),
            "Inflation equation contains an intercept only."),
          distribution = distribution)
}

zip <- function(data, ..., irr = FALSE, exposure = NULL, offset = NULL,
                vce = "default", cluster = NULL, weight = NULL,
                noconstant = FALSE, level = 95) {
  zero_inflated(data, ..., distribution = "poisson", irr = irr,
                exposure = {{ exposure }}, offset = {{ offset }}, vce = vce,
                cluster = {{ cluster }}, weight = {{ weight }},
                noconstant = noconstant, level = level)
}

zinb <- function(data, ..., irr = FALSE, exposure = NULL, offset = NULL,
                 vce = "default", cluster = NULL, weight = NULL,
                 noconstant = FALSE, level = 95) {
  zero_inflated(data, ..., distribution = "nbinomial", irr = irr,
                exposure = {{ exposure }}, offset = {{ offset }}, vce = vce,
                cluster = {{ cluster }}, weight = {{ weight }},
                noconstant = noconstant, level = level)
}
