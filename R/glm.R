# glm_reg: generalized linear models, modelled on Stata's `glm`.

glm_family <- function(family, link, k) {
  families <- list(gaussian = "identity", binomial = "logit", poisson = "log",
                   gamma = "inverse", igaussian = "1/mu^2",
                   nbinomial = "log")
  if (!is.character(family) || length(family) != 1L ||
      !family %in% names(families)) {
    stop("'family' must be one of ", paste(names(families), collapse = ", "),
         call. = FALSE)
  }
  if (is.null(link)) link <- families[[family]]
  links <- c("identity", "log", "logit", "probit", "cloglog", "inverse",
             "1/mu^2", "sqrt")
  if (!is.character(link) || length(link) != 1L || !link %in% links) {
    stop("'link' must be one of ", paste(links, collapse = ", "),
         call. = FALSE)
  }
  link_of <- stats::make.link(link)
  # `p` is the mean per trial; trials are 1 except for binomial data
  variance <- switch(family,
    gaussian = function(p) rep(1, length(p)),
    binomial = function(p) p * (1 - p),
    poisson = function(p) p,
    gamma = function(p) p^2,
    igaussian = function(p) p^3,
    nbinomial = function(p) p + k * p^2)
  xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))
  deviance <- switch(family,
    gaussian = function(y, mu, n) (y - mu)^2,
    binomial = function(y, mu, n) {
      2 * (xlogy(y, y / mu) + xlogy(n - y, (n - y) / (n - mu)))
    },
    poisson = function(y, mu, n) 2 * (xlogy(y, y / mu) - (y - mu)),
    gamma = function(y, mu, n) 2 * ((y - mu) / mu - log(y / mu)),
    igaussian = function(y, mu, n) (y - mu)^2 / (mu^2 * y),
    nbinomial = function(y, mu, n) {
      2 * (xlogy(y, y / mu) -
             (y + 1 / k) * log((1 + k * y) / (1 + k * mu)))
    })
  loglik <- switch(family,
    gaussian = function(y, mu, n, phi) {
      stats::dnorm(y, mu, sqrt(phi), log = TRUE)
    },
    binomial = function(y, mu, n, phi) {
      lchoose(n, y) + xlogy(y, mu / n) + xlogy(n - y, 1 - mu / n)
    },
    poisson = function(y, mu, n, phi) y * log(mu) - mu - lgamma(y + 1),
    gamma = function(y, mu, n, phi) {
      stats::dgamma(y, shape = 1 / phi, scale = mu * phi, log = TRUE)
    },
    igaussian = function(y, mu, n, phi) {
      -0.5 * ((y - mu)^2 / (phi * mu^2 * y) + log(2 * pi * phi * y^3))
    },
    nbinomial = function(y, mu, n, phi) {
      stats::dnbinom(y, size = 1 / k, mu = mu, log = TRUE)
    })
  list(family = family, link = link, linkfun = link_of$linkfun,
       linkinv = link_of$linkinv, mu_eta = link_of$mu.eta,
       variance = variance, deviance = deviance, loglik = loglik,
       continuous = family %in% c("gaussian", "gamma", "igaussian"))
}

glm_reg <- function(data, ..., family = "gaussian", link = NULL, trials = NULL,
                    eform = FALSE, exposure = NULL, offset = NULL,
                    vce = "default", cluster = NULL, weight = NULL,
                    noconstant = FALSE, k = 1, level = 95) {
  check_flags(list(eform = eform, noconstant = noconstant))
  z_value(level)
  check_numbers(k)
  f <- glm_family(family, link, k)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  m <- prepare_ml(data, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant, rlang::enquo(exposure),
                  rlang::enquo(offset))
  size <- rep(1, nrow(m$x))
  quo <- rlang::enquo(trials)
  if (!rlang::quo_is_null(quo)) {
    if (family != "binomial") {
      stop("'trials' is for the binomial family", call. = FALSE)
    }
    value <- tryCatch(rlang::eval_tidy(quo, data), error = function(e) {
      stop("'trials' must be a variable or a number", call. = FALSE)
    })
    size <- rep_len(as.numeric(unclass(value)), nrow(data))[m$rows]
    if (anyNA(size)) stop("'trials' has missing values", call. = FALSE)
  }
  y <- as.numeric(m$y)
  if (family == "binomial" && any(y < 0 | y > size)) {
    stop("the outcome must lie between 0 and the number of trials",
         call. = FALSE)
  }
  if (family %in% c("poisson", "nbinomial") && any(y < 0)) {
    stop("the outcome cannot be negative", call. = FALSE)
  }
  if (family %in% c("gamma", "igaussian") && any(y <= 0)) {
    stop("the outcome must be positive", call. = FALSE)
  }
  x <- m$x
  w <- m$w
  mean_of <- function(b) size * f$linkinv(drop(x %*% b) + m$offset)
  objective <- function(b) {
    mu <- mean_of(b)
    valid <- is.finite(mu) & (f$family == "gaussian" | mu > 0) &
      (f$family != "binomial" | mu < size)
    if (!all(valid)) return(rep(-Inf, length(y)))
    -f$deviance(y, mu, size) / 2
  }
  score <- function(b) {
    eta <- drop(x %*% b) + m$offset
    p <- f$linkinv(eta)
    x * ((y - size * p) * f$mu_eta(eta) / f$variance(p))
  }
  # starting values from an intercept-only mean
  start <- stats::setNames(numeric(ncol(x)), colnames(x))
  overall <- sum(w * y) / sum(w * size)
  initial <- suppressWarnings(stats::lm.wfit(
    x, f$linkfun((y + overall * (size > 0)) / (size + 1)) - m$offset, w))
  start[] <- initial$coefficients
  start[!is.finite(start)] <- 0
  if (!all(is.finite(objective(start)))) {
    start[] <- 0
    if ("(Intercept)" %in% names(start)) {
      start["(Intercept)"] <- f$linkfun(overall) - mean(m$offset)
    }
  }
  fit <- ml_fit(start, objective, score, w, column_scale(x))
  b <- fit$coefficients
  mu <- mean_of(b)
  n <- sum(w)
  df <- n - ncol(x)
  p <- mu / size
  pearson <- sum(w * (y - mu)^2 / (size * f$variance(p)))
  deviance <- sum(w * f$deviance(y, mu, size))
  phi <- if (f$continuous) pearson / df else 1
  fit$vcov <- fit$vcov * phi
  if (m$type != "default") {
    robust <- sandwich_vcov(fit$vcov, score(b) / phi, w, m$extra$cluster, NULL)
    fit$vcov <- robust$vcov
  }
  ll <- sum(w * f$loglik(y, mu, size,
                         if (f$family == "gamma") deviance / df else phi))
  stats <- list(
    n = n, ll = ll, df_deviance = df, deviance = deviance, pearson = pearson,
    dispersion = phi, aic = (-2 * ll + 2 * ncol(x)) / n,
    bic = deviance - df * log(n))
  table <- coefficient_table(b, fit$vcov, Inf, level, eform, m$omitted)
  new_fit("glm_reg", paste0("Generalized linear model (", f$family, ", ",
                            f$link, " link)"), m, fit, table, stats, Inf,
          level, eform, if (eform) "exp(b)" else "Coefficient",
          notes = vce_note(m$type), family = f, trials = size)
}
