# logit, logistic, poisson_reg, nbreg, ologit, mlogit and clogit_reg.

# Robust or cluster variance and the model test shared by the likelihood models.
# `slopes` are the coefficients tested against zero.
finish_ml <- function(m, fit, score, type, slopes, ll0) {
  clusters <- NULL
  if (type != "default") {
    robust <- sandwich_vcov(fit$vcov, score(fit$coefficients), m$w,
                            m$extra$cluster, small = NULL)
    fit$vcov <- robust$vcov
    clusters <- robust$clusters
  }
  if (type == "default" && !is.null(ll0)) {
    chi2 <- max(0, 2 * (fit$loglik - ll0))
    df <- length(slopes)
    test <- "LR"
  } else {
    wald <- wald_chi2(fit$coefficients, fit$vcov, slopes)
    chi2 <- wald$chi2
    df <- wald$df
    test <- "Wald"
  }
  if (!df) chi2 <- NA_real_
  fit$stats <- list(
    n = sum(m$w), clusters = clusters, test = test, chi2 = chi2,
    df_model = df, p = stats::pchisq(chi2, df, lower.tail = FALSE),
    ll = fit$loglik, ll0 = ll0,
    r2_pseudo = if (!is.null(ll0)) 1 - fit$loglik / ll0)
  fit
}

vce_note <- function(type) {
  c(if (type == "robust") "Robust standard errors",
    if (type == "cluster") "Standard errors adjusted for clusters")
}

# the common arguments of the single-equation likelihood commands
prepare_ml <- function(data, formula, cluster, weight, vce, noconstant,
                       exposure = NULL, offset = NULL, more = list()) {
  cluster <- column_argument(data, cluster, "cluster")
  type <- vce_type(vce, cluster)
  source <- NULL
  for (name in c("exposure", "offset")) {
    quo <- if (name == "exposure") exposure else offset
    if (!is.null(quo) && length(some_columns(data, quo))) {
      source <- list(name = names(data)[some_columns(data, quo)][1],
                     log = name == "exposure")
    }
  }
  exposure <- column_argument(data, exposure, "exposure")
  offset <- column_argument(data, offset, "offset")
  if (!is.null(exposure) && !is.null(offset)) {
    stop("give 'exposure' or 'offset', not both", call. = FALSE)
  }
  if (!is.null(exposure)) {
    if (any(exposure <= 0, na.rm = TRUE)) {
      stop("'exposure' must be positive", call. = FALSE)
    }
    offset <- log(exposure)
  }
  extra <- list()
  extra$weight <- weight_argument(data, weight)
  extra$cluster <- cluster
  extra$offset <- offset
  extra <- c(extra, more)
  m <- drop_collinear(model_data(data, formula, extra, !noconstant))
  m$offset <- if (is.null(offset)) rep(0, length(m$rows)) else m$extra$offset
  m$offset_source <- source
  m$type <- type
  m
}

outcome_binary <- function(y) {
  if (!(is.numeric(y) || is.logical(y))) {
    stop("the outcome must be 0 or not 0", call. = FALSE)
  }
  as.numeric(y != 0)
}

# logit ------------------------------------------------------------------------

logit_command <- function(data, formula, or, vce, cluster, weight, noconstant,
                          level, command) {
  check_flags(list(or = or, noconstant = noconstant))
  z_value(level)
  m <- prepare_ml(data, formula, cluster, weight, vce, noconstant)
  y <- outcome_binary(m$y)
  x <- m$x
  w <- m$w
  positive <- sum(w * y) / sum(w)
  if (positive <= 0 || positive >= 1) {
    stop("the outcome does not vary", call. = FALSE)
  }
  sign <- 2 * (y == 1) - 1
  loglik <- function(b) stats::plogis(sign * drop(x %*% b), log.p = TRUE)
  score <- function(b) x * (y - stats::plogis(drop(x %*% b)))
  hessian <- function(b) {
    pr <- stats::plogis(drop(x %*% b))
    crossprod(x, x * (w * pr * (1 - pr)))
  }
  start <- stats::setNames(numeric(ncol(x)), colnames(x))
  fit <- ml_fit(start, loglik, score, w, column_scale(x), hessian = hessian)
  constant <- "(Intercept)" %in% colnames(x)
  ll0 <- if (constant) {
    sum(w) * (positive * log(positive) + (1 - positive) * log(1 - positive))
  }
  fit <- finish_ml(m, fit, score, m$type,
                   which(colnames(x) != "(Intercept)"), ll0)
  table <- coefficient_table(fit$coefficients, fit$vcov, Inf, level, or,
                             m$omitted)
  new_fit(command, "Logistic regression", m, fit, table, fit$stats, Inf,
          level, or, if (or) "Odds ratio" else "Coefficient",
          notes = c(vce_note(m$type), if (or && constant) {
            "Note: _cons (Intercept) estimates baseline odds."
          }))
}

logit <- function(data, ..., or = FALSE, vce = "default", cluster = NULL,
                  weight = NULL, noconstant = FALSE, level = 95) {
  logit_command(data, model_formula(rlang::exprs(...), parent.frame()), or,
                vce, rlang::enquo(cluster), rlang::enquo(weight), noconstant,
                level, "logit")
}

logistic <- function(data, ..., vce = "default", cluster = NULL,
                     weight = NULL, noconstant = FALSE, level = 95) {
  logit_command(data, model_formula(rlang::exprs(...), parent.frame()), TRUE,
                vce, rlang::enquo(cluster), rlang::enquo(weight), noconstant,
                level, "logistic")
}

# Alternative binary-response links use the shared GLM likelihood engine.
probit <- function(data, ..., vce = "default", cluster = NULL,
                   weight = NULL, noconstant = FALSE, level = 95) {
  fit <- glm_reg(data, ..., family = "binomial", link = "probit", vce = vce,
                 cluster = {{ cluster }}, weight = {{ weight }},
                 noconstant = noconstant, level = level)
  fit$command <- "probit"
  fit$title <- "Probit regression"
  fit
}

cloglog <- function(data, ..., vce = "default", cluster = NULL,
                    weight = NULL, noconstant = FALSE, level = 95) {
  fit <- glm_reg(data, ..., family = "binomial", link = "cloglog", vce = vce,
                 cluster = {{ cluster }}, weight = {{ weight }},
                 noconstant = noconstant, level = level)
  fit$command <- "cloglog"
  fit$title <- "Complementary log-log regression"
  fit
}

# Binomial regression for risks rather than odds.  A log link gives adjusted
# risk ratios; an identity link gives adjusted risk differences.
binreg <- function(data, ..., measure = c("rr", "rd"),
                   vce = "default", cluster = NULL, weight = NULL,
                   noconstant = FALSE, level = 95) {
  measure <- match.arg(measure)
  fit <- glm_reg(data, ..., family = "binomial",
                 link = if (measure == "rr") "log" else "identity",
                 eform = measure == "rr", vce = vce,
                 cluster = {{ cluster }}, weight = {{ weight }},
                 noconstant = noconstant, level = level)
  fit$command <- "binreg"
  fit$title <- if (measure == "rr") {
    "Binomial regression (risk ratios)"
  } else "Binomial regression (risk differences)"
  fit$heading <- if (measure == "rr") "Risk ratio" else "Risk difference"
  fit$measure <- measure
  fit
}

# counts -----------------------------------------------------------------------

outcome_count <- function(y) {
  if (!(is.numeric(y) || is.logical(y)) || any(y < 0)) {
    stop("the outcome must be a count, 0 or more", call. = FALSE)
  }
  if (any(y != round(y))) {
    warning("the outcome has values that are not whole numbers", call. = FALSE)
  }
  as.numeric(y)
}

poisson_pieces <- function(y, x, offset) {
  list(
    loglik = function(b) {
      eta <- drop(x %*% b) + offset
      y * eta - exp(eta) - lgamma(y + 1)
    },
    score = function(b) x * (y - exp(drop(x %*% b) + offset)),
    hessian = function(w) {
      function(b) crossprod(x, x * (w * exp(drop(x %*% b) + offset)))
    })
}

poisson_start <- function(y, x, offset, w) {
  start <- stats::setNames(numeric(ncol(x)), colnames(x))
  level <- log(max(sum(w * y), 0.5) / sum(w * exp(offset)))
  if ("(Intercept)" %in% names(start)) start["(Intercept)"] <- level
  start
}

poisson_reg <- function(data, ..., irr = FALSE, exposure = NULL,
                        offset = NULL, vce = "default", cluster = NULL,
                        weight = NULL, noconstant = FALSE, level = 95) {
  check_flags(list(irr = irr, noconstant = noconstant))
  z_value(level)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  m <- prepare_ml(data, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant, rlang::enquo(exposure),
                  rlang::enquo(offset))
  y <- outcome_count(m$y)
  x <- m$x
  w <- m$w
  parts <- poisson_pieces(y, x, m$offset)
  fit <- ml_fit(poisson_start(y, x, m$offset, w), parts$loglik, parts$score,
                w, column_scale(x), hessian = parts$hessian(w))
  constant <- "(Intercept)" %in% colnames(x)
  ll0 <- if (constant) {
    mu <- exp(m$offset) * sum(w * y) / sum(w * exp(m$offset))
    sum(w * (xlogy(y, mu) - mu - lgamma(y + 1)))
  }
  fit <- finish_ml(m, fit, parts$score, m$type,
                   which(colnames(x) != "(Intercept)"), ll0)
  mu <- exp(drop(x %*% fit$coefficients) + m$offset)
  df <- sum(w) - ncol(x)
  deviance <- 2 * sum(w * (xlogy(y, y / mu) - (y - mu)))
  pearson <- sum(w * (y - mu)^2 / mu)
  gof <- data.frame(
    test = c("Deviance", "Pearson"), chi2 = c(deviance, pearson), df = df,
    p = stats::pchisq(c(deviance, pearson), df, lower.tail = FALSE))
  table <- coefficient_table(fit$coefficients, fit$vcov, Inf, level, irr,
                             m$omitted)
  new_fit("poisson_reg", "Poisson regression", m, fit, table, fit$stats, Inf,
          level, irr, if (irr) "IRR" else "Coefficient",
          notes = vce_note(m$type), gof = gof)
}

nbreg <- function(data, ..., irr = FALSE, exposure = NULL, offset = NULL,
                  vce = "default", cluster = NULL, weight = NULL,
                  noconstant = FALSE, level = 95) {
  check_flags(list(irr = irr, noconstant = noconstant))
  z_value(level)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  m <- prepare_ml(data, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant, rlang::enquo(exposure),
                  rlang::enquo(offset))
  y <- outcome_count(m$y)
  w <- m$w
  negative_binomial <- function(x) {
    p <- ncol(x)
    loglik <- function(t) {
      alpha <- exp(t[p + 1L])
      eta <- drop(x %*% t[seq_len(p)]) + m$offset
      size <- 1 / alpha
      spread <- log1p(alpha * exp(eta))
      lgamma(y + size) - lgamma(y + 1) - lgamma(size) - size * spread +
        y * (t[p + 1L] + eta - spread)
    }
    score <- function(t) {
      alpha <- exp(t[p + 1L])
      eta <- drop(x %*% t[seq_len(p)]) + m$offset
      mu <- exp(eta)
      size <- 1 / alpha
      by_size <- digamma(y + size) - digamma(size) - log1p(alpha * mu) + 1 -
        (y + size) / (size + mu)
      cbind(x * ((y - mu) / (1 + alpha * mu)), -size * by_size)
    }
    # exact for the coefficients; the ln(alpha) row and column come from
    # central differences of the gradient in that direction alone
    hessian <- function(t) {
      alpha <- exp(t[p + 1L])
      mu <- exp(drop(x %*% t[seq_len(p)]) + m$offset)
      info <- matrix(0, p + 1L, p + 1L)
      info[seq_len(p), seq_len(p)] <-
        crossprod(x, x * (w * mu * (1 + alpha * y) / (1 + alpha * mu)^2))
      h <- 1e-5
      step <- replace(numeric(p + 1L), p + 1L, h)
      column <- (colSums(w * score(t - step)) -
                   colSums(w * score(t + step))) / (2 * h)
      info[, p + 1L] <- column
      info[p + 1L, ] <- column
      info
    }
    list(loglik = loglik, score = score, hessian = hessian)
  }
  fit_one <- function(x) {
    parts <- negative_binomial(x)
    poisson <- poisson_pieces(y, x, m$offset)
    first <- ml_fit(poisson_start(y, x, m$offset, w), poisson$loglik,
                    poisson$score, w, column_scale(x),
                    hessian = poisson$hessian(w))
    mu <- exp(drop(x %*% first$coefficients) + m$offset)
    moment <- sum(w * ((y - mu)^2 - y)) / sum(w * mu^2)
    start <- c(first$coefficients, "/lnalpha" = log(max(moment, 0.05)))
    fit <- ml_fit(start, parts$loglik, parts$score, w, c(column_scale(x), 1),
                  hessian = parts$hessian)
    fit$score <- parts$score
    fit$poisson <- first$loglik
    fit
  }
  x <- m$x
  fit <- fit_one(x)
  constant <- "(Intercept)" %in% colnames(x)
  ll0 <- if (constant) {
    fit_one(x[, "(Intercept)", drop = FALSE])$loglik
  }
  lr_alpha <- max(0, 2 * (fit$loglik - fit$poisson))
  p <- ncol(x)
  fit <- finish_ml(m, fit, fit$score, m$type,
                   which(colnames(x) != "(Intercept)"), ll0)
  main <- seq_len(p)
  table <- coefficient_table(fit$coefficients[main],
                             fit$vcov[main, main, drop = FALSE], Inf, level,
                             irr, m$omitted)
  lnalpha <- fit$coefficients[[p + 1L]]
  se <- sqrt(fit$vcov[p + 1L, p + 1L])
  half <- z_value(level) * se
  table <- rbind(table, data.frame(
    term = c("/lnalpha", "alpha"), estimate = c(lnalpha, exp(lnalpha)),
    se = c(se, exp(lnalpha) * se), statistic = NA_real_, p = NA_real_,
    lower = c(lnalpha - half, exp(lnalpha - half)),
    upper = c(lnalpha + half, exp(lnalpha + half))))
  fit$stats$alpha <- exp(lnalpha)
  lr <- NULL
  if (m$type == "default") {
    fit$stats$chi2_alpha <- lr_alpha
    fit$stats$p_alpha <- if (lr_alpha > 0) {
      stats::pchisq(lr_alpha, 1, lower.tail = FALSE) / 2
    } else 1
    lr <- paste0("LR test of alpha=0: chibar2(01) = ",
                 format_fixed(lr_alpha, 2), "  Prob >= chibar2 = ",
                 format_fixed(fit$stats$p_alpha, 3))
  }
  new_fit("nbreg", "Negative binomial regression (mean dispersion)", m, fit,
          table, fit$stats, Inf, level, irr,
          if (irr) "IRR" else "Coefficient",
          notes = c(vce_note(m$type), lr))
}

# ordered and multinomial outcomes ---------------------------------------------

outcome_categories <- function(y) {
  if (is.factor(y)) {
    y <- droplevels(y)
    return(list(code = as.integer(y), values = levels(y)))
  }
  values <- sort(unique(y), method = "radix")
  list(code = match(y, values), values = as.character(values))
}

ordered_command <- function(data, ..., or = FALSE, vce = "default",
                            cluster = NULL, weight = NULL, level = 95,
                            link = c("logit", "probit"), command,
                            title) {
  link <- match.arg(link)
  check_flags(list(or = or))
  z_value(level)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  m <- prepare_ml(data, formula, cluster, weight, vce, FALSE)
  outcome <- outcome_categories(m$y)
  k <- length(outcome$values)
  if (k < 2L) stop("the outcome does not vary", call. = FALSE)
  # the cutpoints take the place of the constant
  x <- m$x[, colnames(m$x) != "(Intercept)", drop = FALSE]
  m$assign <- m$assign[colnames(m$x) != "(Intercept)"]
  m$x <- x
  p <- ncol(x)
  y <- outcome$code
  w <- m$w
  distribution <- if (link == "logit") {
    list(cdf = stats::plogis, density = stats::dlogis, quantile = stats::qlogis)
  } else {
    list(cdf = stats::pnorm, density = stats::dnorm, quantile = stats::qnorm)
  }
  cuts <- p + seq_len(k - 1L)
  bounds <- function(t) {
    eta <- drop(x %*% t[seq_len(p)]) + numeric(length(y))
    edges <- c(-Inf, t[cuts], Inf)
    list(low = edges[y] - eta, high = edges[y + 1L] - eta)
  }
  probability <- function(b) {
    # where low > 0, the upper-tail form avoids cancellation
    upper <- b$low > 0
    pr <- distribution$cdf(b$high) - distribution$cdf(b$low)
    if (any(upper)) {
      pr[upper] <- distribution$cdf(-b$low[upper]) -
        distribution$cdf(-b$high[upper])
    }
    pr
  }
  is_cut <- outer(y, seq_len(k - 1L), "==")
  above_cut <- outer(y, seq_len(k - 1L) + 1L, "==")
  loglik <- function(t) {
    if (is.unsorted(t[cuts])) return(rep(-Inf, length(y)))
    log(probability(bounds(t)))
  }
  score <- function(t) {
    b <- bounds(t)
    pr <- probability(b)
    high <- distribution$density(b$high) / pr
    low <- distribution$density(b$low) / pr
    cbind(x * (low - high), high * is_cut - low * above_cut)
  }
  counts <- vapply(seq_len(k), function(j) sum(w[y == j]), numeric(1))
  start <- c(stats::setNames(numeric(p), colnames(x)),
             stats::setNames(
               distribution$quantile(cumsum(counts)[-k] / sum(counts)),
               paste0("/cut", seq_len(k - 1L))))
  fit <- ml_fit(start, loglik, score, w, c(column_scale(x), rep(1, k - 1L)))
  ll0 <- sum(counts * log(counts / sum(counts)))
  fit <- finish_ml(m, fit, score, m$type, seq_len(p), ll0)
  main <- seq_len(p)
  table <- coefficient_table(fit$coefficients[main],
                             fit$vcov[main, main, drop = FALSE], Inf, level,
                             or, setdiff(m$omitted, "(Intercept)"))
  limits <- coefficient_table(fit$coefficients[cuts],
                              fit$vcov[cuts, cuts, drop = FALSE], Inf, level)
  limits$statistic <- limits$p <- NA_real_
  new_fit(command, title, m, fit,
          rbind(table, limits), fit$stats, Inf, level, or,
          if (or) "Odds ratio" else "Coefficient",
          notes = vce_note(m$type), outcomes = outcome$values)
}

ologit <- function(data, ..., or = FALSE, vce = "default", cluster = NULL,
                   weight = NULL, level = 95) {
  ordered_command(data, ..., or = or, vce = vce,
                  cluster = rlang::enquo(cluster), weight = rlang::enquo(weight),
                  level = level, link = "logit",
                  command = "ologit", title = "Ordered logistic regression")
}

oprobit <- function(data, ..., vce = "default", cluster = NULL,
                    weight = NULL, level = 95) {
  ordered_command(data, ..., vce = vce,
                  cluster = rlang::enquo(cluster), weight = rlang::enquo(weight),
                  level = level, link = "probit",
                  command = "oprobit", title = "Ordered probit regression")
}

mlogit <- function(data, ..., base = NULL, rrr = FALSE, vce = "default",
                   cluster = NULL, weight = NULL, noconstant = FALSE,
                   level = 95) {
  check_flags(list(rrr = rrr, noconstant = noconstant))
  z_value(level)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  m <- prepare_ml(data, formula, rlang::enquo(cluster), rlang::enquo(weight),
                  vce, noconstant)
  outcome <- outcome_categories(m$y)
  k <- length(outcome$values)
  if (k < 2L) stop("the outcome does not vary", call. = FALSE)
  x <- m$x
  p <- ncol(x)
  n <- nrow(x)
  y <- outcome$code
  w <- m$w
  counts <- vapply(seq_len(k), function(j) sum(w[y == j]), numeric(1))
  # as in Stata, the most frequent outcome is the default base
  base_at <- if (is.null(base)) which.max(counts) else {
    match(as.character(base), outcome$values)
  }
  if (is.na(base_at)) stop("'base' is not one of the outcomes", call. = FALSE)
  others <- seq_len(k)[-base_at]
  probabilities <- function(t) {
    eta <- matrix(0, n, k)
    eta[, others] <- x %*% matrix(t, p, k - 1L)
    top <- eta[cbind(seq_len(n), max.col(eta, ties.method = "first"))]
    scaled <- exp(eta - top)
    total <- rowSums(scaled)
    list(eta = eta, log_total = top + log(total), p = scaled / total)
  }
  chosen <- outer(y, others, "==")
  loglik <- function(t) {
    pr <- probabilities(t)
    pr$eta[cbind(seq_len(n), y)] - pr$log_total
  }
  score <- function(t) {
    residual <- chosen - probabilities(t)$p[, others, drop = FALSE]
    do.call(cbind, lapply(seq_along(others), function(j) x * residual[, j]))
  }
  hessian <- function(t) {
    pr <- probabilities(t)$p[, others, drop = FALSE]
    q <- length(others)
    info <- matrix(0, p * q, p * q)
    for (j in seq_len(q)) {
      for (l in j:q) {
        v <- w * pr[, j] * ((j == l) - pr[, l])
        block <- crossprod(x, x * v)
        rows <- (j - 1L) * p + seq_len(p)
        cols <- (l - 1L) * p + seq_len(p)
        info[rows, cols] <- block
        info[cols, rows] <- t(block)
      }
    }
    info
  }
  names <- paste(rep(outcome$values[others], each = p),
                 rep(colnames(x), k - 1L), sep = ":")
  start <- stats::setNames(numeric(p * (k - 1L)), names)
  fit <- ml_fit(start, loglik, score, w, rep(column_scale(x), k - 1L),
                hessian = hessian)
  constant <- "(Intercept)" %in% colnames(x)
  ll0 <- if (constant) sum(counts * log(counts / sum(counts)))
  slopes <- which(rep(colnames(x) != "(Intercept)", k - 1L))
  fit <- finish_ml(m, fit, score, m$type, slopes, ll0)
  table <- coefficient_table(fit$coefficients, fit$vcov, Inf, level, rrr)
  new_fit("mlogit", "Multinomial logistic regression", m, fit, table,
          fit$stats, Inf, level, rrr, if (rrr) "RRR" else "Coefficient",
          notes = c(paste("Base outcome:", outcome$values[base_at]),
                    vce_note(m$type)),
          outcomes = outcome$values, base = base_at)
}

# conditional logistic regression ----------------------------------------------

clogit_reg <- function(data, ..., group, or = FALSE, level = 95) {
  check_flags(list(or = or))
  z_value(level)
  formula <- model_formula(rlang::exprs(...), parent.frame())
  id <- column_argument(data, rlang::enquo(group), "group")
  if (is.null(id)) stop("'group' is missing", call. = FALSE)
  m <- model_data(data, formula, list(group = id))
  y <- outcome_binary(m$y)
  g <- as.integer(factor(m$extra$group))
  # groups whose outcome never varies carry no information
  share <- stats::ave(y, g)
  informative <- share > 0 & share < 1
  if (!any(informative)) {
    stop("no group has both outcomes", call. = FALSE)
  }
  dropped <- length(unique(g[!informative]))
  x <- m$x[informative, colnames(m$x) != "(Intercept)", drop = FALSE]
  g <- g[informative]
  y <- y[informative]
  # remove predictors that do not vary within any group
  within <- x - apply(x, 2, function(v) stats::ave(v, g))
  within <- matrix(within, nrow(x), dimnames = dimnames(x))
  keep <- independent_columns(within, rep(1, nrow(x)))
  omitted <- colnames(x)[setdiff(seq_len(ncol(x)), keep)]
  x <- x[, keep, drop = FALSE]
  if (!ncol(x)) stop("no predictor varies within groups", call. = FALSE)
  frame <- list(time = rep(1, length(y)), y = y, x = x, g = g)
  cox <- stats::as.formula("survival::Surv(time, y) ~ x + strata(g)",
                           env = list2env(list(strata = survival::strata),
                                          parent = baseenv()))
  result <- survival::coxph(
    cox, data = frame, ties = "exact",
    control = survival::coxph.control(eps = 1e-12, toler.chol = 1e-14,
                                      iter.max = 100))
  b <- stats::setNames(result$coefficients, colnames(x))
  v <- result$var
  dimnames(v) <- list(colnames(x), colnames(x))
  ll <- result$loglik[2]
  ll0 <- result$loglik[1]
  chi2 <- 2 * (ll - ll0)
  m$assign <- m$assign[colnames(m$x) != "(Intercept)"][keep]
  m$x <- x
  m$omitted <- omitted
  m$rows <- m$rows[informative]
  m$w <- m$w[informative]
  stats <- list(n = length(y), test = "LR", chi2 = chi2, df_model = ncol(x),
                p = stats::pchisq(chi2, ncol(x), lower.tail = FALSE), ll = ll,
                ll0 = ll0, r2_pseudo = 1 - ll / ll0)
  table <- coefficient_table(b, v, Inf, level, or, omitted)
  new_fit("clogit_reg", "Conditional (fixed-effects) logistic regression", m,
          list(coefficients = b, vcov = v), table, stats, Inf, level, or,
          if (or) "Odds ratio" else "Coefficient",
          notes = if (dropped) {
            paste(dropped, "group(s) dropped: outcome does not vary.")
          })
}
