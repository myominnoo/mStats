# stcox and streg, modelled on Stata.

# model data for declared survival data; `...` are predictors or a one-sided
# formula
st_model <- function(data, expressions, env, cluster, vce, extra = list(),
                     constant = TRUE) {
  st <- st_data(data)
  if (length(expressions) == 1L && rlang::is_call(expressions[[1]], "~")) {
    if (length(expressions[[1]]) != 2L) {
      stop("the formula needs no outcome", call. = FALSE)
    }
    right <- expressions[[1]][[2]]
  } else if (length(expressions)) {
    right <- model_formula(c(list(quote(y)), expressions), env)[[3]]
  } else right <- 1
  formula <- stats::as.formula(call("~", as.name("_d"), right), env = env)
  cluster <- column_argument(data, cluster, "cluster")
  # with several records per subject, robust errors cluster on the id
  if (is.null(cluster) && identical(vce, "robust")) cluster <- st$id
  type <- vce_type(vce, cluster)
  extra$cluster <- cluster
  # a missing time drops the records that are not in use
  extra$t <- ifelse(st$use, st$t, NA)
  extra$t0 <- st$t0
  m <- model_data(data, formula, extra, constant)
  m <- drop_collinear(m)
  m$type <- type
  # predictions need each record's analysis time
  m$data[["_t"]] <- st$t
  id <- st$id[m$rows]
  m$counts <- list(
    subjects = if (is.null(id)) length(m$rows) else length(unique(id)),
    n = length(m$rows), failures = sum(m$y),
    time_at_risk = sum(m$extra$t - m$extra$t0))
  m
}

stcox <- function(data, ..., ties = "breslow", nohr = FALSE, strata = NULL,
                  vce = "default", cluster = NULL, level = 95) {
  check_flags(list(nohr = nohr))
  z_value(level)
  if (!is.character(ties) || length(ties) != 1L ||
      !ties %in% c("breslow", "efron", "exactp")) {
    stop("'ties' must be \"breslow\", \"efron\" or \"exactp\"",
         call. = FALSE)
  }
  strata <- column_argument(data, rlang::enquo(strata), "strata")
  # the constant is absorbed by the baseline hazard, but keeps factor coding
  m <- st_model(data, rlang::exprs(...), parent.frame(),
                rlang::enquo(cluster), vce,
                if (is.null(strata)) list() else list(strata = strata))
  keep <- colnames(m$x) != "(Intercept)"
  m$assign <- m$assign[keep]
  x <- m$x <- m$x[, keep, drop = FALSE]
  t <- m$extra$t
  t0 <- m$extra$t0
  d <- m$y
  if (!sum(d)) stop("there are no failures", call. = FALSE)
  if (ties == "exactp" && any(t0 > 0)) {
    stop("'exactp' is not supported with delayed entry or split records",
         call. = FALSE)
  }
  frame <- list(t0 = t0, t = t, d = d, x = x,
                s = if (is.null(strata)) rep(1L, length(t)) else {
                  as.integer(factor(m$extra$strata))
                })
  response <- if (ties == "exactp") "survival::Surv(t, d)" else {
    "survival::Surv(t0, t, d)"
  }
  right <- paste(c(if (ncol(x)) "x" else "1",
                   if (!is.null(strata)) "strata(s)"), collapse = " + ")
  cox <- stats::as.formula(
    paste(response, "~", right),
    env = list2env(list(strata = survival::strata), parent = baseenv()))
  arguments <- list(
    formula = cox, data = frame,
    ties = if (ties == "exactp") "exact" else ties,
    control = survival::coxph.control(eps = 1e-12, toler.chol = 1e-14,
                                      iter.max = 100, timefix = FALSE))
  if (m$type != "default") {
    arguments$cluster <- if (m$type == "cluster") m$extra$cluster else {
      seq_along(t)
    }
  }
  result <- do.call(survival::coxph, arguments)
  b <- stats::setNames(as.numeric(result$coefficients), colnames(x))
  # a model without predictors has no variance matrix at all
  v <- if (length(b)) {
    as.matrix(result$var)[seq_along(b), seq_along(b), drop = FALSE]
  } else matrix(0, 0, 0)
  dimnames(v) <- list(colnames(x), colnames(x))
  clusters <- NULL
  if (m$type != "default") {
    clusters <- length(unique(arguments$cluster))
    # Stata scales the Lin-Wei variance by G / (G - 1)
    v <- v * clusters / (clusters - 1)
    if (m$type == "robust") clusters <- NULL
  }
  ll <- result$loglik[length(result$loglik)]
  ll0 <- result$loglik[1]
  df <- length(b)
  if (m$type == "default") {
    chi2 <- 2 * (ll - ll0)
    test <- "LR"
  } else {
    chi2 <- wald_chi2(b, v, seq_along(b))$chi2
    test <- "Wald"
  }
  if (!df) chi2 <- NA_real_
  stats <- c(m$counts, list(
    clusters = clusters, test = test, chi2 = chi2, df_model = df,
    p = stats::pchisq(chi2, df, lower.tail = FALSE), ll = ll, ll0 = ll0))
  table <- coefficient_table(b, v, Inf, level, !nohr, m$omitted)
  method <- c(breslow = "Breslow", efron = "Efron",
              exactp = "exact partial-likelihood")[[ties]]
  new_fit("stcox", paste("Cox regression with", method, "method for ties"), m,
          list(coefficients = b, vcov = v), table, stats, Inf, level, !nohr,
          if (nohr) "Coefficient" else "Haz. ratio",
          notes = c(vce_note(m$type),
                    st_counts(m$counts)), ties = ties,
          cox = result, cox_frame = frame)
}

st_counts <- function(counts) {
  paste0("Subjects = ", counts$subjects, ", failures = ",
         format_values(counts$failures), ", time at risk = ",
         format_values(counts$time_at_risk))
}

# parametric models ------------------------------------------------------------

# Log likelihood (per record, on the log-time scale, as Stata reports it) and
# scores. `eta` is the linear predictor and `a` the ancillary parameter.
st_distribution <- function(name, aft) {
  # log(t) where t > 0, else 0. The optimiser passes the same entry and exit
  # times on every call, so the last two results are kept.
  seen <- list()
  log0 <- function(t) {
    for (s in seen) if (identical(s$t, t)) return(s$log)
    out <- numeric(length(t))
    pos <- t > 0
    out[pos] <- log(t[pos])
    seen <<- c(list(list(t = t, log = out)), seen)[seq_len(min(2L, length(seen) + 1L))]
    out
  }
  zero <- function(t) !any(t > 0)
  if (name %in% c("exponential", "weibull", "gompertz")) {
    # cumulative hazard and its derivatives at time `t`
    hazard <- function(t, eta, a) {
      if (name == "gompertz") {
        g <- a
        base <- if (abs(g) < 1e-10) t else expm1(g * t) / g
        slope <- if (abs(g) < 1e-6) t^2 / 2 else (t * exp(g * t) - base) / g
        h <- exp(eta) * base
        return(list(h = h, by_eta = h, by_a = exp(eta) * slope))
      }
      p <- if (name == "weibull") exp(a) else 1
      u <- p * (log0(t) - if (aft) eta else 0)
      h <- exp(u + if (aft) 0 else eta)
      h[t <= 0] <- 0
      list(h = h, by_eta = if (aft) -p * h else h, by_a = h * u)
    }
    pieces <- function(t0, t, d, eta, a) {
      p <- if (name == "weibull") exp(a) else 1
      end <- hazard(t, eta, a)
      # without delayed entry the hazard at entry is zero; skip computing it
      begin <- if (zero(t0)) list(h = 0, by_eta = 0, by_a = 0) else
        hazard(t0, eta, a)
      # log of t times the hazard
      if (name == "gompertz") {
        event <- eta + a * t + log0(t)
        by_eta <- 1
        by_a <- t
      } else {
        event <- p * log0(t) + log(p) +
          if (aft) -p * eta else eta
        by_eta <- if (aft) -p else 1
        by_a <- 1 + p * (log0(t) - if (aft) eta else 0)
      }
      list(loglik = d * event - (end$h - begin$h),
           by_eta = d * by_eta - (end$by_eta - begin$by_eta),
           by_a = d * by_a - (end$by_a - begin$by_a))
    }
  } else {
    pieces <- function(t0, t, d, eta, a) {
      s <- exp(a)
      z <- (log0(t) - eta) / s
      late <- t0 > 0
      z0 <- (log0(t0) - eta) / s
      z0[!late] <- 0
      if (name == "lognormal") {
        log_surv <- function(z) {
          stats::pnorm(z, lower.tail = FALSE, log.p = TRUE)
        }
        rate <- function(z) {
          exp(stats::dnorm(z, log = TRUE) - log_surv(z))
        }
        density <- stats::dnorm(z, log = TRUE)
        score <- z
      } else {
        log_surv <- function(z) stats::plogis(-z, log.p = TRUE)
        rate <- stats::plogis
        density <- stats::dlogis(z, log = TRUE)
        score <- 2 * stats::plogis(z) - 1
      }
      entry <- numeric(length(t))
      entry_rate <- entry
      if (any(late)) {
        entry[late] <- log_surv(z0[late])
        entry_rate[late] <- rate(z0[late])
      }
      list(loglik = d * (density - a) + (1 - d) * log_surv(z) - entry,
           by_eta = (d * score + (1 - d) * rate(z) - entry_rate) / s,
           by_a = d * (z * score - 1) + (1 - d) * z * rate(z) -
             z0 * entry_rate)
    }
  }
  list(name = name, aft = aft, pieces = pieces,
       ancillary = switch(name, exponential = NULL, weibull = "/ln_p",
                          gompertz = "/gamma", lognormal = "/lnsigma",
                          loglogistic = "/lngamma"))
}

streg <- function(data, ..., distribution = "weibull", time = FALSE,
                  nohr = FALSE, vce = "default", cluster = NULL,
                  noconstant = FALSE, level = 95) {
  check_flags(list(time = time, nohr = nohr, noconstant = noconstant))
  z <- z_value(level)
  choices <- c("exponential", "weibull", "gompertz", "lognormal",
               "loglogistic")
  if (!is.character(distribution) || length(distribution) != 1L ||
      !distribution %in% choices) {
    stop("'distribution' must be one of ", paste(choices, collapse = ", "),
         call. = FALSE)
  }
  always_aft <- distribution %in% c("lognormal", "loglogistic")
  if (time && distribution == "gompertz") {
    stop("the Gompertz model has no accelerated-time form", call. = FALSE)
  }
  aft <- time || always_aft
  dist <- st_distribution(distribution, aft)
  m <- st_model(data, rlang::exprs(...), parent.frame(),
                rlang::enquo(cluster), vce, constant = !noconstant)
  d <- m$y
  t <- m$extra$t
  t0 <- m$extra$t0
  if (!sum(d)) stop("there are no failures", call. = FALSE)
  w <- m$w
  extra <- length(dist$ancillary)
  fit_one <- function(x) {
    p <- ncol(x)
    parts <- function(theta) {
      eta <- drop(x %*% theta[seq_len(p)]) + numeric(length(t))
      dist$pieces(t0, t, d, eta, if (extra) theta[p + 1L] else 0)
    }
    loglik <- function(theta) parts(theta)$loglik
    score <- function(theta) {
      result <- parts(theta)
      cbind(x * result$by_eta, if (extra) result$by_a)
    }
    start <- stats::setNames(numeric(p + extra),
                             c(colnames(x), dist$ancillary))
    if ("(Intercept)" %in% colnames(x)) {
      rate <- log(sum(d) / sum(t - t0))
      start["(Intercept)"] <- if (distribution %in% c("lognormal",
                                                      "loglogistic")) {
        mean(log(t))
      } else if (aft) -rate else rate
    }
    scale <- c(column_scale(x),
               if (extra) if (distribution == "gompertz") max(t) else 1)
    result <- ml_fit(start, loglik, score, w, scale)
    result$score <- score
    result
  }
  x <- m$x
  fit <- fit_one(x)
  constant <- "(Intercept)" %in% colnames(x)
  ll0 <- if (constant) fit_one(x[, "(Intercept)", drop = FALSE])$loglik
  p <- ncol(x)
  fit <- finish_ml(m, fit, fit$score, m$type,
                   which(colnames(x) != "(Intercept)"), ll0)
  eform <- !aft && !nohr
  main <- seq_len(p)
  table <- coefficient_table(fit$coefficients[main],
                             fit$vcov[main, main, drop = FALSE], Inf, level,
                             eform, m$omitted)
  if (extra) {
    value <- fit$coefficients[[p + 1L]]
    se <- sqrt(fit$vcov[p + 1L, p + 1L])
    row <- function(term, estimate, se, lower, upper, test = FALSE) {
      data.frame(term = term, estimate = estimate, se = se,
                 statistic = if (test) estimate / se else NA_real_,
                 p = if (test) 2 * stats::pnorm(-abs(estimate / se)) else {
                   NA_real_
                 }, lower = lower, upper = upper)
    }
    limits <- value + c(-1, 1) * z * se
    table <- rbind(table, row(dist$ancillary, value, se, limits[1],
                              limits[2], TRUE))
    if (distribution != "gompertz") {
      name <- switch(distribution, weibull = "p", lognormal = "sigma",
                     loglogistic = "gamma")
      table <- rbind(table, row(name, exp(value), exp(value) * se,
                                exp(limits[1]), exp(limits[2])))
    }
    if (distribution == "weibull") {
      table <- rbind(table, row("1/p", exp(-value), exp(-value) * se,
                                exp(-limits[2]), exp(-limits[1])))
    }
  }
  stats <- c(fit$stats, m$counts[c("subjects", "failures", "time_at_risk")])
  stats$n <- m$counts$n
  title <- paste(paste0(toupper(substr(distribution, 1, 1)),
                        substring(distribution, 2)),
                 if (aft) "AFT" else "PH", "regression")
  new_fit("streg", title, m, fit, table, stats, Inf, level, eform,
          if (eform) "Haz. ratio" else "Coefficient",
          notes = c(vce_note(m$type), st_counts(m$counts)),
          distribution = dist)
}

# predictions after the survival models
predict_survival <- function(fit, data, type, x, b) {
  p <- ncol(x)
  eta <- unname(drop(x %*% b[seq_len(p)]) + numeric(nrow(x)))
  if (type == "xb") return(eta)
  if (type == "hr") return(exp(eta))
  if (type == "stdp") {
    v <- fit$vcov[seq_len(p), seq_len(p), drop = FALSE]
    return(unname(sqrt(rowSums((x %*% v) * x))))
  }
  dist <- fit$distribution
  a <- if (length(dist$ancillary)) b[[p + 1L]] else 0
  if (type == "time") {
    # median survival time
    return(switch(dist$name,
      lognormal = , loglogistic = exp(eta),
      exponential = if (dist$aft) log(2) * exp(eta) else log(2) * exp(-eta),
      weibull = if (dist$aft) {
        exp(eta) * log(2)^exp(-a)
      } else (log(2) * exp(-eta))^exp(-a),
      gompertz = {
        inside <- 1 + a * log(2) * exp(-eta)
        if (abs(a) < 1e-10) log(2) * exp(-eta) else {
          ifelse(inside > 0, log(pmax(inside, 0)) / a, Inf)
        }
      }))
  }
  # survivor probability at each record's own analysis time
  if (!"_t" %in% names(data)) stop("'surv' needs the variable '_t'",
                                   call. = FALSE)
  t <- data[["_t"]]
  exp(dist$pieces(numeric(length(t)), t, numeric(length(t)), eta, a)$loglik)
}

# competing risks --------------------------------------------------------------

# Per-subject pseudo-likelihood scores of the Fine-Gray model: the Cox score
# (eta) plus the correction for estimating the censoring distribution (psi).
# Breslow ties and the left-continuous Kaplan-Meier censoring distribution
# follow Stata. Everything is cumulative sums over the distinct times.
fine_gray_scores <- function(x, t, event, compete, censored, b) {
  n <- length(t)
  p <- ncol(x)
  ez <- exp(drop(x %*% b))
  times <- sort(unique(t))
  m <- length(times)
  at <- match(t, times)
  sum_at <- function(v) {
    out <- matrix(0, m, NCOL(v))
    for (j in seq_len(NCOL(v))) out[, j] <- tabulate_sum(at, v[, j], m)
    out
  }
  at_risk <- rev(cumsum(rev(tabulate(at, m))))
  censor_n <- tabulate(at[censored], m)
  sc <- c(1, cumprod(1 - censor_n / at_risk))[seq_len(m)]  # S_c(t-)
  sc_i <- sc[at]
  lag <- function(v) {            # sum over strictly earlier times
    v <- as.matrix(v)
    rbind(0, apply(v, 2, cumsum))[seq_len(m), , drop = FALSE]
  }
  rev_cum <- function(v) {        # sum over this time and later ones
    v <- as.matrix(v)
    apply(v, 2, function(col) rev(cumsum(rev(col))))
  }
  keep_comp <- as.numeric(compete)
  e0 <- sum_at(cbind(ez))
  e1 <- sum_at(ez * x)
  c0 <- lag(sum_at(cbind(keep_comp * ez / sc_i)))
  c1 <- lag(sum_at(keep_comp * ez * x / sc_i))
  s0 <- rev_cum(e0) + sc * c0
  a <- (rev_cum(e1) + sc * c1) / drop(s0)
  d_k <- tabulate(at[event], m)
  g0 <- d_k / drop(s0)
  g1 <- d_k * a / drop(s0)
  # eta
  f0 <- cumsum(g0)[at]
  f1 <- apply(g1, 2, cumsum)[at, , drop = FALSE]
  tail0 <- rev(cumsum(rev(sc * g0)))
  tail0 <- c(tail0[-1], 0)[at]
  tail1 <- apply(sc * g1, 2, function(col) c(rev(cumsum(rev(col)))[-1], 0))[at, , drop = FALSE]
  eta <- as.numeric(event) * (x - a[at, , drop = FALSE]) -
    ez * ((x * f0 - f1) + keep_comp / sc_i * (x * tail0 - tail1))
  # psi
  a0 <- rev(cumsum(rev(sc * g0)))
  a1 <- apply(sc * g1, 2, function(col) rev(cumsum(rev(col))))
  q <- c1 * a0 - c0[, 1] * a1
  step <- q / at_risk
  psi <- as.numeric(censored) * step[at, , drop = FALSE] -
    apply(step * (censor_n / at_risk), 2, cumsum)[at, , drop = FALSE]
  eta + psi
}

tabulate_sum <- function(index, value, size) {
  out <- numeric(size)
  sums <- rowsum(value, index)
  out[as.integer(rownames(sums))] <- sums[, 1]
  out
}

stcrreg <- function(data, ..., compete, noshr = FALSE, level = 95) {
  check_flags(list(noshr = noshr))
  z_value(level)
  if (missing(compete)) {
    stop("'compete' must mark the competing events, such as compete = type == 2",
         call. = FALSE)
  }
  competing <- rlang::eval_tidy(rlang::enquo(compete), as.data.frame(data))
  if (!is.logical(competing) && !is.numeric(competing)) {
    stop("'compete' must mark competing events, such as compete = type == 2",
         call. = FALSE)
  }
  competing <- as.logical(competing)
  competing[is.na(competing)] <- FALSE
  if (length(competing) != nrow(data)) {
    stop("'compete' must give one value per row", call. = FALSE)
  }
  data$`_compete` <- competing
  m <- st_model(data, rlang::exprs(...), parent.frame(), rlang::quo(NULL),
                "robust", list(compete = data$`_compete`))
  keep <- colnames(m$x) != "(Intercept)"
  m$assign <- m$assign[keep]
  x <- m$x <- m$x[, keep, drop = FALSE]
  t <- m$extra$t
  d <- m$y
  if (any(m$extra$t0 > 0)) {
    stop("stcrreg does not support delayed entry or split records",
         call. = FALSE)
  }
  if (any(d == 1 & m$extra$compete)) {
    stop("competing events must be stset as censored", call. = FALSE)
  }
  if (!ncol(x)) stop("stcrreg needs at least one covariate", call. = FALSE)
  status <- factor(ifelse(d == 1, 1L, ifelse(m$extra$compete, 2L, 0L)),
                   levels = 0:2, labels = c("censor", "event", "compete"))
  frame <- data.frame(t = t, status = status, id = seq_along(t))
  frame$x <- x
  id <- NULL # finegray() finds `id` among the columns of `frame`
  fg <- survival::finegray(survival::Surv(t, status) ~ ., data = frame,
                           etype = "event", id = id, timefix = FALSE)
  result <- survival::coxph(
    survival::Surv(fgstart, fgstop, fgstatus) ~ x, data = fg,
    weights = fg$fgwt, cluster = fg$id, ties = "breslow",
    control = survival::coxph.control(eps = 1e-12, toler.chol = 1e-14,
                                      iter.max = 100, timefix = FALSE))
  b <- stats::setNames(as.numeric(result$coefficients), colnames(x))
  # Fine and Gray's sandwich variance, which includes the contribution of the
  # estimated censoring distribution, scaled by G / (G - 1) as Stata does
  groups <- length(t)
  u <- fine_gray_scores(x, t, d == 1, m$extra$compete & d == 0,
                        d == 0 & !m$extra$compete, b)
  bread <- as.matrix(result$naive.var)
  v <- bread %*% crossprod(u) %*% bread * groups / (groups - 1)
  dimnames(v) <- list(colnames(x), colnames(x))
  ll <- result$loglik[2]
  chi2 <- wald_chi2(b, v, seq_along(b))$chi2
  df <- length(b)
  counts <- m$counts
  counts$competing <- sum(m$extra$compete & d == 0)
  counts$censored <- sum(d == 0) - counts$competing
  stats <- c(counts, list(test = "Wald", chi2 = chi2, df_model = df,
                          p = stats::pchisq(chi2, df, lower.tail = FALSE),
                          ll = ll, ll0 = result$loglik[1]))
  table <- coefficient_table(b, v, Inf, level, !noshr, m$omitted)
  new_fit("stcrreg", "Competing-risks regression", m,
          list(coefficients = b, vcov = v), table, stats, Inf, level, !noshr,
          if (noshr) "Coefficient" else "SHR",
          notes = c("Robust standard errors",
                    paste0("Failed = ", sum(d), ", competing = ",
                           counts$competing, ", censored = ",
                           counts$censored)),
          cox = result)
}
