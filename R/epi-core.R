# Estimators shared by the epidemiology commands.

z_value <- function(level) {
  if (!is.numeric(level) || length(level) != 1L || is.na(level) ||
      level <= 0 || level >= 100) {
    stop("'level' must be a number between 0 and 100", call. = FALSE)
  }
  stats::qnorm(1 - (1 - level / 100) / 2)
}

estimate <- function(measure, value, lower = NA_real_, upper = NA_real_,
                     method = "") {
  data.frame(measure = measure, estimate = value, lower = lower,
             upper = upper, method = method)
}

# an interval for a ratio from the standard error of its logarithm
log_interval <- function(ratio, se, z) {
  if (!is.finite(ratio) || ratio <= 0 || !is.finite(se)) {
    return(c(NA_real_, NA_real_))
  }
  ratio * exp(c(-1, 1) * z * se)
}

divide <- function(x, y) {
  out <- x / y
  zero <- y == 0
  out[zero] <- ifelse(x[zero] == 0, NA_real_, Inf)
  out
}

# Clopper-Pearson limits, as Stata's `cii proportions, exact`
binomial_exact <- function(k, n, level) {
  tail <- (1 - level / 100) / 2
  c(if (k <= 0) 0 else stats::qbeta(tail, k, n - k + 1),
    if (k >= n) 1 else stats::qbeta(1 - tail, k + 1, n - k))
}

# exposed share of cases turned into a ratio of rates (person-time data)
rate_ratio_exact <- function(a, b, n1, n0, level) {
  if (a + b == 0) return(c(NA_real_, NA_real_))
  p <- binomial_exact(a, a + b, level)
  (p * n0) / ((1 - p) * n1)
}

# Exact conditional interval for an odds ratio: inverts two one-sided Fisher
# tests (Stata's default for cc). Solved on the log scale to full precision.
odds_ratio_exact <- function(a, b, c, d, level) {
  m1 <- a + b
  n1 <- a + c
  n0 <- b + d
  support <- max(0, m1 - n0):min(n1, m1)
  if (length(support) < 2L) return(c(NA_real_, NA_real_))
  base <- stats::dhyper(support, n1, n0, m1, log = TRUE)
  tail_probability <- function(log_or, keep) {
    weight <- base + support * log_or
    weight <- exp(weight - max(weight))
    sum(weight[keep]) / sum(weight)
  }
  tail <- (1 - level / 100) / 2
  solve <- function(f) {
    exp(stats::uniroot(f, c(-30, 30), extendInt = "yes", tol = 1e-12)$root)
  }
  lower <- if (a == min(support)) 0 else {
    solve(function(t) tail_probability(t, support >= a) - tail)
  }
  upper <- if (a == max(support)) Inf else {
    solve(function(t) tail_probability(t, support <= a) - tail)
  }
  c(lower, upper)
}

# Cornfield's approximate interval for an odds ratio, solved by the iteration
# in Stata's Methods and formulas. It stops once a step is below 0.001, which
# reproduces Stata's printed limits.
odds_ratio_cornfield <- function(a, b, c, d, z) {
  m1 <- a + b
  m0 <- c + d
  n1 <- a + c
  attempt <- function(x, sign) {
    for (i in seq_len(200L)) {
      terms <- c(x, n1 - x, m1 - x, m0 - n1 + x)
      if (any(!is.finite(terms)) || any(terms <= 0)) return(NA_real_)
      new <- a + sign * z / sqrt(sum(1 / terms))
      if (abs(new - x) < 0.001) {
        inside <- c(new, n1 - new, m1 - new, m0 - n1 + new)
        if (any(inside <= 0)) return(NA_real_)
        return(new * (m0 - n1 + new) / ((n1 - new) * (m1 - new)))
      }
      x <- new
    }
    NA_real_
  }
  # with small counts the first start can fail: move the start outwards
  limit <- function(sign) {
    start <- a
    while (start >= 0 && start <= m1) {
      value <- attempt(start, sign)
      if (!is.na(value)) return(value)
      start <- start + sign
    }
    NA_real_
  }
  c(limit(-1), limit(1))
}

fisher_tails <- function(a, b, c, d) {
  m1 <- a + b
  n1 <- a + c
  n0 <- b + d
  upper <- stats::phyper(a - 1, n1, n0, m1, lower.tail = FALSE)
  lower <- stats::phyper(a, n1, n0, m1)
  two <- stats::fisher.test(matrix(c(a, c, b, d), 2),
                            conf.int = FALSE)$p.value
  c(one_sided = min(lower, upper), two_sided = two)
}

table_chi2 <- function(a, b, c, d) {
  t <- a + b + c + d
  divide((a * d - b * c)^2 * t,
         (a + b) * (c + d) * (a + c) * (b + d))
}

# attributable or prevented fractions for a ratio and its interval
fraction_rows <- function(ratio, interval, exposed_share, population_share,
                          method = "", odds = FALSE) {
  if (!is.finite(ratio)) return(NULL)
  if (ratio >= 1) {
    f <- function(r) (r - 1) / r
    rbind(estimate("Attr. frac. ex.", f(ratio), f(interval[1]),
                   if (isTRUE(is.infinite(interval[2]))) 1 else f(interval[2]),
                   method),
          estimate("Attr. frac. pop", f(ratio) * exposed_share))
  } else {
    prevented <- 1 - ratio
    population <- if (odds) {
      exposed_share * prevented / (exposed_share * prevented + ratio)
    } else prevented * population_share
    rbind(estimate("Prev. frac. ex.", prevented, 1 - interval[2],
                   1 - interval[1], method),
          estimate("Prev. frac. pop", population))
  }
}

# Combined estimates over strata ---------------------------------------------

# `s` is a data frame of stratum counts: a, b, c, d (or n1, n0 person-time).
mantel_haenszel <- function(s, kind, z) {
  if (kind == "irr") {
    t <- s$n1 + s$n0
    top <- s$a * s$n0 / t
    weight <- s$b * s$n1 / t
    value <- divide(sum(top), sum(weight))
    se <- sqrt(sum((s$a + s$b) * s$n1 * s$n0 / t^2) /
                 (sum(top) * sum(weight)))
  } else {
    n1 <- s$a + s$c
    n0 <- s$b + s$d
    t <- n1 + n0
    if (kind == "rr") {
      top <- s$a * n0 / t
      weight <- s$b * n1 / t
      value <- divide(sum(top, na.rm = TRUE), sum(weight, na.rm = TRUE))
      se <- sqrt(sum(((s$a + s$b) * n1 * n0 - s$a * s$b * t) / t^2,
                     na.rm = TRUE) / (sum(top, na.rm = TRUE) *
                                        sum(weight, na.rm = TRUE)))
    } else {
      keep <- t > 0
      r <- (s$a * s$d / t)[keep]
      w <- (s$b * s$c / t)[keep]
      p <- ((s$a + s$d) / t)[keep]
      q <- ((s$b + s$c) / t)[keep]
      weight <- s$b * s$c / t
      value <- divide(sum(r), sum(w))
      se <- sqrt(sum(p * r) / (2 * sum(r)^2) +
                   sum(p * w + q * r) / (2 * sum(r) * sum(w)) +
                   sum(q * w) / (2 * sum(w)^2))
    }
  }
  list(estimate = value, interval = log_interval(value, se, z),
       weight = weight)
}

# stratum estimates and variances (log scale for ratios)
stratum_effects <- function(s, kind) {
  if (kind %in% c("irr", "ird")) {
    r1 <- s$a / s$n1
    r0 <- s$b / s$n0
    if (kind == "irr") {
      return(list(effect = log(r1 / r0), variance = 1 / s$a + 1 / s$b))
    }
    return(list(effect = r1 - r0, variance = s$a / s$n1^2 + s$b / s$n0^2))
  }
  n1 <- s$a + s$c
  n0 <- s$b + s$d
  switch(kind,
    rr = list(effect = log((s$a / n1) / (s$b / n0)),
              variance = s$c / (s$a * n1) + s$d / (s$b * n0)),
    or = list(effect = log((s$a * s$d) / (s$b * s$c)),
              variance = 1 / s$a + 1 / s$b + 1 / s$c + 1 / s$d),
    rd = list(effect = s$a / n1 - s$b / n0,
              variance = s$a * s$c / n1^3 + s$b * s$d / n0^3))
}

is_ratio <- function(kind) kind %in% c("irr", "rr", "or")

pooled_direct <- function(s, kind, z) {
  e <- stratum_effects(s, kind)
  keep <- is.finite(e$effect) & is.finite(e$variance) & e$variance > 0
  w <- 1 / e$variance[keep]
  centre <- sum(w * e$effect[keep]) / sum(w)
  limits <- centre + c(-1, 1) * z / sqrt(sum(w))
  if (is_ratio(kind)) {
    list(estimate = exp(centre), interval = exp(limits))
  } else list(estimate = centre, interval = limits)
}

homogeneity <- function(s, kind, centre) {
  e <- stratum_effects(s, kind)
  keep <- is.finite(e$effect) & is.finite(e$variance) & e$variance > 0
  if (sum(keep) < 2L || !is.finite(centre)) return(NULL)
  at <- if (is_ratio(kind)) log(centre) else centre
  chi2 <- sum((e$effect[keep] - at)^2 / e$variance[keep])
  data.frame(chi2 = chi2, df = sum(keep) - 1L,
             p = stats::pchisq(chi2, sum(keep) - 1L, lower.tail = FALSE))
}

standardized <- function(s, kind, w, z) {
  total <- sum(w)
  if (kind %in% c("irr", "ird")) {
    n1 <- s$n1
    n0 <- s$n0
    v1 <- s$a / n1^2
    v0 <- s$b / n0^2
  } else {
    n1 <- s$a + s$c
    n0 <- s$b + s$d
    v1 <- s$a * s$c / n1^3
    v0 <- s$b * s$d / n0^3
  }
  if (kind == "or") {
    top <- w * s$a / s$c
    bottom <- sum(w * s$b / s$d)
    value <- sum(top) / bottom
    # variance of Greenland (1986), as in Stata's Methods and formulas
    se <- sqrt(sum(top^2 * (1 / s$a + 1 / s$b + 1 / s$c + 1 / s$d))) /
      sum(top)
    return(list(estimate = value, interval = log_interval(value, se, z)))
  }
  r1 <- s$a / n1
  r0 <- s$b / n0
  if (kind %in% c("ird", "rd")) {
    value <- sum(w * (r1 - r0)) / total
    se <- sqrt(sum(w^2 * (v1 + v0))) / total
    list(estimate = value, interval = value + c(-1, 1) * z * se)
  } else {
    value <- sum(w * r1) / sum(w * r0)
    se <- sqrt(sum(w^2 * v1) / sum(w * r1)^2 +
                 sum(w^2 * v0) / sum(w * r0)^2)
    list(estimate = value, interval = log_interval(value, se, z))
  }
}

breslow_day <- function(s, odds_ratio, tarone) {
  n1 <- s$a + s$c
  m1 <- s$a + s$b
  m0 <- s$c + s$d
  fitted <- mapply(function(n1, m1, m0) {
    if (abs(odds_ratio - 1) < 1e-12) return(n1 * m1 / (m1 + m0))
    # A (m0 - n1 + A) = psi (m1 - A)(n1 - A)
    qa <- 1 - odds_ratio
    qb <- m0 - n1 + odds_ratio * (m1 + n1)
    qc <- -odds_ratio * m1 * n1
    root <- sqrt(qb^2 - 4 * qa * qc)
    roots <- c(-qb + root, -qb - root) / (2 * qa)
    inside <- roots >= max(0, n1 - m0) - 1e-8 & roots <= min(n1, m1) + 1e-8
    roots[inside][1]
  }, n1, m1, m0)
  variance <- 1 / (1 / fitted + 1 / (m1 - fitted) + 1 / (n1 - fitted) +
                     1 / (m0 - n1 + fitted))
  keep <- is.finite(fitted) & is.finite(variance) & variance > 0
  chi2 <- sum((s$a[keep] - fitted[keep])^2 / variance[keep])
  if (tarone) {
    chi2 <- chi2 - (sum(s$a[keep]) - sum(fitted[keep]))^2 /
      sum(variance[keep])
  }
  df <- sum(keep) - 1L
  data.frame(chi2 = chi2, df = df,
             p = stats::pchisq(chi2, df, lower.tail = FALSE))
}

# Mantel-Haenszel test that the common odds ratio is 1
mh_test <- function(s) {
  n1 <- s$a + s$c
  n0 <- s$b + s$d
  m1 <- s$a + s$b
  m0 <- s$c + s$d
  t <- n1 + n0
  keep <- t > 1
  u <- sum((s$a - n1 * m1 / t)[keep])
  v <- sum((n1 * n0 * m1 * m0 / (t^2 * (t - 1)))[keep])
  chi2 <- divide(u^2, v)
  data.frame(chi2 = chi2, df = 1L,
             p = stats::pchisq(chi2, 1, lower.tail = FALSE))
}
