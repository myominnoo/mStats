# Power and sample size for common two-group comparisons, modelled on Stata's
# `power` commands. Give either the sample size or the power; the other is
# solved for. `n` is the total over both groups, as in Stata.

power_twomeans <- function(mean1, mean2, sd = 1, n = NULL, power = NULL,
                           alpha = 0.05, ratio = 1, sided = 2) {
  setup <- power_setup(n, power, alpha, ratio, sided)
  check_number(mean1, "mean1")
  check_number(mean2, "mean2")
  check_number(sd, "sd")
  if (sd <= 0) stop("'sd' must be positive", call. = FALSE)
  delta <- abs(mean2 - mean1)
  if (delta == 0) stop("the two means must differ", call. = FALSE)
  power_at <- function(n1) {
    n2 <- ceiling(ratio * n1)
    df <- n1 + n2 - 2
    ncp <- delta / (sd * sqrt(1 / n1 + 1 / n2))
    power_t(ncp, df, alpha, sided)
  }
  sizes <- power_solve(power_at, setup, ratio, minimum = 2)
  new_power("two-sample means test", "t test assuming sd1 = sd2 = sd",
            paste0("Ho: m2 = m1  versus  Ha: m2 ", if (sided == 2) "!=" else
                   if (mean2 > mean1) ">" else "<", " m1"),
            sizes, alpha, ratio,
            c(delta = delta, m1 = mean1, m2 = mean2, sd = sd))
}

power_twoproportions <- function(p1, p2, n = NULL, power = NULL, alpha = 0.05,
                                 ratio = 1, sided = 2) {
  setup <- power_setup(n, power, alpha, ratio, sided)
  for (p in c("p1", "p2")) {
    v <- get(p)
    check_number(v, p)
    if (v <= 0 || v >= 1) stop("'", p, "' must be between 0 and 1", call. = FALSE)
  }
  delta <- abs(p2 - p1)
  if (delta == 0) stop("the two proportions must differ", call. = FALSE)
  power_at <- function(n1) {
    n2 <- ceiling(ratio * n1)
    pbar <- (n1 * p1 + n2 * p2) / (n1 + n2)
    se0 <- sqrt(pbar * (1 - pbar) * (1 / n1 + 1 / n2))
    se1 <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
    za <- stats::qnorm(1 - alpha / sided)
    upper <- stats::pnorm((delta - za * se0) / se1)
    if (sided == 2) upper + stats::pnorm((-delta - za * se0) / se1) else upper
  }
  sizes <- power_solve(power_at, setup, ratio, minimum = 2)
  new_power("two-sample proportions test", "Pearson's chi-squared test",
            paste0("Ho: p2 = p1  versus  Ha: p2 ", if (sided == 2) "!=" else
                   if (p2 > p1) ">" else "<", " p1"),
            sizes, alpha, ratio, c(delta = delta, p1 = p1, p2 = p2))
}

# Schoenfeld's formula: events needed to detect a hazard ratio. `n` here is
# the number of events; give `prob_event` to see the matching total sample size.
power_cox <- function(hr, events = NULL, power = NULL, alpha = 0.05,
                      p_exposed = 0.5, prob_event = NULL, sided = 2) {
  check_number(hr, "hr")
  if (hr <= 0 || hr == 1) stop("'hr' must be positive and not 1", call. = FALSE)
  if (xor(is.null(events), is.null(power)) == FALSE) {
    stop("give exactly one of `events` and `power`", call. = FALSE)
  }
  if (!sided %in% 1:2) stop("'sided' must be 1 or 2", call. = FALSE)
  check_prob(alpha, "alpha")
  check_prob(p_exposed, "p_exposed")
  if (!is.null(prob_event)) check_prob(prob_event, "prob_event")
  za <- stats::qnorm(1 - alpha / sided)
  scale <- sqrt(p_exposed * (1 - p_exposed)) * abs(log(hr))
  if (is.null(events)) {
    check_prob(power, "power")
    events <- ceiling((za + stats::qnorm(power))^2 / scale^2)
    reached <- stats::pnorm(sqrt(events) * scale - za)
  } else {
    check_number(events, "events")
    reached <- stats::pnorm(sqrt(events) * scale - za)
  }
  total <- if (!is.null(prob_event)) ceiling(events / prob_event)
  table <- data.frame(alpha = alpha, power = reached, events = events,
                      n = if (is.null(total)) NA_real_ else total,
                      hr = hr, p_exposed = p_exposed)
  new_report("mstats_power",
             list(table = table, kind = "Cox proportional hazards model",
                  method = "Schoenfeld's log-rank approximation",
                  hypothesis = paste0("Ho: HR = 1  versus  Ha: HR ",
                                      if (sided == 2) "!=" else if (hr > 1) ">" else "<",
                                      " 1"),
                  cox = TRUE), list())
}

# helpers ------------------------------------------------------------------

check_number <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x)) {
    stop("'", name, "' must be a single number", call. = FALSE)
  }
}

check_prob <- function(x, name) {
  check_number(x, name)
  if (x <= 0 || x >= 1) stop("'", name, "' must be between 0 and 1", call. = FALSE)
}

power_setup <- function(n, power, alpha, ratio, sided) {
  if (is.null(n) == is.null(power)) {
    stop("give exactly one of `n` and `power`", call. = FALSE)
  }
  check_prob(alpha, "alpha")
  check_number(ratio, "ratio")
  if (ratio <= 0) stop("'ratio' must be positive", call. = FALSE)
  if (!sided %in% 1:2) stop("'sided' must be 1 or 2", call. = FALSE)
  if (!is.null(n)) check_number(n, "n") else check_prob(power, "power")
  list(n = n, power = power)
}

power_t <- function(ncp, df, alpha, sided) {
  crit <- stats::qt(1 - alpha / sided, df)
  upper <- stats::pt(crit, df, ncp = ncp, lower.tail = FALSE)
  if (sided == 2) upper + stats::pt(-crit, df, ncp = ncp) else upper
}

# Either power for a total n, or the smallest n that reaches the target power.
power_solve <- function(power_at, setup, ratio, minimum) {
  if (!is.null(setup$n)) {
    n1 <- setup$n / (1 + ratio)
    n2 <- setup$n - n1
    if (n1 < minimum || n2 < minimum) {
      stop("`n` is too small for the two groups", call. = FALSE)
    }
    return(list(n1 = n1, n2 = n2, power = power_at(n1)))
  }
  target <- setup$power
  n1 <- minimum
  while (power_at(n1) < target) {
    n1 <- if (n1 < 1000) n1 + 1 else ceiling(n1 * 1.02)
    if (n1 > 1e9) stop("the required sample size is too large", call. = FALSE)
  }
  if (n1 > 1000) {
    lower <- ceiling(n1 / 1.02)
    n1 <- lower
    while (power_at(n1) < target) n1 <- n1 + 1
  }
  list(n1 = n1, n2 = ceiling(ratio * n1), power = power_at(n1))
}

new_power <- function(kind, method, hypothesis, sizes, alpha, ratio, inputs) {
  table <- data.frame(alpha = alpha, power = sizes$power,
                      n = sizes$n1 + sizes$n2, n1 = sizes$n1, n2 = sizes$n2,
                      ratio = sizes$n2 / sizes$n1, t(inputs),
                      row.names = NULL)
  new_report("mstats_power",
             list(table = table, kind = kind, method = method,
                  hypothesis = hypothesis, cox = FALSE), list())
}

print.mstats_power <- function(x, ...) {
  t <- x$table
  width <- getOption("width")
  title <- paste0(if (isTRUE(x$cox)) "Estimated power and events for a "
                  else "Estimated sample sizes and power for a ", x$kind)
  keep <- setdiff(names(t), if (isTRUE(x$cox) && is.na(t$n)) "n")
  show <- function(name) {
    v <- t[[name]]
    if (name %in% c("n", "n1", "n2", "events")) format_values(v) else
      format_fixed(v, 4)
  }
  labels <- c(alpha = "alpha", power = "power", n = "N", n1 = "N1", n2 = "N2",
              events = "Events", ratio = "N2/N1", delta = "delta", m1 = "m1",
              m2 = "m2", sd = "sd", p1 = "p1", p2 = "p2", hr = "Hazard ratio",
              p_exposed = "Share exposed")
  names_shown <- unname(labels[keep])
  values <- vapply(keep, show, character(1))
  pad <- max(nchar(names_shown))
  cat(title, x$method, x$hypothesis, "",
      paste0(formatC(names_shown, width = pad), " = ", values), sep = "\n")
  invisible(x)
}
