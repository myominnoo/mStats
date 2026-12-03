# Model checking after estimation: classification, ROC, goodness of fit,
# information criteria, collinearity and the proportional-hazards test.
#
# Each command takes the fitted model first, so it works in a pipe:
#   logistic(d, low ~ age) |> lroc()

require_command <- function(fit, commands, what) {
  check_fit(fit)
  if (!fit$command %in% commands) {
    stop("`", what, "` works after ", paste(commands, collapse = ", "),
         ", not ", fit$command, call. = FALSE)
  }
}

# rank of the model: coefficients that were estimated (not omitted)
model_rank <- function(fit) {
  v <- diag(fit$vcov)
  sum(is.finite(v) & v > 0)
}

# binary outcome, probabilities and weights in the estimation sample
binary_parts <- function(fit) {
  m <- fit$model
  eta <- drop(m$x %*% fit$coefficients[seq_len(ncol(m$x))])
  if (!is.null(m$offset)) eta <- eta + m$offset
  list(y = as.numeric(outcome_binary(m$y)), p = stats::plogis(eta), w = m$w,
       x = m$x, rows = m$rows)
}

# logistic statistics by covariate pattern ------------------------------------

# Hosmer, Lemeshow and Sturdivant's statistics, computed once per covariate
# pattern and given to every observation in that pattern, as Stata does.
logistic_patterns <- function(fit) {
  b <- binary_parts(fit)
  key <- do.call(paste, c(lapply(seq_len(ncol(b$x)), function(j) b$x[, j]),
                          sep = "\r"))
  # numbered in the order of the covariate values
  ordered <- do.call(order, lapply(seq_len(ncol(b$x)), function(j) b$x[, j]))
  levels <- unique(key[ordered])
  pattern <- match(key, levels)
  m <- rowsum(b$w, pattern)[, 1]
  events <- rowsum(b$w * b$y, pattern)[, 1]
  p <- b$p[match(seq_along(m), pattern)]
  x <- b$x[match(seq_along(m), pattern), , drop = FALSE]
  main <- seq_len(ncol(b$x))
  v <- fit$vcov[main, main, drop = FALSE]
  v[!is.finite(v)] <- 0
  expected <- m * p
  spread <- m * p * (1 - p)
  hat <- spread * rowSums((x %*% v) * x)
  pearson <- (events - expected) / sqrt(spread)
  deviance <- sign(events - expected) * sqrt(2 * (
    xlogy(events, events / expected) +
      xlogy(m - events, (m - events) / (m * (1 - p)))))
  list(pattern = pattern, rows = b$rows, m = m, events = events, p = p,
       hat = hat, pearson = pearson, deviance = deviance,
       rstandard = pearson / sqrt(1 - hat),
       dx2 = pearson^2 / (1 - hat),
       ddeviance = deviance^2 / (1 - hat),
       dbeta = pearson^2 * hat / (1 - hat)^2)
}

# residual types for predict() that are defined on the estimation sample
predict_residuals <- function(fit, type, n) {
  spread_to <- function(values, rows) replace(rep(NA_real_, n), rows, values)
  if (fit$command %in% c("logit", "logistic")) {
    s <- logistic_patterns(fit)
    value <- switch(type, pearson = s$pearson, deviance = s$deviance,
                    rstandard = s$rstandard, dx2 = s$dx2,
                    ddeviance = s$ddeviance, dbeta = s$dbeta, hat = s$hat,
                    number = seq_along(s$m))
    return(spread_to(value[s$pattern], s$rows))
  }
  m <- fit$model
  if (fit$command %in% c("poisson_reg", "glm_reg")) {
    eta <- drop(m$x %*% fit$coefficients[seq_len(ncol(m$x))])
    if (!is.null(m$offset)) eta <- eta + m$offset
    y <- as.numeric(m$y)
    if (fit$command == "poisson_reg") {
      mu <- exp(eta)
      pearson <- (y - mu) / sqrt(mu)
      unit <- 2 * (xlogy(y, y / mu) - (y - mu))
    } else {
      f <- fit$family
      size <- if (is.null(fit$trials)) 1 else fit$trials
      p <- f$linkinv(eta)
      mu <- size * p
      pearson <- (y - mu) / sqrt(size * f$variance(p))
      unit <- f$deviance(y, mu, size)
    }
    deviance <- sign(y - mu) * sqrt(pmax(unit, 0))
    return(spread_to(if (type == "pearson") pearson else deviance, m$rows))
  }
  # stcox
  cox <- fit$cox
  martingale <- unname(stats::residuals(cox, type = "martingale"))
  if (type == "mgale") return(spread_to(martingale, m$rows))
  if (type == "csnell") return(spread_to(fit$cox_frame$d - martingale, m$rows))
  stop("unknown residual type", call. = FALSE)
}

# Schoenfeld residuals, one column per covariate, on failure records only
schoenfeld_residuals <- function(fit, n) {
  cox <- fit$cox
  frame <- fit$cox_frame
  r <- as.matrix(stats::residuals(cox, type = "schoenfeld"))
  failed <- which(frame$d == 1)
  # survival lists failures by stratum, then time; order() keeps ties stable
  at <- failed[order(frame$s[failed], frame$t[failed])]
  out <- matrix(NA_real_, n, ncol(r),
                dimnames = list(NULL, colnames(fit$model$x)))
  out[fit$model$rows[at], ] <- r
  as.data.frame(out, optional = TRUE)
}

# classification, sensitivity and ROC ------------------------------------------

# sensitivity and specificity at every cutoff that changes the classification
cutoff_table <- function(b) {
  cutoffs <- c(0, sort(unique(b$p)), 1)
  positive <- b$y != 0
  total_d <- sum(b$w[positive])
  total_n <- sum(b$w[!positive])
  # weighted counts at or above each cutoff, by cumulative sums
  order_p <- sort(unique(b$p))
  at_d <- tapply(b$w[positive], factor(b$p[positive], levels = order_p), sum,
                 default = 0)
  at_n <- tapply(b$w[!positive], factor(b$p[!positive], levels = order_p), sum,
                 default = 0)
  above_d <- c(total_d, rev(cumsum(rev(at_d))), 0)
  above_n <- c(total_n, rev(cumsum(rev(at_n))), 0)
  data.frame(cutoff = cutoffs, sensitivity = above_d / total_d,
             specificity = 1 - above_n / total_n)
}

estat_classification <- function(fit, cutoff = 0.5) {
  require_command(fit, c("logit", "logistic"), "estat_classification")
  if (!is.numeric(cutoff) || length(cutoff) != 1L || cutoff < 0 || cutoff > 1) {
    stop("'cutoff' must be a number between 0 and 1", call. = FALSE)
  }
  b <- binary_parts(fit)
  d <- b$y != 0
  plus <- b$p >= cutoff
  count <- function(rows) sum(b$w[rows])
  counts <- matrix(c(count(plus & d), count(plus & !d),
                     count(!plus & d), count(!plus & !d)), 2, byrow = TRUE,
                   dimnames = list(c("+", "-"), c("D", "~D")))
  share <- function(a, b) 100 * a / b
  rates <- data.frame(
    statistic = c("Sensitivity", "Specificity", "Positive predictive value",
                  "Negative predictive value", "False + rate for true ~D",
                  "False - rate for true D", "False + rate for classified +",
                  "False - rate for classified -", "Correctly classified"),
    condition = c("Pr( +| D)", "Pr( -|~D)", "Pr( D| +)", "Pr(~D| -)",
                  "Pr( +|~D)", "Pr( -| D)", "Pr(~D| +)", "Pr( D| -)", ""),
    percent = c(
      share(counts[1, 1], sum(counts[, 1])),
      share(counts[2, 2], sum(counts[, 2])),
      share(counts[1, 1], sum(counts[1, ])),
      share(counts[2, 2], sum(counts[2, ])),
      share(counts[1, 2], sum(counts[, 2])),
      share(counts[2, 1], sum(counts[, 1])),
      share(counts[1, 2], sum(counts[1, ])),
      share(counts[2, 1], sum(counts[2, ])),
      share(sum(diag(counts)), sum(counts))))
  outcome <- all.vars(fit$model$terms)[1]
  new_report("mstats_classification",
             list(table = rates, counts = counts, cutoff = cutoff,
                  outcome = outcome),
             list(list(title = "")))
}

print.mstats_classification <- function(x, ...) {
  width <- getOption("width")
  k <- x$counts
  cells <- rbind(cbind(k, rowSums(k)), c(colSums(k), sum(k)))
  columns <- list(c("Classified", "+", "-", "Total"),
                  c("D", format_values(cells[, 1])),
                  c("~D", format_values(cells[, 2])),
                  c("Total", format_values(cells[, 3])))
  lines <- c(paste("Logistic model for", x$outcome), "",
             table_lines(columns, width, left = 1L, rules = 2L), "",
             paste("Classified + if predicted Pr(D) >=", format_values(x$cutoff)),
             paste("True D defined as", x$outcome, "!= 0"), "")
  t <- x$table
  label <- paste(format(t$statistic), format(t$condition))
  lines <- c(lines, paste0(label, "  ", format(format_fixed(t$percent, 2),
                                                justify = "right"), "%"))
  cat(vapply(lines, fit_text, character(1), width = width), sep = "\n")
  invisible(x)
}

lsens <- function(fit, nograph = FALSE) {
  require_command(fit, c("logit", "logistic"), "lsens")
  check_flags(list(nograph = nograph))
  table <- cutoff_table(binary_parts(fit))
  if (!nograph) {
    graphics::plot(table$cutoff, table$sensitivity, type = "s", ylim = c(0, 1),
                   xlab = "Probability cutoff",
                   ylab = "Sensitivity/Specificity")
    graphics::lines(table$cutoff, table$specificity, type = "s", lty = 2)
    graphics::legend("right", c("Sensitivity", "Specificity"), lty = 1:2,
                     bty = "n")
  }
  invisible(new_report("mstats_lsens", list(table = table), list()))
}

print.mstats_lsens <- function(x, ...) {
  cat("Sensitivity and specificity at", nrow(x$table), "cutoffs\n")
  invisible(x)
}

lroc <- function(fit, nograph = FALSE) {
  require_command(fit, c("logit", "logistic"), "lroc")
  check_flags(list(nograph = nograph))
  b <- binary_parts(fit)
  cuts <- cutoff_table(b)
  curve <- data.frame(cutoff = cuts$cutoff,
                      false_positive = 1 - cuts$specificity,
                      sensitivity = cuts$sensitivity)
  curve <- curve[order(curve$false_positive, curve$sensitivity), ]
  rownames(curve) <- NULL
  area <- sum(diff(curve$false_positive) *
                (utils::head(curve$sensitivity, -1) +
                   utils::tail(curve$sensitivity, -1)) / 2)
  if (!nograph) {
    graphics::plot(curve$false_positive, curve$sensitivity, type = "o",
                   pch = 20, cex = 0.5, xlim = c(0, 1), ylim = c(0, 1),
                   xlab = "1 - specificity", ylab = "Sensitivity",
                   main = paste("Area under ROC curve =", format_fixed(area, 4)))
    graphics::abline(0, 1, col = "grey")
  }
  result <- new_report("mstats_lroc",
                       list(table = curve, area = area, n = sum(b$w),
                            outcome = all.vars(fit$model$terms)[1]),
                       list())
  if (nograph) result else invisible(result)
}

print.mstats_lroc <- function(x, ...) {
  cat(paste("Logistic model for", x$outcome), "",
      paste("Number of observations =", format_values(x$n)),
      paste("Area under ROC curve   =", format_fixed(x$area, 4)), sep = "\n")
  invisible(x)
}

# goodness of fit --------------------------------------------------------------

# Stata's default percentile: the mean of two values where the rank is whole
stata_percentile <- function(x, w, k) {
  o <- order(x)
  x <- x[o]
  cw <- cumsum(w[o])
  target <- cw[length(cw)] * k / 100
  vapply(target, function(t) {
    at <- which(abs(cw - t) < 1e-9 * max(1, t))
    if (length(at)) (x[at[1]] + x[min(at[1] + 1L, length(x))]) / 2 else {
      x[which(cw > t)[1]]
    }
  }, numeric(1))
}

estat_gof <- function(fit, group = NULL, table = FALSE) {
  require_command(fit, c("logit", "logistic", "poisson_reg"), "estat_gof")
  check_flags(list(table = table))
  outcome <- all.vars(fit$model$terms)[1]
  if (fit$command == "poisson_reg") {
    if (!is.null(group)) stop("'group' is for logistic models", call. = FALSE)
    stats <- fit$gof
    stats$n <- sum(fit$model$w)
    return(new_report("mstats_gof",
                      list(table = NULL, stats = stats, kind = "poisson",
                           outcome = outcome), list()))
  }
  s <- logistic_patterns(fit)
  rank <- model_rank(fit)
  n <- sum(s$m)
  if (is.null(group)) {
    chi2 <- sum(s$pearson^2)
    df <- length(s$m) - rank
    groups <- data.frame(group = seq_along(s$m), prob = s$p, obs_1 = s$events,
                         exp_1 = s$m * s$p, obs_0 = s$m - s$events,
                         exp_0 = s$m * (1 - s$p), total = s$m)
    stats <- data.frame(n = n, patterns = length(s$m), test = "Pearson",
                        chi2 = chi2, df = df)
  } else {
    if (!is.numeric(group) || length(group) != 1L || group < 2 ||
        group != round(group)) {
      stop("'group' must be a whole number of 2 or more", call. = FALSE)
    }
    b <- binary_parts(fit)
    bounds <- stata_percentile(b$p, b$w, 100 * seq_len(group) / group)
    bounds[group] <- max(b$p)
    at <- findInterval(b$p, bounds, left.open = TRUE) + 1L
    at[b$p <= bounds[1]] <- 1L
    sum_by <- function(v) {
      out <- numeric(group)
      sums <- rowsum(v, at)
      out[as.integer(rownames(sums))] <- sums[, 1]
      out
    }
    total <- sum_by(b$w)
    obs_1 <- sum_by(b$w * b$y)
    exp_1 <- sum_by(b$w * b$p)
    groups <- data.frame(group = seq_len(group), prob = bounds, obs_1 = obs_1,
                         exp_1 = exp_1, obs_0 = total - obs_1,
                         exp_0 = total - exp_1, total = total)
    groups <- groups[groups$total > 0, ]
    chi2 <- with(groups, sum((obs_1 - exp_1)^2 / (exp_1 * (1 - exp_1 / total))))
    df <- nrow(groups) - 2L
    stats <- data.frame(n = n, groups = nrow(groups), test = "Hosmer-Lemeshow",
                        chi2 = chi2, df = df)
  }
  stats$p <- stats::pchisq(stats$chi2, stats$df, lower.tail = FALSE)
  new_report("mstats_gof",
             list(table = groups, stats = stats, kind = "logistic",
                  show_table = table, outcome = outcome), list())
}

print.mstats_gof <- function(x, ...) {
  width <- getOption("width")
  s <- x$stats
  lines <- c(paste("Goodness-of-fit test after", if (x$kind == "poisson") {
    "Poisson" } else "logistic", "model"), paste("Variable:", x$outcome), "")
  if (x$kind == "poisson") {
    lines <- c(lines, paste("Number of observations =", format_values(s$n[1])),
               paste0(s$test, " goodness-of-fit = ", format_fixed(s$chi2, 4),
                      "  Prob > chi2(", s$df, ") = ", format_fixed(s$p, 4)))
  } else {
    if (isTRUE(x$show_table)) {
      g <- x$table
      columns <- list(c("Group", g$group), c("Prob", format_fixed(g$prob, 4)),
                      c("Obs_1", format_values(g$obs_1)),
                      c("Exp_1", format_fixed(g$exp_1, 1)),
                      c("Obs_0", format_values(g$obs_0)),
                      c("Exp_0", format_fixed(g$exp_0, 1)),
                      c("Total", format_values(g$total)))
      lines <- c(lines, table_lines(columns, width, left = integer()), "")
    }
    count <- if (!is.null(s$patterns)) {
      paste("Number of covariate patterns =", format_values(s$patterns))
    } else paste("Number of groups =", s$groups)
    label <- if (s$test == "Pearson") "Pearson chi2(" else {
      "Hosmer-Lemeshow chi2("
    }
    lines <- c(lines, paste("Number of observations =", format_values(s$n)),
               count, paste0(label, s$df, ") = ", format_fixed(s$chi2, 2)),
               paste("Prob > chi2 =", format_fixed(s$p, 4)))
  }
  cat(vapply(lines, fit_text, character(1), width = width), sep = "\n")
  invisible(x)
}

# information criteria ---------------------------------------------------------

estat_ic <- function(fit, ..., all = FALSE, n = NULL) {
  check_flags(list(all = all))
  fits <- c(list(fit), list(...))
  labels <- c(deparse(substitute(fit)),
              vapply(as.list(substitute(list(...)))[-1], deparse,
                     character(1)))
  rows <- lapply(fits, function(f) {
    check_fit(f)
    s <- f$stats
    if (is.null(s$ll)) {
      stop("`estat_ic` needs a model fitted by maximum likelihood, not ",
           f$command, call. = FALSE)
    }
    ll0 <- s$ll0
    if (f$command == "regress" && "(Intercept)" %in% names(f$coefficients)) {
      y <- as.numeric(f$model$y)
      w <- f$model$w
      tss <- sum(w * (y - sum(w * y) / sum(w))^2)
      ll0 <- -sum(w) / 2 * (log(2 * pi * tss / sum(w)) + 1)
    }
    size <- if (is.null(n)) s$n else n
    k <- model_rank(f)
    data.frame(n = size, ll0 = if (is.null(ll0)) NA_real_ else ll0,
               ll = s$ll, df = k, aic = -2 * s$ll + 2 * k,
               bic = -2 * s$ll + log(size) * k,
               aicc = -2 * s$ll + 2 * k + 2 * k * (k + 1) / (size - k - 1),
               caic = -2 * s$ll + k * (log(size) + 1))
  })
  table <- cbind(model = labels, do.call(rbind, rows))
  new_report("mstats_ic", list(table = table, all = all), list())
}

print.mstats_ic <- function(x, ...) {
  width <- getOption("width")
  t <- x$table
  number <- function(v) ifelse(is.na(v), ".", format(signif(v, 7)))
  columns <- list(c("Model", t$model), c("N", format_values(t$n)),
                  c("ll(null)", number(t$ll0)), c("ll(model)", number(t$ll)),
                  c("df", t$df), c("AIC", number(t$aic)),
                  c("BIC", number(t$bic)))
  if (x$all) {
    columns <- c(columns, list(c("AICc", number(t$aicc)),
                               c("CAIC", number(t$caic))))
  }
  cat(paste(if (x$all) "Information criteria" else
    "Akaike's information criterion and Bayesian information criterion"),
    table_lines(columns, width, left = 1L),
    "Note: BIC uses N = number of observations.", sep = "\n")
  invisible(x)
}

# variance inflation -------------------------------------------------------------

estat_vif <- function(fit, uncentered = FALSE) {
  require_command(fit, "regress", "estat_vif")
  check_flags(list(uncentered = uncentered))
  x <- fit$model$x
  w <- fit$model$w
  keep <- colnames(x) != "(Intercept)" & !colnames(x) %in% fit$model$omitted
  if (!uncentered && !"(Intercept)" %in% colnames(x)) {
    stop("use `uncentered = TRUE` for a model without a constant",
         call. = FALSE)
  }
  terms <- colnames(x)[keep]
  if (length(terms) < 2L && !uncentered) {
    stop("`estat_vif` needs at least two predictors", call. = FALSE)
  }
  vif <- vapply(terms, function(name) {
    others <- x[, setdiff(colnames(x)[keep | colnames(x) == "(Intercept)"],
                          name), drop = FALSE]
    if (uncentered) others <- others[, colnames(others) != "(Intercept)",
                                     drop = FALSE]
    target <- x[, name]
    fitted <- stats::lm.wfit(others, target, w)
    rss <- sum(w * fitted$residuals^2)
    tss <- if (uncentered) sum(w * target^2) else {
      sum(w * (target - sum(w * target) / sum(w))^2)
    }
    tss / rss
  }, numeric(1))
  table <- data.frame(variable = terms, vif = unname(vif),
                      inverse = 1 / unname(vif))
  table <- table[order(-table$vif), ]
  rownames(table) <- NULL
  new_report("mstats_vif", list(table = table, mean = mean(table$vif)),
             list())
}

print.mstats_vif <- function(x, ...) {
  t <- x$table
  columns <- list(c("Variable", t$variable, "Mean VIF"),
                  c("VIF", format_fixed(c(t$vif, x$mean), 2)),
                  c("1/VIF", c(format_fixed(t$inverse, 6), "")))
  cat(table_lines(columns, getOption("width"), left = integer(),
                  rules = nrow(t)), sep = "\n")
  invisible(x)
}

# proportional hazards ---------------------------------------------------------

estat_phtest <- function(fit, detail = FALSE,
                         time = c("identity", "log", "km", "rank")) {
  require_command(fit, "stcox", "estat_phtest")
  check_flags(list(detail = detail))
  time <- match.arg(time)
  if (!length(fit$coefficients)) stop("the model has no covariates",
                                     call. = FALSE)
  zph <- survival::cox.zph(fit$cox, transform = time, terms = FALSE,
                           global = FALSE)
  # Grambsch and Therneau's (1994) tests with the approximate variance, as
  # Stata computes them; survival >= 3.0 uses an exact variance instead.
  residual <- as.matrix(stats::residuals(fit$cox, type = "schoenfeld"))
  v <- fit$cox$var
  deaths <- nrow(residual)
  g <- zph$x - mean(zph$x)
  scaled <- deaths * residual %*% v
  rho <- vapply(seq_len(ncol(scaled)), function(j) stats::cor(g, scaled[, j]),
                numeric(1))
  chi2 <- drop(g %*% scaled)^2 / (diag(v) * deaths * sum(g^2))
  u <- drop(g %*% residual)
  global <- drop(u %*% v %*% u) * deaths / sum(g^2)
  k <- length(chi2)
  t <- data.frame(chisq = c(chi2, global), df = c(rep(1, k), k))
  t$p <- stats::pchisq(t$chisq, t$df, lower.tail = FALSE)
  terms <- colnames(fit$model$x)
  table <- data.frame(term = c(terms, "Global test"),
                      rho = c(rho, NA_real_), chi2 = t$chisq, df = t$df,
                      p = t$p)
  new_report("mstats_phtest", list(table = table, detail = detail,
                                   time = time), list())
}

print.mstats_phtest <- function(x, ...) {
  width <- getOption("width")
  t <- x$table
  if (!x$detail) t <- t[nrow(t), ]
  columns <- list(c("", t$term),
                  c("rho", ifelse(is.na(t$rho), "", format_fixed(t$rho, 5))),
                  c("chi2", format_fixed(t$chi2, 2)), c("df", t$df),
                  c("Prob>chi2", format_fixed(t$p, 4)))
  cat("Test of proportional-hazards assumption",
      paste("Time function:", switch(x$time, identity = "analysis time",
                                     log = "log of analysis time",
                                     km = "1 - Kaplan-Meier", rank = "rank")),
      table_lines(columns, width, left = 1L,
                  rules = if (x$detail) nrow(t) - 1L else integer()),
      sep = "\n")
  invisible(x)
}
