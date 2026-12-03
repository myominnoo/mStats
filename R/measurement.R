# Scale reliability, intraclass correlation, and standardized mean differences.

measurement_matrix <- function(data, selected, name) {
  if (length(selected) < 2L) {
    stop("`", name, "` needs at least two numeric variables", call. = FALSE)
  }
  values <- lapply(data[selected], function(x) {
    if (!column_class(x) %in% c("numeric", "logical")) {
      stop("`", name, "` needs numeric variables", call. = FALSE)
    }
    as.numeric(unclass(x))
  })
  out <- do.call(cbind, values)
  colnames(out) <- names(data)[selected]
  out
}

# alpha: Cronbach's coefficient alpha for a set of numeric item responses.
alpha <- function(data, ..., standardize = FALSE, item = FALSE) {
  check_data(data)
  check_flags(list(standardize = standardize, item = item))
  selected <- select_columns(data, ...)
  x <- measurement_matrix(data, selected, "alpha")
  x <- x[stats::complete.cases(x), , drop = FALSE]
  n <- nrow(x)
  k <- ncol(x)
  if (n < 2L) stop("not enough complete observations", call. = FALSE)
  v <- apply(x, 2, stats::var)
  total <- rowSums(x)
  raw <- k / (k - 1) * (1 - sum(v) / stats::var(total))
  r <- stats::cor(x)
  average_r <- mean(r[upper.tri(r)])
  standardized <- k * average_r / (1 + (k - 1) * average_r)
  chosen <- if (standardize) standardized else raw
  dropped <- vapply(seq_len(k), function(i) {
    keep <- x[, -i, drop = FALSE]
    q <- ncol(keep)
    q / (q - 1) * (1 - sum(apply(keep, 2, stats::var)) /
                     stats::var(rowSums(keep)))
  }, numeric(1))
  rest <- vapply(seq_len(k), function(i) {
    stats::cor(x[, i], rowSums(x[, -i, drop = FALSE]))
  }, numeric(1))
  table <- data.frame(item = colnames(x), item_rest = rest,
                      alpha_if_dropped = dropped)
  stats <- data.frame(obs = n, items = k, alpha = chosen,
                      raw_alpha = raw, standardized_alpha = standardized,
                      average_interitem_r = average_r)
  new_report("mstats_alpha", list(stats = stats, table = table, item = item),
             list())
}

print.mstats_alpha <- function(x, ...) {
  s <- x$stats
  width <- getOption("width")
  cat(fit_text("Scale reliability coefficient: Cronbach's alpha", width), sep = "\n")
  cat(fit_text(paste("Number of items =", s$items,
                     "  Number of observations =", s$obs), width), sep = "\n")
  cat(fit_text(paste("Alpha =", format_fixed(s$alpha, 4),
                     "  Average interitem correlation =",
                     format_fixed(s$average_interitem_r, 4)), width), sep = "\n")
  if (x$item) {
    cat("\n")
    cat(table_lines(list(c("Item", x$table$item),
                         c("Item-rest", format_fixed(x$table$item_rest, 4)),
                         c("Alpha if dropped", format_fixed(x$table$alpha_if_dropped, 4))),
                    width, left = 1L), sep = "\n")
  }
  invisible(x)
}

# icc: intraclass correlation from a balanced subject-by-rater table.
icc <- function(data, ..., model = c("oneway", "twoway"),
                type = c("agreement", "consistency"),
                unit = c("single", "average")) {
  check_data(data)
  model <- match.arg(model)
  type <- match.arg(type)
  unit <- match.arg(unit)
  selected <- select_columns(data, ...)
  x <- measurement_matrix(data, selected, "icc")
  x <- x[stats::complete.cases(x), , drop = FALSE]
  n <- nrow(x)
  k <- ncol(x)
  if (n < 2L) stop("not enough complete observations", call. = FALSE)
  grand <- mean(x)
  ms_subject <- k * sum((rowMeans(x) - grand)^2) / (n - 1)
  ms_rater <- n * sum((colMeans(x) - grand)^2) / (k - 1)
  ms_error <- sum((x - rowMeans(x) - rep(colMeans(x), each = n) + grand)^2) /
    ((n - 1) * (k - 1))
  if (model == "oneway") {
    ms_within <- sum((x - rowMeans(x))^2) / (n * (k - 1))
    value <- if (unit == "single") {
      (ms_subject - ms_within) / (ms_subject + (k - 1) * ms_within)
    } else (ms_subject - ms_within) / ms_subject
    label <- paste0("ICC(1,", if (unit == "single") "1" else "k", ")")
    denominator <- ms_within
  } else {
    if (type == "agreement") {
      value <- if (unit == "single") {
        (ms_subject - ms_error) / (ms_subject + (k - 1) * ms_error +
                                     k * (ms_rater - ms_error) / n)
      } else (ms_subject - ms_error) / (ms_subject + (ms_rater - ms_error) / n)
      label <- paste0("ICC(2,", if (unit == "single") "1" else "k", ")")
    } else {
      value <- if (unit == "single") {
        (ms_subject - ms_error) / (ms_subject + (k - 1) * ms_error)
      } else (ms_subject - ms_error) / ms_subject
      label <- paste0("ICC(3,", if (unit == "single") "1" else "k", ")")
    }
    denominator <- ms_error
  }
  f <- ms_subject / denominator
  stats <- data.frame(obs = n, raters = k, icc = value, f = f,
                      df1 = n - 1, df2 = (n - 1) * (k - 1),
                      p = stats::pf(f, n - 1, (n - 1) * (k - 1), lower.tail = FALSE))
  new_report("mstats_icc", list(stats = stats, label = label,
                                 model = model, type = type, unit = unit), list())
}

print.mstats_icc <- function(x, ...) {
  s <- x$stats
  width <- getOption("width")
  cat(fit_text(paste("Intraclass correlation", x$label), width), sep = "\n")
  cat(fit_text(paste("Subjects =", s$obs, "  Raters =", s$raters), width), sep = "\n")
  cat(fit_text(paste("ICC =", format_fixed(s$icc, 4), "  F(", s$df1, ",",
                     s$df2, ") =", format_fixed(s$f, 2), "  Prob > F =",
                     format_fixed(s$p, 4)), width), sep = "\n")
  invisible(x)
}

# esize: standardized mean difference for two independent groups.
esize <- function(data, outcome, by, hedges = TRUE) {
  check_data(data)
  check_flags(list(hedges = hedges))
  y <- numeric_column(data, rlang::enquo(outcome), "outcome")
  at <- epi_column(data, rlang::enquo(by), "by")
  rows <- which(!is.na(y$values) & !is.na(data[[at]]))
  groups <- two_groups(data, at, rows)
  values <- lapply(list(groups$first, groups$second), function(i) y$values[i])
  n <- lengths(values)
  means <- vapply(values, mean, numeric(1))
  sds <- vapply(values, stats::sd, numeric(1))
  df <- sum(n) - 2
  pooled <- sqrt(sum((n - 1) * sds^2) / df)
  d <- (means[1] - means[2]) / pooled
  correction <- 1 - 3 / (4 * df - 1)
  estimate <- if (hedges) correction * d else d
  se <- sqrt(sum(n) / prod(n) + estimate^2 / (2 * df))
  half <- stats::qnorm(0.975) * se
  table <- data.frame(group = groups$names, obs = n, mean = means, sd = sds)
  stats <- data.frame(effect = if (hedges) "Hedges g" else "Cohen d",
                      estimate = estimate, se = se, lower = estimate - half,
                      upper = estimate + half, df = df)
  new_report("mstats_esize", list(table = table, stats = stats,
                                   outcome = y$name, by = names(data)[at]), list())
}

print.mstats_esize <- function(x, ...) {
  width <- getOption("width")
  cat(fit_text(paste("Standardized mean difference for", x$outcome, "by", x$by),
               width), sep = "\n")
  cat(table_lines(list(c("Group", x$table$group), c("Obs", x$table$obs),
                       c("Mean", format_values(x$table$mean)),
                       c("Std. dev.", format_values(x$table$sd))),
                  width, left = 1L), sep = "\n")
  s <- x$stats
  cat("\n", sep = "")
  cat(fit_text(paste0(s$effect, "=", format_fixed(s$estimate, 4),
                      "  95% CI [", format_fixed(s$lower, 4), ", ",
                      format_fixed(s$upper, 4), "]"), width), sep = "\n")
  invisible(x)
}
