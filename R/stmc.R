# Mantel-Cox incidence-rate ratios, stratified finely by analysis time.

stmc <- function(data, exposure, ..., compare = NULL, by = NULL,
                 missing = FALSE, level = 95) {
  check_flags(list(missing = missing))
  if (missing) stop("'missing = TRUE' is not supported yet", call. = FALSE)
  z <- z_value(level)
  st <- st_data(data)
  exposure_at <- epi_column(data, rlang::enquo(exposure), "exposure")
  dots <- rlang::enquos(...)
  controls <- if (length(dots)) {
    unname(tidyselect::eval_select(rlang::quo(c(!!!dots)), data))
  } else integer()
  by_at <- some_columns(data, rlang::enquo(by))
  if (length(intersect(c(exposure_at, controls), by_at))) {
    stop("'by' variables cannot also be exposure or control variables",
         call. = FALSE)
  }
  value <- data[[exposure_at]]
  numeric_exposure <- is.numeric(value) && !is.factor(value)
  raw <- if (is.factor(value)) as.character(value) else as.character(value)
  levels <- sort(unique(raw[!is.na(raw)]))
  if (!is.null(compare)) {
    if (length(compare) != 2L || anyNA(compare) ||
        as.character(compare[1]) == as.character(compare[2])) {
      stop("'compare' must give two distinct exposure levels", call. = FALSE)
    }
    selected <- as.character(compare)
    trend <- FALSE
  } else if (length(levels) == 2L) {
    selected <- rev(levels)
    trend <- FALSE
  } else if (length(levels) > 2L && numeric_exposure) {
    trend <- TRUE
    selected <- NULL
  } else {
    stop("exposure must have two levels or be numeric for a trend test",
         call. = FALSE)
  }
  if (trend && any(!is.finite(value[!is.na(value)]))) {
    stop("numeric exposure values must be finite", call. = FALSE)
  }
  strata <- strata_of(data, controls)
  groups <- strata_of(data, by_at)
  rows <- which(st$use & !is.na(value))
  if (!trend) rows <- rows[raw[rows] %in% selected]
  if (!length(rows)) stop("no observations for the requested comparison",
                           call. = FALSE)
  by_codes <- if (is.null(groups)) rep(1L, nrow(data)) else groups$index
  by_text <- if (is.null(groups)) "Overall" else groups$text
  keep_groups <- sort(unique(by_codes[rows]))
  strata_codes <- if (is.null(strata)) rep(1L, nrow(data)) else strata$index
  rows <- rows[!is.na(by_codes[rows]) & !is.na(strata_codes[rows])]
  if (!length(rows)) stop("no complete exposure, control, and by values",
                           call. = FALSE)
  one_group <- function(group_code) {
    group_rows <- rows[by_codes[rows] == group_code]
    control_codes <- sort(unique(strata_codes[group_rows]))
    score <- variance <- 0
    for (control_code in control_codes) {
      stratum_rows <- group_rows[strata_codes[group_rows] == control_code]
      times <- sort(unique(st$t[stratum_rows][st$d[stratum_rows] == 1]))
      for (time in times) {
        risk <- stratum_rows[st$t0[stratum_rows] < time &
                             st$t[stratum_rows] >= time]
        event <- risk[st$t[risk] == time & st$d[risk] == 1]
        if (length(event) == 0L || length(risk) < 2L) next
        d <- length(event)
        if (trend) {
          x <- as.numeric(value[risk])
          center <- mean(x)
          score <- score + sum(as.numeric(value[event])) - d * center
          variance <- variance + d * (length(risk) - d) /
            (length(risk) * (length(risk) - 1)) * sum((x - center)^2)
        } else {
          exposed <- raw[risk] == selected[1]
          observed <- sum(raw[event] == selected[1])
          n1 <- sum(exposed)
          n <- length(risk)
          score <- score + observed - d * n1 / n
          variance <- variance + d * n1 * (n - n1) * (n - d) /
            (n^2 * (n - 1))
        }
      }
    }
    beta <- if (variance > 0) score / variance else NA_real_
    ratio <- exp(beta)
    se <- if (variance > 0) 1 / sqrt(variance) else NA_real_
    chi2 <- if (variance > 0) score^2 / variance else NA_real_
    data.frame(group = if (is.null(groups)) "Overall" else {
      by_text[match(group_code, groups$index)]
    }, score = score, variance = variance, log_rate_ratio = beta,
    rate_ratio = ratio, se_log = se,
    lower = exp(beta - z * se), upper = exp(beta + z * se),
    chi2 = chi2, df = 1L,
    p = stats::pchisq(chi2, 1, lower.tail = FALSE), stringsAsFactors = FALSE)
  }
  table <- do.call(rbind, lapply(keep_groups, one_group))
  rownames(table) <- NULL
  unequal <- if (nrow(table) > 1L && all(is.finite(table$log_rate_ratio))) {
    pooled <- sum(table$score) / sum(table$variance)
    statistic <- sum(table$variance * (table$log_rate_ratio - pooled)^2)
    data.frame(chi2 = statistic, df = nrow(table) - 1L,
               p = stats::pchisq(statistic, nrow(table) - 1L,
                                 lower.tail = FALSE))
  } else data.frame(chi2 = NA_real_, df = max(0L, nrow(table) - 1L),
                    p = NA_real_)
  new_report("mstats_stmc",
             list(table = table, unequal = unequal, exposure = names(data)[exposure_at],
                  controls = names(data)[controls], by = names(data)[by_at],
                  compare = selected, trend = trend, level = level), list())
}

print.mstats_stmc <- function(x, ...) {
  t <- x$table
  columns <- list(
    c(if (length(x$by)) paste(x$by, collapse = ", ") else "Group", t$group),
    c(if (x$trend) "Rate ratio per unit" else "Rate ratio",
      format_fixed(t$rate_ratio, 4)), c("chi2", format_fixed(t$chi2, 2)),
    c("P>chi2", format_fixed(t$p, 4)),
    c(paste0("[", x$level, "% CI"), format_fixed(t$lower, 4)),
    c("]", format_fixed(t$upper, 4))
  )
  cat("Mantel-Cox estimate of the rate ratio\n",
      if (x$trend) paste0("Trend for ", x$exposure) else {
        paste0("Comparing ", x$exposure, "==", x$compare[1], " vs ",
               x$compare[2])
      }, "\n", table_lines(columns, getOption("width")), sep = "\n")
  if (length(x$by) > 0L && nrow(t) > 1L) {
    cat("\nUnequal rate ratios: chi2(", x$unequal$df, ") = ",
        format_fixed(x$unequal$chi2, 2), ", p = ",
        format_fixed(x$unequal$p, 4), "\n", sep = "")
  }
  invisible(x)
}
