# stci: modelled on Stata's `stci`, percentiles and means of survival time
# from the Kaplan-Meier curve.

stci <- function(data, by = NULL, p = 50, rmean = FALSE, emean = FALSE,
                 level = 95) {
  check_flags(list(rmean = rmean, emean = emean))
  if (rmean && emean) stop("choose 'rmean' or 'emean'", call. = FALSE)
  if (!is.numeric(p) || length(p) != 1L || p <= 0 || p >= 100) {
    stop("'p' must be a percentage between 0 and 100", call. = FALSE)
  }
  z <- z_value(level)
  st <- st_data(data)
  by_at <- some_columns(data, rlang::enquo(by))
  rows <- which(st$use)
  groups <- st_groups(data, by_at, rows)
  if (length(by_at)) groups <- c(groups, list(list(name = "Total", rows = rows)))
  if (!length(by_at)) groups[[1]]$name <- "Total"
  table <- do.call(rbind, lapply(groups, function(g) {
    km <- km_estimates(event_table(st$t0[g$rows], st$t[g$rows], st$d[g$rows],
                                   st$id[g$rows]), FALSE, FALSE, level)
    subjects <- if (is.null(st$id)) length(g$rows) else
      length(unique(st$id[g$rows]))
    value <- if (rmean || emean) km_mean(km, z, emean) else km_percentile(km, p)
    row <- data.frame(group = sub("^.*=", "", g$name), subjects = subjects,
                      as.list(value), stringsAsFactors = FALSE)
    if (!is.null(row$underestimated)) {
      row$underestimated <- as.logical(row$underestimated)
    }
    row
  }))
  rownames(table) <- NULL
  new_report("mstats_stci",
             list(table = table, p = p, rmean = rmean, emean = emean,
                  by = if (length(by_at)) names(data)[by_at] else "",
                  level = level),
             list())
}

# Percentile with Collett's standard error and the confidence interval from
# the log-log limits of the survivor function (Brookmeyer and Crowley).
km_percentile <- function(km, p) {
  target <- 1 - p / 100
  tol <- 1e-9
  s <- km$estimate
  t <- km$time
  first <- function(ok) if (any(ok)) t[which(ok)[1]] else NA_real_
  estimate <- first(s <= target + tol)
  # the curve's lower limit crosses the target first, its upper limit later
  lower <- first(!is.na(km$lower) & km$lower <= target + tol)
  upper <- first(!is.na(km$upper) & km$upper <= target + tol)
  se <- NA_real_
  if (!is.na(estimate)) {
    above <- t[s >= target + 0.05 - tol]
    below <- t[s <= target - 0.05 + tol]
    if (length(above) && length(below)) {
      u <- max(above)
      l <- min(below)
      slope <- (s[t == u] - s[t == l]) / (l - u)
      se <- km$se[t == estimate] / slope
    }
  }
  c(estimate = estimate, se = se, lower = lower, upper = upper)
}

# Area under the curve up to the largest time (restricted mean), or with the
# curve extended exponentially to zero (emean).
km_mean <- function(km, z, extend) {
  t <- c(0, km$time)
  s <- c(1, km$estimate)
  widths <- diff(t)
  heights <- utils::head(s, -1)
  area <- sum(widths * heights)
  last <- utils::tail(s, 1)
  censored_last <- last > 0
  if (extend) {
    if (censored_last) {
      tmax <- max(km$time)
      area <- area + last * tmax / -log(last)
    }
    return(c(estimate = area, se = NA_real_, lower = NA_real_,
             upper = NA_real_, underestimated = FALSE))
  }
  # variance: for each failure time, the area beyond it, squared, times
  # Greenwood's term
  pieces <- widths * heights
  beyond <- rev(cumsum(rev(pieces)))
  fail <- km$fail > 0
  a <- beyond[-1][fail]
  y <- km$risk[fail]
  d <- km$fail[fail]
  term <- ifelse(y > d, a^2 * d / (y * (y - d)), 0)
  se <- sqrt(sum(term))
  c(estimate = area, se = se, lower = area - z * se, upper = area + z * se,
    underestimated = censored_last)
}

print.mstats_stci <- function(x, ...) {
  t <- x$table
  width <- getOption("width")
  stub <- c(if (nzchar(x$by)) x$by else "", t$group)
  if (x$emean) {
    columns <- list(stub, c("Number of subjects", t$subjects),
                    c("Extended mean", format_fixed(t$estimate, 4)))
  } else {
    estimate <- if (x$rmean) {
      paste0(format_fixed(t$estimate, 4), ifelse(t$underestimated, "(*)", ""))
    } else format_values(t$estimate)
    columns <- list(stub, c("Number of subjects", t$subjects),
                    c(if (x$rmean) "Restricted mean" else paste0(x$p, "%"),
                      estimate),
                    c("Std. err.", ifelse(is.na(t$se), ".", format_fixed(t$se, 6))),
                    c(paste0("[", x$level, "% conf."), format_values(
                      if (x$rmean) round(t$lower, 3) else t$lower)),
                    c("interval]", format_values(
                      if (x$rmean) round(t$upper, 3) else t$upper)))
  }
  cat(table_lines(columns, width, rules = if (nrow(t) > 1L) nrow(t) - 1L),
      sep = "\n")
  if (x$rmean && any(t$underestimated)) {
    cat("(*) largest observed analysis time is censored, mean is underestimated\n")
  }
  invisible(x)
}
