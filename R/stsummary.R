# Describing and summarising declared survival-time data.

st_subjects <- function(st, rows) {
  if (is.null(st$id)) as.character(rows) else as.character(st$id[rows])
}

st_subject_table <- function(st, rows) {
  rows <- rows[st$use[rows]]
  id <- st_subjects(st, rows)
  split_rows <- split(rows, id, drop = TRUE)
  one <- function(i) {
    i <- i[order(st$t0[i], st$t[i], method = "radix")]
    gap <- pmax(0, st$t0[i][-1] - st$t[i][-length(i)])
    data.frame(records = length(i), entry = min(st$t0[i]), exit = max(st$t[i]),
               gap = sum(gap), risk = sum(st$t[i] - st$t0[i]),
               failures = sum(st$d[i]), stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, lapply(split_rows, one))
  rownames(out) <- names(split_rows)
  out
}

stdescribe <- function(data) {
  st <- st_data(data)
  x <- st_subject_table(st, seq_len(nrow(data)))
  stat <- function(v) c(mean = mean(v), min = min(v), median = stats::median(v),
                        max = max(v))
  tab <- rbind(
    `Number of subjects` = c(total = nrow(x), rep(NA_real_, 4)),
    `Number of records` = c(total = sum(x$records), stat(x$records)),
    `Entry time (first)` = c(total = NA_real_, stat(x$entry)),
    `Exit time (final)` = c(total = NA_real_, stat(x$exit)),
    `Subjects with gap` = c(total = sum(x$gap > 0), rep(NA_real_, 4)),
    `Time on gap` = c(total = sum(x$gap), rep(NA_real_, 4)),
    `Time at risk` = c(total = sum(x$risk), stat(x$risk)),
    `Failures` = c(total = sum(x$failures), stat(x$failures)))
  tab <- data.frame(category = rownames(tab), tab, row.names = NULL,
                    check.names = FALSE)
  new_report("mstats_stdescribe", list(table = tab), list())
}

print.mstats_stdescribe <- function(x, ...) {
  t <- x$table
  columns <- lapply(names(t), function(n) c(if (n == "category") "Category" else n,
                                             if (n == "category") t[[n]] else format_values(t[[n]])))
  cat(table_lines(columns, getOption("width"), headings = 1L), sep = "\n")
  invisible(x)
}

stsum <- function(data, by = NULL) {
  st <- st_data(data)
  by_at <- some_columns(data, rlang::enquo(by))
  rows <- which(st$use)
  groups <- st_groups(data, by_at, rows)
  if (length(by_at)) groups <- c(groups, list(list(name = "Total", rows = rows)))
  one <- function(g) {
    i <- g$rows
    subjects <- length(unique(st_subjects(st, i)))
    km <- km_estimates(event_table(st$t0[i], st$t[i], st$d[i], st$id[i]), FALSE, FALSE, 95)
    quartile <- function(p) {
      hit <- which(km$estimate <= 1 - p / 100)
      if (length(hit)) km$time[hit[1]] else NA_real_
    }
    data.frame(group = sub("^.*=", "", g$name), risk = sum(st$t[i] - st$t0[i]),
               incidence_rate = sum(st$d[i]) / sum(st$t[i] - st$t0[i]),
               subjects = subjects, p25 = quartile(25), p50 = quartile(50),
               p75 = quartile(75), stringsAsFactors = FALSE)
  }
  table <- do.call(rbind, lapply(groups, one)); rownames(table) <- NULL
  new_report("mstats_stsum", list(table = table,
             by = if (length(by_at)) names(data)[by_at] else ""), list())
}

print.mstats_stsum <- function(x, ...) {
  t <- x$table
  columns <- list(c(if (nzchar(x$by)) x$by else "", ifelse(nzchar(t$group), t$group, "Total")),
                  c("Time at risk", format_fixed(t$risk, 4)),
                  c("Incidence rate", format_fixed(t$incidence_rate, 7)),
                  c("Subjects", format_values(t$subjects)),
                  c("25%", format_values(t$p25)), c("50%", format_values(t$p50)),
                  c("75%", format_values(t$p75)))
  cat(table_lines(columns, getOption("width"), rules = if (nrow(t) > 1L) nrow(t) - 1L), sep = "\n")
  invisible(x)
}

# Summarize within-subject constancy and missing-value patterns.
stvary <- function(data, ...) {
  st <- st_data(data)
  dots <- rlang::enquos(...)
  excluded <- c("_st", "_d", "_t", "_t0", "_origin", "_id")
  positions <- if (length(dots)) {
    unname(tidyselect::eval_select(rlang::quo(c(!!!dots)), data))
  } else {
    which(!names(data) %in% excluded)
  }
  if (any(names(data)[positions] %in% excluded)) {
    stop("survival setup columns cannot be summarized", call. = FALSE)
  }
  rows <- which(st$use)
  if (is.null(st$id)) {
    groups <- as.list(rows)
  } else {
    groups <- split(rows, as.character(st$id[rows]), drop = TRUE)
  }
  summarize <- function(position) {
    values <- data[[position]]
    pieces <- lapply(groups, function(i) values[i])
    varying <- vapply(pieces, function(x) {
      length(unique(x[!is.na(x)])) > 1L
    }, logical(1))
    missing <- vapply(pieces, function(x) {
      anyNA(x)
    }, logical(1))
    all_missing <- vapply(pieces, function(x) all(is.na(x)), logical(1))
    data.frame(
      variable = names(data)[position],
      constant = sum(!varying), varying = sum(varying),
      never_missing = sum(!missing), always_missing = sum(all_missing),
      sometimes_missing = sum(missing & !all_missing),
      stringsAsFactors = FALSE
    )
  }
  table <- if (length(positions)) {
    do.call(rbind, lapply(positions, summarize))
  } else {
    data.frame(variable = character(), constant = integer(),
               varying = integer(), never_missing = integer(),
               always_missing = integer(), sometimes_missing = integer())
  }
  rownames(table) <- NULL
  new_report("mstats_stvary", list(table = table), list())
}

print.mstats_stvary <- function(x, ...) {
  t <- x$table
  columns <- list(
    c("Variable", t$variable), c("Constant", format_values(t$constant)),
    c("Varying", format_values(t$varying)),
    c("Never missing", format_values(t$never_missing)),
    c("Always missing", format_values(t$always_missing)),
    c("Sometimes missing", format_values(t$sometimes_missing))
  )
  cat("Subjects for whom the variable is\n",
      table_lines(columns, getOption("width"), headings = 1L), sep = "\n")
  invisible(x)
}

stptime <- function(data, by = NULL, at = NULL, trim = FALSE, per = 1,
                    level = 95) {
  st <- st_data(data); check_flags(list(trim = trim)); check_numbers(per)
  if (per <= 0) stop("'per' must be positive", call. = FALSE)
  if (!is.null(at) && (!is.numeric(at) || !length(at) || anyNA(at))) stop("'at' must be numeric", call. = FALSE)
  cuts <- sort(unique(if (is.null(at)) numeric() else at))
  by_at <- some_columns(data, rlang::enquo(by)); rows <- which(st$use)
  groups <- st_groups(data, by_at, rows)
  z <- z_value(level)
  one <- function(g) {
    i <- g$rows; bounds <- c(0, cuts, Inf)
    if (!length(cuts)) bounds <- c(0, Inf)
    pieces <- lapply(seq_len(length(bounds) - 1L), function(j) {
      lo <- bounds[j]; hi <- bounds[j + 1L]
      start <- pmax(st$t0[i], lo); end <- pmin(st$t[i], hi)
      time <- sum(pmax(0, end - start))
      failures <- sum(st$d[i] == 1 & st$t[i] > lo & st$t[i] <= hi)
      data.frame(interval = if (is.infinite(hi)) paste0("> ", lo) else paste0("(", lo, " - ", hi, "]"),
                 person_time = time, failures = failures)
    })
    out <- do.call(rbind, pieces)
    if (trim && length(cuts)) out <- out[seq_len(length(cuts)), , drop = FALSE]
    out$rate <- per * out$failures / out$person_time
    factor <- ifelse(out$failures > 0, exp(z / sqrt(out$failures)), NA_real_)
    out$lower <- out$rate / factor; out$upper <- out$rate * factor
    out$group <- sub("^.*=", "", g$name); out
  }
  table <- do.call(rbind, lapply(groups, one)); rownames(table) <- NULL
  new_report("mstats_stptime", list(table = table, per = per, level = level,
             by = if (length(by_at)) names(data)[by_at] else ""), list())
}

print.mstats_stptime <- function(x, ...) {
  t <- x$table
  columns <- list(c(if (nzchar(x$by)) x$by else "Cohort", ifelse(nzchar(t$group), t$group, t$interval)),
                  c("Person-time", format_fixed(t$person_time, 4)), c("Failures", format_values(t$failures)),
                  c("Rate", format_fixed(t$rate, 6)), c(paste0("[", x$level, "% CI"), format_fixed(t$lower, 6)), c("]", format_fixed(t$upper, 6)))
  cat("Estimated person-time and incidence rate\n", table_lines(columns, getOption("width")), sep = "\n")
  invisible(x)
}

stir <- function(data, exposure, level = 95) {
  st <- st_data(data)
  at <- epi_column(data, rlang::enquo(exposure), "exposure")
  value <- plain_column(data[[at]])
  rows <- which(st$use & !is.na(value))
  levels <- sort(unique(value[rows]))
  if (length(levels) != 2L) stop("'exposure' must have exactly two levels", call. = FALSE)
  pieces <- lapply(levels, function(value_at) {
    i <- rows[value[rows] == value_at]
    data.frame(level = as.character(value_at), failures = sum(st$d[i]),
               person_time = sum(st$t[i] - st$t0[i]), stringsAsFactors = FALSE)
  })
  table <- do.call(rbind, pieces)
  table$rate <- table$failures / table$person_time
  exposed <- table[2, ]; unexposed <- table[1, ]
  ratio <- exposed$rate / unexposed$rate
  se <- sqrt(1 / exposed$failures + 1 / unexposed$failures)
  z <- z_value(level)
  stats <- data.frame(rate_ratio = ratio, lower = exp(log(ratio) - z * se),
                      upper = exp(log(ratio) + z * se),
                      difference = exposed$rate - unexposed$rate,
                      stringsAsFactors = FALSE)
  new_report("mstats_stir", list(table = table, stats = stats,
             exposure = names(data)[at], level = level), list())
}

# Mantel--Haenszel summary incidence-rate ratio across categorical strata.
stmh <- function(data, exposure, strata, level = 95) {
  st <- st_data(data)
  z <- z_value(level)
  exposure_at <- epi_column(data, rlang::enquo(exposure), "exposure")
  strata_at <- some_columns(data, rlang::enquo(strata))
  if (length(strata_at) != 1L) stop("'strata' must name one variable", call. = FALSE)
  e <- plain_column(data[[exposure_at]])
  s <- plain_column(data[[strata_at]])
  rows <- which(st$use & !is.na(e) & !is.na(s))
  levels <- sort(unique(e[rows]))
  if (length(levels) != 2L) stop("'exposure' must have exactly two levels", call. = FALSE)
  groups <- split(rows, s[rows], drop = TRUE)
  one <- function(i) {
    exposed <- e[i] == levels[2]
    time1 <- sum((st$t[i] - st$t0[i])[exposed])
    time0 <- sum((st$t[i] - st$t0[i])[!exposed])
    data.frame(stratum = as.character(s[i[1]]), exposed_failures = sum(st$d[i][exposed]),
               unexposed_failures = sum(st$d[i][!exposed]), exposed_time = time1,
               unexposed_time = time0, stringsAsFactors = FALSE)
  }
  table <- do.call(rbind, lapply(groups, one)); rownames(table) <- NULL
  usable <- table$exposed_time > 0 & table$unexposed_time > 0
  if (!any(usable)) stop("no stratum contains both exposure groups", call. = FALSE)
  table <- table[usable, , drop = FALSE]
  total_time <- table$exposed_time + table$unexposed_time
  numerator <- sum(table$exposed_failures * table$unexposed_time / total_time)
  denominator <- sum(table$unexposed_failures * table$exposed_time / total_time)
  if (numerator == 0 || denominator == 0) stop("both exposure groups need failures", call. = FALSE)
  ratio <- numerator / denominator
  # The usual large-sample MH rate-ratio variance, treating stratum event
  # counts as independent Poisson variables.
  variance <- sum(table$exposed_failures * (table$unexposed_time / total_time)^2) /
    numerator^2 + sum(table$unexposed_failures * (table$exposed_time / total_time)^2) /
    denominator^2
  se <- sqrt(variance)
  stats <- data.frame(rate_ratio = ratio, se_log = se,
                      lower = exp(log(ratio) - z * se),
                      upper = exp(log(ratio) + z * se))
  new_report("mstats_stmh", list(table = table, stats = stats,
             exposure = names(data)[exposure_at], strata = names(data)[strata_at],
             level = level), list())
}

ltable <- function(data, interval = 1) {
  check_data(data)
  check_numbers(interval)
  if (length(interval) != 1L || interval <= 0) {
    stop("'interval' must be one positive number", call. = FALSE)
  }
  st <- st_data(data)
  rows <- which(st$use)
  if (!length(rows)) stop("no observations", call. = FALSE)
  end <- ceiling(max(st$t[rows]) / interval) * interval
  lower <- seq(0, end - interval, by = interval)
  pieces <- lapply(lower, function(start) {
    finish <- start + interval
    risk <- sum(st$t0[rows] < finish & st$t[rows] >= start)
    fail <- sum(st$d[rows] == 1 & st$t[rows] >= start & st$t[rows] < finish)
    withdraw <- sum(st$d[rows] == 0 & st$t[rows] >= start & st$t[rows] < finish)
    effective <- risk - withdraw / 2
    data.frame(start = start, end = finish, risk = risk, fail = fail,
               withdraw = withdraw, effective_risk = effective,
               conditional_survival = if (effective > 0) 1 - fail / effective else NA_real_)
  })
  table <- do.call(rbind, pieces)
  table$survival <- cumprod(replace(table$conditional_survival,
                                    is.na(table$conditional_survival), 1))
  new_report("mstats_ltable", list(table = table), list(list(title = "", table = table)))
}

print.mstats_ltable <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    table_lines(list(c("Interval", paste0(t$start, "-", t$end)),
                     c("At risk", format_values(t$risk)), c("Fail", format_values(t$fail)),
                     c("Withdraw", format_values(t$withdraw)),
                     c("Survival", format_fixed(t$survival, 4))), width, left = integer())
  })
}

print.mstats_stir <- function(x, ...) {
  t <- x$table; s <- x$stats
  columns <- list(c(x$exposure, t$level), c("Failures", format_values(t$failures)),
                  c("Time", format_fixed(t$person_time, 4)), c("Incidence rate", format_fixed(t$rate, 7)))
  line <- c(paste0("Rate ratio = ", format_fixed(s$rate_ratio, 4)),
            paste0("[", x$level, "% CI ", format_fixed(s$lower, 4), ", ",
                   format_fixed(s$upper, 4), "]"))
  cat("Incidence-rate comparison\n", table_lines(columns, getOption("width")),
      line, sep = "\n")
  invisible(x)
}

print.mstats_stmh <- function(x, ...) {
  t <- x$table; s <- x$stats[1, ]
  columns <- list(c(x$strata, t$stratum), c("Exposed fail.", format_values(t$exposed_failures)),
                  c("Unexposed fail.", format_values(t$unexposed_failures)),
                  c("Exposed time", format_fixed(t$exposed_time, 3)),
                  c("Unexposed time", format_fixed(t$unexposed_time, 3)))
  cat("Mantel--Haenszel incidence-rate ratio\n",
      table_lines(columns, getOption("width")),
      paste0("Rate ratio = ", format_fixed(s$rate_ratio, 4), "  [", x$level,
             "% CI ", format_fixed(s$lower, 4), ", ", format_fixed(s$upper, 4), "]"),
      sep = "\n")
  invisible(x)
}
