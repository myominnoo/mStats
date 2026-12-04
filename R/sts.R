# sts_list, sts_test, sts_graph and strate, modelled on Stata.

# counts at every time where someone leaves or enters late
event_table <- function(t0, t, d, id = NULL) {
  leaves <- rep(TRUE, length(t))
  enters <- t0 > 0
  if (!is.null(id) && length(t) > 1L) {
    # a subject whose next record starts where this one ends neither leaves
    # nor enters at that time
    key <- paste(id, t0)
    following <- match(paste(id, t), key)
    joined <- which(!is.na(following) & d == 0)
    leaves[joined] <- FALSE
    enters[following[joined]] <- FALSE
  }
  times <- sort(unique(c(t[leaves], t0[enters])))
  at <- function(values) tabulate(match(values, times), length(times))
  exits <- at(t[leaves])
  failed <- at(t[d == 1])
  entered <- at(t0[enters])
  # at risk: entered before the time and not yet gone
  risk <- findInterval(times, sort(t0), left.open = TRUE) -
    findInterval(times, sort(t), left.open = TRUE)
  data.frame(time = times, risk = risk, fail = failed,
             lost = exits - failed - entered)
}

km_estimates <- function(table, cumhaz, failure, level) {
  z <- z_value(level)
  share <- ifelse(table$fail > 0, table$fail / table$risk, 0)
  if (cumhaz) {
    estimate <- cumsum(share)
    se <- sqrt(cumsum(ifelse(table$fail > 0, table$fail / table$risk^2, 0)))
    factor <- exp(z * se / estimate)
    lower <- estimate / factor
    upper <- estimate * factor
    none <- estimate == 0
    se[none] <- lower[none] <- upper[none] <- NA
  } else {
    estimate <- cumprod(1 - share)
    sum_term <- cumsum(ifelse(table$fail > 0, table$fail /
                                (table$risk * (table$risk - table$fail)), 0))
    se <- estimate * sqrt(sum_term)
    # limits on the log(-log S) scale, from Greenwood's variance
    sigma <- sqrt(sum_term) / abs(log(estimate))
    lower <- estimate^exp(z * sigma)
    upper <- estimate^exp(-z * sigma)
    none <- estimate <= 0 | estimate >= 1
    se[none] <- lower[none] <- upper[none] <- NA
    if (failure) {
      estimate <- 1 - estimate
      swapped <- 1 - upper
      upper <- 1 - lower
      lower <- swapped
    }
  }
  cbind(table, estimate = estimate, se = se, lower = lower, upper = upper)
}

# rows of each group defined by `positions`, among the rows in use
st_groups <- function(data, positions, rows) {
  if (!length(positions)) return(list(list(name = "", rows = rows)))
  s <- strata_of(data, positions)
  pieces <- lapply(seq_along(s$text), function(i) {
    list(name = paste0(s$name, "=", s$text[i]),
         rows = rows[s$index[rows] %in% i])
  })
  Filter(function(p) length(p$rows) > 0L, pieces)
}

sts_curves <- function(data, by_at, cumhaz, failure, level) {
  st <- st_data(data)
  result <- by_group(data, function(rows) {
    rows <- rows[st$use[rows]]
    pieces <- lapply(st_groups(data, by_at, rows), function(g) {
      table <- km_estimates(
        event_table(st$t0[g$rows], st$t[g$rows], st$d[g$rows],
                    st$id[g$rows]), cumhaz, failure, level)
      cbind(group = rep(g$name, nrow(table)), table)
    })
    empty <- cbind(group = character(), km_estimates(
      event_table(numeric(), numeric(), numeric()), cumhaz, failure, level))
    list(table = do.call(rbind, c(list(empty), pieces)))
  })
  result
}

sts_list <- function(data, by = NULL, cumhaz = FALSE, failure = FALSE,
                     at = NULL, level = 95, max_rows = 100) {
  check_data(data)
  check_flags(list(cumhaz = cumhaz, failure = failure))
  check_count(max_rows, "max_rows")
  if (cumhaz && failure) {
    stop("choose 'cumhaz' or 'failure'", call. = FALSE)
  }
  by_at <- some_columns(data, rlang::enquo(by))
  result <- sts_curves(data, by_at, cumhaz, failure, level)
  if (!is.null(at)) {
    if (!is.numeric(at) || anyNA(at)) stop("'at' must be times",
                                           call. = FALSE)
    # the estimate in force at each requested time
    result$reports <- lapply(result$reports, function(report) {
      table <- report$table
      pieces <- lapply(split(table, factor(table$group,
                                           unique(table$group))),
                       function(g) {
        do.call(rbind, lapply(at, function(time) {
          i <- findInterval(time, g$time)
          row <- if (i) g[i, ] else {
            replace(g[1, ], c("estimate", "se", "lower", "upper"),
                    list(if (cumhaz || failure) 0 else 1, NA, NA, NA))
          }
          before <- g$time < time
          row$fail <- sum(g$fail[g$time <= time])
          row$lost <- sum(g$lost[g$time <= time])
          ahead <- which(!before)
          row$risk <- if (length(ahead)) g$risk[ahead[1]] else 0
          row$time <- time
          row
        }))
      })
      report$table <- do.call(rbind, pieces)
      rownames(report$table) <- NULL
      report
    })
    result$table <- do.call(rbind, lapply(result$reports, `[[`, "table"))
  }
  new_report("mstats_sts_list",
             list(table = result$table, level = level, cumhaz = cumhaz,
                  failure = failure, max_rows = max_rows), result$reports)
}

# Generate a survivor-related function at each declared record's analysis time.
sts_adjusted_generate <- function(data, st, fit, type, name, at) {
  if (!inherits(fit, "mstats_fit") || fit$command != "stcox") {
    stop("'fit' must be an stcox() result", call. = FALSE)
  }
  if (!type %in% c("survival", "failure", "hazard")) {
    stop("Cox-adjusted generation supports only survival, failure, or hazard",
         call. = FALSE)
  }
  if (length(fit$model$data[["_t"]]) != nrow(data) ||
      !isTRUE(all.equal(as.numeric(st$t),
                        as.numeric(fit$model$data[["_t"]]),
                        check.attributes = FALSE))) {
    stop("'fit' must use the same stset analysis times as 'data'",
         call. = FALSE)
  }
  if (!is.null(at)) {
    valid_at <- if (is.data.frame(at)) {
      nrow(at) == 1L
    } else if (is.list(at) && !is.null(names(at)) && all(nzchar(names(at)))) {
      length(at) > 0L && all(lengths(at) == 1L)
    } else FALSE
    if (!valid_at) stop("'at' must define one named covariate profile",
                        call. = FALSE)
  }
  variables <- all.vars(stats::delete.response(fit$model$terms))
  source <- fit$model$data[variables]
  if (is.null(at)) {
    at <- source[1L, , drop = FALSE]
    for (variable in variables) {
      value <- source[[variable]]
      if (is.numeric(value) && !is.factor(value)) {
        at[[variable]] <- 0
      } else {
        levels <- if (is.factor(value)) levels(value) else unique(value)
        reference <- if ("0" %in% levels) "0" else levels[1L]
        at[[variable]] <- if (is.factor(value)) {
          factor(reference, levels = levels)
        } else reference
      }
    }
  }
  profiles <- stcurve_profiles(fit, at)
  if (fit$ties == "exactp") {
    stop("Cox-adjusted generated functions are not supported after exact ",
         "partial-likelihood fits", call. = FALSE)
  }
  stratified <- !is.null(fit$model$extra$strata)
  stratum_at <- rep(1L, nrow(data))
  if (stratified) {
    stratum_at[] <- NA_integer_
    strata <- fit$model$extra$strata
    codes <- as.integer(factor(strata, levels = levels(factor(strata))))
    stratum_at[fit$model$rows] <- codes
  }
  result <- rep(NA_real_, nrow(data))
  rows <- fit$model$rows
  for (j in seq_len(nrow(profiles))) {
    profile <- profiles[j, , drop = FALSE]
    code <- if (".stratum" %in% names(profile)) profile$.stratum else 1L
    i <- rows[stratum_at[rows] == code]
    baseline <- stcox_baseline(fit, if (stratified) code else NULL)
    at_time <- findInterval(st$t[i], baseline$time)
    base_hazard <- ifelse(at_time == 0, 0,
                          baseline$hazard[pmax(at_time, 1L)])
    lp <- sum(drop(design_matrix(fit, profile)) * fit$coefficients)
    multiplier <- exp(lp)
    if (type == "survival") {
      result[i] <- exp(-base_hazard * multiplier)
    } else if (type == "failure") {
      result[i] <- 1 - exp(-base_hazard * multiplier)
    } else {
      event <- match(st$t[i], baseline$time)
      increment <- diff(c(0, baseline$hazard))
      value <- numeric(length(i))
      value[!is.na(event)] <- increment[event[!is.na(event)]] * multiplier
      result[i] <- value
    }
  }
  data[[name]] <- result
  data
}

sts_generate <- function(data, type = c(
    "survival", "se_survival", "hazard", "se_loglog_survival",
    "lower_survival", "upper_survival", "failure", "se_failure",
    "lower_failure", "upper_failure", "cumhaz", "se_cumhaz",
    "lower_cumhaz", "upper_cumhaz", "risk", "failures", "s", "se(s)",
    "h", "se(lls)", "lb(s)", "ub(s)", "f", "se(f)", "lb(f)",
    "ub(f)", "na", "se(na)", "lb(na)", "ub(na)", "n", "d"),
                        name = NULL, by = NULL, level = 95, fit = NULL,
                        at = NULL) {
  check_data(data)
  type <- match.arg(type)
  aliases <- c(s = "survival", `se(s)` = "se_survival", h = "hazard",
               `se(lls)` = "se_loglog_survival", `lb(s)` = "lower_survival",
               `ub(s)` = "upper_survival", f = "failure",
               `se(f)` = "se_failure", `lb(f)` = "lower_failure",
               `ub(f)` = "upper_failure", na = "cumhaz",
               `se(na)` = "se_cumhaz", `lb(na)` = "lower_cumhaz",
               `ub(na)` = "upper_cumhaz", n = "risk", d = "failures")
  if (type %in% names(aliases)) type <- unname(aliases[[type]])
  z <- z_value(level)
  st <- st_data(data)
  defaults <- c(survival = "_sts", se_survival = "_se_sts",
                hazard = "_hazard", se_loglog_survival = "_se_lls",
                lower_survival = "_lb_sts", upper_survival = "_ub_sts",
                failure = "_failure", se_failure = "_se_failure",
                lower_failure = "_lb_failure", upper_failure = "_ub_failure",
                cumhaz = "_cumhaz", se_cumhaz = "_se_cumhaz",
                lower_cumhaz = "_lb_cumhaz", upper_cumhaz = "_ub_cumhaz",
                risk = "_at_risk", failures = "_failures")
  if (is.null(name)) name <- unname(defaults[[type]])
  if (!is.character(name) || length(name) != 1L || !nzchar(name)) {
    stop("'name' must be one non-empty column name", call. = FALSE)
  }
  if (name %in% names(data)) {
    stop("'name' must be a new column name", call. = FALSE)
  }
  if (!is.null(fit)) {
    if (!rlang::quo_is_null(rlang::enquo(by))) {
      stop("'by' cannot be combined with Cox-adjusted generation; use a ",
           "stratified stcox() fit", call. = FALSE)
    }
    return(sts_adjusted_generate(data, st, fit, type, name, at))
  }
  if (!is.null(at)) {
    stop("'at' requires a Cox fit supplied with 'fit'", call. = FALSE)
  }
  result <- rep(NA_real_, nrow(data))
  rows <- which(st$use)
  by_at <- some_columns(data, rlang::enquo(by))
  groups <- st_groups(data, by_at, rows)
  for (group in groups) {
    i <- group$rows
    is_cumhaz <- type %in% c("cumhaz", "se_cumhaz", "lower_cumhaz",
                             "upper_cumhaz")
    is_failure <- type %in% c("failure", "se_failure", "lower_failure",
                              "upper_failure")
    table <- km_estimates(
      event_table(st$t0[i], st$t[i], st$d[i], st$id[i]), is_cumhaz,
      is_failure, level)
    at <- findInterval(st$t[i], table$time)
    estimate <- table$estimate[pmax(at, 1L)]
    estimate[at == 0] <- if (is_cumhaz || is_failure) 0 else 1
    value <- switch(type,
      survival = estimate,
      se_survival = table$se[pmax(at, 1L)],
      hazard = table$fail[pmax(at, 1L)] / table$risk[pmax(at, 1L)],
      se_loglog_survival = {
        variance <- cumsum(ifelse(table$fail > 0, table$fail /
          (table$risk * (table$risk - table$fail)), 0))
        sqrt(variance[pmax(at, 1L)]) / abs(log(table$estimate[pmax(at, 1L)]))
      },
      lower_survival = table$lower[pmax(at, 1L)],
      upper_survival = table$upper[pmax(at, 1L)],
      failure = estimate,
      se_failure = table$se[pmax(at, 1L)],
      lower_failure = table$lower[pmax(at, 1L)],
      upper_failure = table$upper[pmax(at, 1L)],
      cumhaz = estimate,
      se_cumhaz = table$se[pmax(at, 1L)],
      lower_cumhaz = table$lower[pmax(at, 1L)],
      upper_cumhaz = table$upper[pmax(at, 1L)],
      risk = table$risk[pmax(at, 1L)],
      failures = table$fail[pmax(at, 1L)])
    if (type == "se_loglog_survival") value[at == 0] <- NA_real_
    result[i] <- value
  }
  data[[name]] <- result
  data
}

print.mstats_sts_list <- function(x, ...) {
  title <- if (x$cumhaz) {
    "Nelson-Aalen cumulative hazard function"
  } else if (x$failure) {
    "Kaplan-Meier failure function"
  } else "Kaplan-Meier survivor function"
  print_report(x, function(report, width) {
    t <- report$table
    shown <- min(nrow(t), x$max_rows)
    t <- t[seq_len(shown), ]
    number <- function(v) format_fixed(v, 4)
    columns <- list(
      c("Time", format_values(t$time)), c("At risk", format_values(t$risk)),
      c("Fail", format_values(t$fail)), c("Net lost", format_values(t$lost)),
      c(if (x$cumhaz) "Cum. haz." else "Function", number(t$estimate)),
      c("Std. err.", number(t$se)),
      c(paste0("[", x$level, "% CI"), number(t$lower)),
      c("]", number(t$upper)))
    if (any(nzchar(t$group))) columns <- c(list(c("Group", t$group)), columns)
    c(title, table_lines(columns, width, left = integer()),
      if (nrow(report$table) > shown) {
        paste("(", nrow(report$table) - shown, "more rows not shown )")
      })
  })
}

sts_graph <- function(data, by = NULL, cumhaz = FALSE, failure = FALSE,
                      ci = FALSE, level = 95, ...) {
  check_data(data)
  check_flags(list(cumhaz = cumhaz, failure = failure, ci = ci))
  if (inherits(data, "grouped_df")) {
    stop("use 'by' instead of grouped data", call. = FALSE)
  }
  table <- sts_curves(data, some_columns(data, rlang::enquo(by)), cumhaz,
                      failure, level)$table
  if (!nrow(table)) stop("no observations", call. = FALSE)
  groups <- unique(table$group)
  start <- if (cumhaz || failure) 0 else 1
  top <- if (cumhaz) max(c(table$estimate, if (ci) table$upper),
                         na.rm = TRUE) else 1
  settings <- utils::modifyList(
    list(x = range(0, table$time), y = c(0, top), type = "n",
         xlab = "Analysis time",
         ylab = if (cumhaz) "Cumulative hazard" else if (failure) {
           "Failure probability"
         } else "Survival probability",
         main = if (cumhaz) "Nelson-Aalen estimate" else {
           "Kaplan-Meier estimate"
         }), list(...))
  do.call(graphics::plot.default, settings)
  for (i in seq_along(groups)) {
    g <- table[table$group == groups[i], ]
    graphics::lines(c(0, g$time), c(start, g$estimate), type = "s", col = i,
                    lwd = 2)
    if (ci) {
      for (limit in c("lower", "upper")) {
        graphics::lines(g$time, g[[limit]], type = "s", col = i, lty = 2)
      }
    }
  }
  if (length(groups) > 1L) {
    graphics::legend(if (cumhaz || failure) "topleft" else "topright",
                     legend = groups, col = seq_along(groups), lwd = 2,
                     bty = "n")
  }
  invisible(table)
}

# tests of equal survivor functions --------------------------------------------

# score, observed and expected events, and variance for one stratum
score_test_pieces <- function(t0, t, d, group, k, test) {
  times <- sort(unique(t[d == 1]))
  observed <- expected <- u <- numeric(k)
  v <- matrix(0, k, k)
  if (!length(times)) {
    return(list(observed = observed, expected = expected, u = u, v = v))
  }
  by_group <- function(f) {
    matrix(vapply(seq_len(k), function(g) f(group == g), numeric(length(times))),
           length(times))
  }
  n <- by_group(function(own) {
    findInterval(times, sort(t0[own]), left.open = TRUE) -
      findInterval(times, sort(t[own]), left.open = TRUE)
  })
  events <- by_group(function(own) {
    as.numeric(tabulate(match(t[own & d == 1], times), length(times)))
  })
  total <- rowSums(n)
  dead <- rowSums(events)
  weight <- switch(test,
    logrank = rep(1, length(times)),
    wilcoxon = total,
    tware = sqrt(total),
    peto = cumprod(1 - dead / (total + 1)))
  fitted <- n * (dead / total)
  scale <- weight^2 * ifelse(total > 1, dead * (total - dead) / (total - 1),
                             0)
  share <- n / total
  v <- diag(colSums(share * scale), k) - crossprod(share * sqrt(scale))
  list(observed = colSums(events), expected = colSums(fitted),
       u = colSums((events - fitted) * weight), v = v)
}

sts_test <- function(data, groups, test = "logrank", strata = NULL) {
  st <- st_data(data)
  tests <- c(logrank = "Log-rank test", wilcoxon =
               "Wilcoxon-Breslow-Gehan test", tware = "Tarone-Ware test",
             peto = "Peto-Peto-Prentice test")
  if (!is.character(test) || length(test) != 1L || !test %in% names(tests)) {
    stop("'test' must be one of ", paste(names(tests), collapse = ", "),
         call. = FALSE)
  }
  groups_at <- some_columns(data, rlang::enquo(groups))
  if (!length(groups_at)) stop("'groups' is missing", call. = FALSE)
  strata_at <- some_columns(data, rlang::enquo(strata))
  g <- strata_of(data, groups_at)
  result <- by_group(data, function(rows) {
    rows <- rows[st$use[rows] & !is.na(g$index[rows])]
    present <- sort(unique(g$index[rows]))
    k <- length(present)
    code <- match(g$index, present)
    pieces <- lapply(st_groups(data, strata_at, rows), function(s) {
      score_test_pieces(st$t0[s$rows], st$t[s$rows], st$d[s$rows],
                        code[s$rows], k, test)
    })
    add <- function(name) {
      Reduce(`+`, lapply(pieces, `[[`, name))
    }
    chi2 <- NA_real_
    if (k > 1L && length(pieces)) {
      v <- add("v")
      keep <- seq_len(k - 1L)
      inverse <- scaled_inverse(v[keep, keep, drop = FALSE])
      if (!is.null(inverse)) {
        u <- add("u")[keep]
        chi2 <- drop(u %*% inverse %*% u)
      }
    }
    table <- if (length(pieces)) {
      data.frame(group = g$text[present], observed = add("observed"),
                 expected = add("expected"), rank_sum = add("u"))
    } else {
      data.frame(group = character(), observed = numeric(),
                 expected = numeric(), rank_sum = numeric())
    }
    list(table = table, stats = data.frame(
      chi2 = chi2, df = max(0L, k - 1L),
      p = stats::pchisq(chi2, max(1L, k - 1L), lower.tail = FALSE)))
  })
  new_report("mstats_sts_test",
             list(table = result$table,
                  stats = collect_stats(result$reports), test = tests[[test]],
                  weighted = test != "logrank",
                  stratified = length(strata_at) > 0L,
                  variable = g$name), result$reports)
}

print.mstats_sts_test <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    s <- report$stats
    columns <- list(
      c(x$variable, t$group, "Total"),
      c("Observed", format_values(t$observed),
        format_values(sum(t$observed))),
      c("Expected", format_fixed(t$expected, 2),
        format_fixed(sum(t$expected), 2)))
    if (x$weighted) {
      columns <- c(columns, list(c("Sum of ranks",
                                   format_values(t$rank_sum), "0")))
    }
    c(paste0(if (x$stratified) "Stratified " else "", x$test),
      table_lines(columns, width, left = integer(), rules = nrow(t)),
      paste0("chi2(", s$df, ") = ", format_fixed(s$chi2, 2)),
      paste("Pr>chi2 =", format_fixed(s$p, 4)))
  })
}

# rates ------------------------------------------------------------------------

strate <- function(data, ..., per = 1, smr = NULL, level = 95) {
  st <- st_data(data)
  check_numbers(per)
  if (per <= 0) stop("'per' must be positive", call. = FALSE)
  z <- z_value(level)
  selected <- select_columns(data, ...)
  if (is.null(selected)) selected <- integer()
  standard <- column_argument(data, rlang::enquo(smr), "smr")
  result <- by_group(data, function(rows) {
    rows <- rows[st$use[rows]]
    if (!is.null(standard)) rows <- rows[!is.na(standard[rows])]
    pieces <- lapply(st_groups(data, selected, rows), function(g) {
      i <- g$rows
      d <- sum(st$d[i])
      follow <- st$t[i] - st$t0[i]
      y <- if (is.null(standard)) sum(follow) / per else {
        sum(follow * standard[i])
      }
      rate <- d / y
      factor <- if (d > 0) exp(z / sqrt(d)) else NA_real_
      data.frame(group = g$name, d = d, y = y, rate = rate,
                 lower = rate / factor, upper = rate * factor)
    })
    empty <- data.frame(group = character(), d = numeric(), y = numeric(),
                        rate = numeric(), lower = numeric(),
                        upper = numeric())
    list(table = do.call(rbind, c(list(empty), pieces)), records = length(rows))
  })
  new_report("mstats_strate",
             list(table = result$table, per = per, level = level,
                  smr = !is.null(standard)), result$reports)
}

print.mstats_strate <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    columns <- list(
      c("Group", ifelse(nzchar(t$group), t$group, "All")),
      c("D", format_values(t$d)),
      c(if (x$smr) "E" else "Y", format_fixed(t$y, 4)),
      c(if (x$smr) "SMR" else "Rate", format_fixed(t$rate, 4)),
      c(paste0("[", x$level, "% CI"), format_fixed(t$lower, 4)),
      c("]", format_fixed(t$upper, 4)))
    c(paste("Number of records =", report$records),
      table_lines(columns, width, left = integer()),
      fit_text(if (x$smr) "SMR = observed / expected failures." else {
        paste0("Rate = failures per ", format_values(x$per),
               " units of analysis time.")
      }, width))
  })
}
