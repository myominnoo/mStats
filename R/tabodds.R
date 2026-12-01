# tabodds and mhodds: odds by exposure level, and score-based odds ratios.

# cases and controls per exposure level (and per stratum of `index`)
level_counts <- function(case, exposure_code, weight, rows, levels) {
  cases <- vapply(levels, function(l) {
    sum(weight[rows][exposure_code[rows] == l & case[rows] %in% 1],
        na.rm = TRUE)
  }, numeric(1))
  controls <- vapply(levels, function(l) {
    sum(weight[rows][exposure_code[rows] == l & case[rows] %in% 0],
        na.rm = TRUE)
  }, numeric(1))
  list(cases = cases, controls = controls)
}

# Clayton and Hills score statistic U and its variance V for one stratum
score_parts <- function(cases, controls, dose) {
  m1 <- sum(cases)
  m0 <- sum(controls)
  t <- m1 + m0
  if (t < 2 || m1 == 0 || m0 == 0) return(c(u = 0, v = 0))
  n <- cases + controls
  u <- sum(cases * dose) - m1 * sum(n * dose) / t
  v <- m1 * m0 / t * (sum(n * dose^2) - sum(n * dose)^2 / t) / (t - 1)
  c(u = u, v = v)
}

# Mantel-Haenszel odds ratio of level `high` against level `low` over strata,
# with the score test and its interval
compare_levels <- function(case, code, weight, rows, strata_index, high, low,
                           level) {
  z <- z_value(level)
  index <- strata_index[rows]
  s <- do.call(rbind, lapply(sort(unique(index[!is.na(index)])), function(i) {
    n <- level_counts(case, code, weight, rows[index %in% i], c(high, low))
    data.frame(a = n$cases[1], b = n$cases[2], c = n$controls[1],
               d = n$controls[2])
  }))
  parts <- rowSums(vapply(seq_len(nrow(s)), function(i) {
    score_parts(c(s$a[i], s$b[i]), c(s$c[i], s$d[i]), c(1, 0))
  }, c(u = 0, v = 0)))
  combined <- mantel_haenszel(s, "or", z)
  chi2 <- divide(parts[["u"]]^2, parts[["v"]])
  ratio <- combined$estimate
  # Stata's limits come from the score test: se(ln OR) = (OR - 1) /
  # (sqrt(OR) chi). At OR = 1 that is 0/0, so the Robins estimate is used.
  limits <- if (isTRUE(abs(ratio - 1) > 1e-6)) {
    log_interval(ratio, abs(ratio - 1) / sqrt(ratio * chi2), z)
  } else combined$interval
  data.frame(odds_ratio = ratio, chi2 = chi2,
             p = stats::pchisq(chi2, 1, lower.tail = FALSE),
             lower = limits[1], upper = limits[2])
}

# one-unit trend in a quantitative exposure, combined over strata
trend_estimate <- function(case, code, dose, weight, rows, strata_index,
                           level) {
  z <- z_value(level)
  index <- strata_index[rows]
  levels <- seq_along(dose)
  parts <- vapply(sort(unique(index[!is.na(index)])), function(i) {
    n <- level_counts(case, code, weight, rows[index %in% i], levels)
    score_parts(n$cases, n$controls, dose)
  }, c(u = 0, v = 0))
  parts <- matrix(parts, 2)
  u <- sum(parts[1, ])
  v <- sum(parts[2, ])
  chi2 <- divide(u^2, v)
  data.frame(odds_ratio = exp(divide(u, v)), chi2 = chi2,
             p = stats::pchisq(chi2, 1, lower.tail = FALSE),
             lower = exp(u / v - z / sqrt(v)),
             upper = exp(u / v + z / sqrt(v)),
             informative = sum(parts[2, ] > 0), strata = ncol(parts))
}

exposure_codes <- function(data, position) {
  p <- categorise(data[[position]], names(data)[position], FALSE)
  present <- seq_along(p$value)[-p$missing_code]
  code <- match(p$code, present)
  values <- data[[position]]
  distinct <- sort(unique(as.vector(unclass(values))[!is.na(code)]),
                   method = "radix")
  dose <- if (is.numeric(distinct)) as.numeric(distinct) else {
    seq_along(present)
  }
  list(code = code, text = category_names(p$value, p$label)[present],
       dose = dose, name = names(data)[position])
}

stratum_index <- function(data, positions) {
  if (!length(positions)) return(rep(1L, nrow(data)))
  strata_of(data, positions)$index
}

tabodds <- function(data, case, exposure, weight = NULL, or = FALSE,
                    adjust = NULL, base = 1, level = 95) {
  check_data(data)
  check_flags(list(or = or))
  z <- z_value(level)
  y <- epi_column(data, rlang::enquo(case), "case")
  outcome <- indicator(data[[y]], names(data)[y])
  w <- weight_values(data, rlang::enquo(weight))
  adjust_at <- some_columns(data, rlang::enquo(adjust))
  if (rlang::quo_is_missing(rlang::enquo(exposure))) {
    stop("'exposure' is missing", call. = FALSE)
  }
  e <- exposure_codes(data, epi_column(data, rlang::enquo(exposure),
                                       "exposure"))
  k <- length(e$text)
  if (!is.numeric(base) || !base %in% seq_len(k)) {
    stop("'base' must be a level number from 1 to ", k, call. = FALSE)
  }
  compare <- or || length(adjust_at) > 0L
  index <- stratum_index(data, adjust_at)
  result <- by_group(data, function(rows) {
    rows <- rows[!is.na(e$code[rows]) & !is.na(outcome[rows]) &
                   !is.na(index[rows]) & !is.na(w[rows])]
    n <- level_counts(outcome, e$code, w, rows, seq_len(k))
    if (compare) {
      table <- do.call(rbind, lapply(seq_len(k), function(i) {
        if (i == base) {
          data.frame(odds_ratio = 1, chi2 = NA_real_, p = NA_real_,
                     lower = NA_real_, upper = NA_real_)
        } else {
          compare_levels(outcome, e$code, w, rows, index, i, base, level)
        }
      }))
      table <- cbind(level = e$text, table)
    } else {
      odds <- divide(n$cases, n$controls)
      se <- sqrt(1 / n$cases + 1 / n$controls)
      table <- data.frame(level = e$text, cases = n$cases,
                          controls = n$controls, odds = odds,
                          lower = odds * exp(-z * se),
                          upper = odds * exp(z * se))
    }
    stats <- NULL
    if (!length(adjust_at)) {
      m1 <- sum(n$cases)
      total <- m1 + sum(n$controls)
      size <- n$cases + n$controls
      expected <- m1 * size / total
      chi2 <- total * (total - 1) / (m1 * (total - m1)) *
        sum(((n$cases - expected)^2 / size)[size > 0])
      df <- sum(size > 0) - 1L
      stats <- data.frame(test = "Test of homogeneity (equal odds)",
                          chi2 = chi2, df = df,
                          p = stats::pchisq(chi2, df, lower.tail = FALSE))
    }
    trend <- trend_estimate(outcome, e$code, e$dose, w, rows, index, level)
    stats <- rbind(stats, data.frame(
      test = "Score test for trend of odds", chi2 = trend$chi2, df = 1L,
      p = trend$p))
    list(table = table, stats = stats)
  })
  new_report("mstats_tabodds",
             list(table = result$table,
                  stats = collect_stats(result$reports), level = level,
                  exposure = e$name,
                  adjust = names(data)[adjust_at]), result$reports)
}

mhodds <- function(data, case, exposure, ..., by = NULL, weight = NULL,
                   compare = NULL, level = 95) {
  check_data(data)
  y <- epi_column(data, rlang::enquo(case), "case")
  outcome <- indicator(data[[y]], names(data)[y])
  w <- weight_values(data, rlang::enquo(weight))
  e <- exposure_codes(data, epi_column(data, rlang::enquo(exposure),
                                       "exposure"))
  controls_at <- select_columns(data, ...)
  by_at <- some_columns(data, rlang::enquo(by))
  adjust <- stratum_index(data, controls_at)
  k <- length(e$text)
  if (k < 2L) stop("the exposure needs at least two levels", call. = FALSE)
  if (!is.null(compare)) {
    levels <- match(compare, e$dose)
    if (length(compare) != 2L || anyNA(levels)) {
      stop("'compare' must give two values of the exposure", call. = FALSE)
    }
  } else if (k == 2L) {
    levels <- c(2L, 1L)
  } else levels <- NULL
  estimate_in <- function(rows, index) {
    if (is.null(levels)) {
      trend_estimate(outcome, e$code, e$dose, w, rows, index, level)
    } else {
      compare_levels(outcome, e$code, w, rows, index, levels[1], levels[2],
                     level)
    }
  }
  result <- by_group(data, function(rows) {
    rows <- rows[!is.na(e$code[rows]) & !is.na(outcome[rows]) &
                   !is.na(adjust[rows]) & !is.na(w[rows])]
    combined <- estimate_in(rows, adjust)
    if (!length(by_at)) return(list(table = cbind(level = "", combined),
                                    stats = NULL))
    by_strata <- strata_of(data, by_at)
    per <- do.call(rbind, lapply(seq_along(by_strata$text), function(i) {
      inside <- rows[by_strata$index[rows] %in% i]
      if (!length(inside)) return(NULL)
      cbind(level = by_strata$text[i], estimate_in(inside, adjust))
    }))
    # combined over both the control and the by variables
    full <- stratum_index(data, c(by_at, controls_at))
    kept <- rows[!is.na(full[rows])]
    combined <- estimate_in(kept, full)
    # homogeneity of the stratum estimates, from their log odds ratios
    log_or <- log(per$odds_ratio)
    variance <- ((log(per$upper) - log(per$lower)) / (2 * z_value(level)))^2
    usable <- is.finite(log_or) & is.finite(variance) & variance > 0
    centre <- sum(log_or[usable] / variance[usable]) /
      sum(1 / variance[usable])
    chi2 <- sum((log_or[usable] - centre)^2 / variance[usable])
    df <- sum(usable) - 1L
    list(table = rbind(per, cbind(level = "Combined", combined)),
         stats = data.frame(
           test = "Approximate test of homogeneity of odds ratios",
           chi2 = chi2, df = df,
           p = stats::pchisq(chi2, df, lower.tail = FALSE)))
  })
  new_report("mstats_tabodds",
             list(table = result$table,
                  stats = collect_stats(result$reports), level = level,
                  exposure = e$name, adjust = names(data)[controls_at]),
             result$reports)
}

print.mstats_tabodds <- function(x, ...) {
  print_report(x, function(report, width) {
    table <- report$table
    table$informative <- table$strata <- NULL
    heads <- c(level = x$exposure, cases = "Cases", controls = "Controls",
               odds = "Odds", odds_ratio = "Odds ratio", chi2 = "chi2",
               p = "P>chi2", lower = paste0("[", x$level, "% CI"),
               upper = "]")
    columns <- lapply(names(table), function(name) {
      values <- table[[name]]
      text <- if (name == "chi2") {
        format_fixed(values, 2)
      } else if (name == "p") {
        format_fixed(values, 4)
      } else format_values(values)
      c(heads[[name]], text)
    })
    stats <- report$stats
    c(if (length(x$adjust)) {
      fit_text(paste("Controlling for", paste(x$adjust, collapse = ", ")),
               width)
    },
    table_lines(columns, width, left = integer()),
    unlist(lapply(test_lines(stats), fit_text, width = width)))
  })
}
