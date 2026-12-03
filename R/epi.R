# ir, cs, cc, mcc and their immediate forms, modelled on Stata's epitab.

# arguments --------------------------------------------------------------------

# the single column named by an argument
epi_column <- function(data, quo, name) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) {
    stop("'", name, "' is missing", call. = FALSE)
  }
  position <- unname(tidyselect::eval_select(quo, data))
  if (length(position) != 1L) {
    stop("'", name, "' must name one variable", call. = FALSE)
  }
  position
}

some_columns <- function(data, quo) {
  if (rlang::quo_is_missing(quo) || rlang::quo_is_null(quo)) return(integer())
  unname(tidyselect::eval_select(quo, data))
}

count_values <- function(x, name) {
  if (!(is.numeric(x) || is.logical(x))) {
    stop("'", name, "' must be numeric", call. = FALSE)
  }
  values <- as.numeric(unclass(x))
  if (any(values < 0 | is.infinite(values), na.rm = TRUE)) {
    stop("'", name, "' cannot be negative or infinite", call. = FALSE)
  }
  values
}

weight_values <- function(data, quo) {
  position <- some_columns(data, quo)
  if (!length(position)) return(rep(1, nrow(data)))
  if (length(position) > 1L) {
    stop("'weight' must name one variable", call. = FALSE)
  }
  w <- count_values(data[[position]], names(data)[position])
  if (any(w != round(w), na.rm = TRUE)) {
    stop("'weight' must be whole numbers (frequency weights)", call. = FALSE)
  }
  w
}

# as in Stata, any nonzero value means exposed (or a case)
indicator <- function(x, name) {
  if (!(is.numeric(x) || is.logical(x))) {
    stop("'", name, "' must be numeric: 0 for no, anything else for yes",
         call. = FALSE)
  }
  as.numeric(unclass(x) != 0)
}

# text for each value of one or more stratifying variables, in sorted order
strata_of <- function(data, positions) {
  if (!length(positions)) return(NULL)
  pieces <- lapply(positions, function(i) {
    categorise(data[[i]], names(data)[i], FALSE)
  })
  codes <- lapply(pieces, `[[`, "code")
  absent <- Reduce(`|`, lapply(pieces, function(p) p$code == p$missing_code))
  id <- do.call(paste, c(codes, sep = "\r"))
  text <- do.call(paste, c(lapply(pieces, function(p) {
    category_names(p$value, p$label)[p$code]
  }), sep = ", "))
  id[absent] <- NA
  first <- which(!duplicated(id) & !is.na(id))
  first <- first[do.call(order, lapply(codes, `[`, first))]
  list(index = match(id, id[first]), text = text[first],
       name = paste(names(data)[positions], collapse = ", "))
}

# stratum totals: for person-time a, b, n1, n0; otherwise a, b, c, d
tally <- function(case, exposed, time, weight, rows, strata) {
  index <- if (is.null(strata)) rep(1L, length(rows)) else strata$index[rows]
  k <- if (is.null(strata)) 1L else length(strata$text)
  add <- function(x, keep) {
    vapply(seq_len(k), function(i) {
      sum(x[keep & index %in% i])
    }, numeric(1))
  }
  e <- exposed[rows]
  y <- case[rows]
  w <- weight[rows]
  used <- !is.na(e) & !is.na(y) & !is.na(w) & !is.na(index)
  if (!is.null(time)) {
    t <- time[rows]
    used <- used & !is.na(t)
    s <- data.frame(a = add(y * w, used & e %in% 1),
                    b = add(y * w, used & e %in% 0),
                    n1 = add(t * w, used & e %in% 1),
                    n0 = add(t * w, used & e %in% 0))
  } else {
    s <- data.frame(a = add(w, used & e %in% 1 & y %in% 1),
                    b = add(w, used & e %in% 0 & y %in% 1),
                    c = add(w, used & e %in% 1 & y %in% 0),
                    d = add(w, used & e %in% 0 & y %in% 0))
  }
  s$stratum <- if (is.null(strata)) "" else strata$text
  s[rowSums(s[vapply(s, is.numeric, TRUE)]) > 0, , drop = FALSE]
}

new_epi <- function(result, ...) {
  new_report("mstats_epi", c(list(table = result$table), list(...)),
             result$reports)
}

reri <- function(data, outcome, exposure1, exposure2) {
  check_data(data)
  y <- indicator(data[[epi_column(data, rlang::enquo(outcome), "outcome")]], "outcome")
  a <- indicator(data[[epi_column(data, rlang::enquo(exposure1), "exposure1")]], "exposure1")
  b <- indicator(data[[epi_column(data, rlang::enquo(exposure2), "exposure2")]], "exposure2")
  keep <- !is.na(y) & !is.na(a) & !is.na(b)
  cells <- vapply(c("00", "10", "01", "11"), function(key) {
    own <- keep & paste0(a, b) == key
    c(events = sum(y[own]), total = sum(own))
  }, numeric(2))
  if (any(cells["total", ] == 0)) stop("each exposure combination needs observations", call. = FALSE)
  risk <- cells["events", ] / cells["total", ]
  rr <- risk / risk["00"]
  value <- rr["11"] - rr["10"] - rr["01"] + 1
  table <- data.frame(group = names(risk), events = cells["events", ], total = cells["total", ], risk = risk, risk_ratio = rr)
  new_report("mstats_reri", list(table = table, reri = value), list(list(title = "", table = table)))
}

print.mstats_reri <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    c(table_lines(list(c("Exposure", t$group), c("Events", format_values(t$events)), c("Total", format_values(t$total)), c("Risk", format_fixed(t$risk, 4)), c("Risk ratio", format_fixed(t$risk_ratio, 4))), width, left = integer()),
      paste("RERI =", format_fixed(x$reri, 4)))
  })
}

one_epi <- function(report, level) {
  new_report("mstats_epi",
             list(table = report$table, stats = report$stats, level = level),
             list(c(list(title = ""), report)))
}

# single tables ----------------------------------------------------------------

rate_report <- function(a, b, n1, n0, exact, level) {
  z <- z_value(level)
  r1 <- divide(a, n1)
  r0 <- divide(b, n0)
  difference <- r1 - r0
  se <- sqrt(a / n1^2 + b / n0^2)
  ratio <- divide(r1, r0)
  interval <- rate_ratio_exact(a, b, n1, n0, level)
  table <- rbind(
    estimate("Inc. rate diff.", difference, difference - z * se,
             difference + z * se),
    estimate("Inc. rate ratio", ratio, interval[1], interval[2], "exact"),
    fraction_rows(ratio, interval, a / (a + b), n1 / (n1 + n0), "exact"))
  m1 <- a + b
  share <- n1 / (n1 + n0)
  below <- stats::pbinom(a, m1, share)
  above <- stats::pbinom(a - 1, m1, share, lower.tail = FALSE)
  if (!exact) {
    half <- stats::dbinom(a, m1, share) / 2
    below <- below - half
    above <- above - half
  }
  stats <- data.frame(p_lower = below, p_upper = above,
                      p = min(1, 2 * min(below, above)), midp = !exact)
  grid <- list(c("", "Cases", "Person-time", "Incidence rate"),
               c("Exposed", a, n1, format_values(r1)),
               c("Unexposed", b, n0, format_values(r0)),
               c("Total", a + b, n1 + n0, format_values(divide(a + b, n1 + n0))))
  list(table = table, stats = stats, grid = grid,
       heading = "Incidence-rate comparison",
       counts = data.frame(a = a, b = b, n1 = n1, n0 = n0))
}

counts_grid <- function(a, b, c, d, last) {
  columns <- list(c("", "Cases", last, "Total"),
                  c("Exposed", a, c, a + c),
                  c("Unexposed", b, d, b + d),
                  c("Total", a + b, c + d, a + b + c + d))
  columns
}

cohort_report <- function(a, b, c, d, or, woolf, exact, level) {
  z <- z_value(level)
  n1 <- a + c
  n0 <- b + d
  r1 <- divide(a, n1)
  r0 <- divide(b, n0)
  difference <- r1 - r0
  se <- sqrt(a * c / n1^3 + b * d / n0^3)
  ratio <- divide(r1, r0)
  interval <- log_interval(ratio, sqrt(c / (a * n1) + d / (b * n0)), z)
  table <- rbind(
    estimate("Risk difference", difference, difference - z * se,
             difference + z * se),
    estimate("Risk ratio", ratio, interval[1], interval[2]),
    fraction_rows(ratio, interval, a / (a + b), n1 / (n1 + n0)))
  if (or) table <- rbind(table, odds_row(a, b, c, d, level,
                                         if (woolf) "Woolf" else "Cornfield"))
  grid <- counts_grid(a, b, c, d, "Noncases")
  grid <- Map(c, grid, c("Risk", format_values(r1), format_values(r0),
                         format_values(divide(a + b, n1 + n0))))
  list(table = table, stats = table_tests(a, b, c, d, exact), grid = grid,
       heading = "", counts = data.frame(a = a, b = b, c = c, d = d))
}

odds_row <- function(a, b, c, d, level, method) {
  z <- z_value(level)
  ratio <- divide(a * d, b * c)
  interval <- switch(method,
    Woolf = log_interval(ratio, sqrt(1 / a + 1 / b + 1 / c + 1 / d), z),
    Cornfield = odds_ratio_cornfield(a, b, c, d, z),
    exact = odds_ratio_exact(a, b, c, d, level))
  estimate("Odds ratio", ratio, interval[1], interval[2], method)
}

table_tests <- function(a, b, c, d, exact) {
  if (exact) {
    p <- fisher_tails(a, b, c, d)
    return(data.frame(p_exact = p[["two_sided"]],
                      p_exact_one_sided = p[["one_sided"]]))
  }
  chi2 <- table_chi2(a, b, c, d)
  data.frame(chi2 = chi2, df = 1L,
             p = stats::pchisq(chi2, 1, lower.tail = FALSE))
}

case_control_report <- function(a, b, c, d, method, exact, level) {
  row <- odds_row(a, b, c, d, level, method)
  table <- rbind(row, fraction_rows(row$estimate, c(row$lower, row$upper),
                                    a / (a + b), NA_real_, method,
                                    odds = TRUE))
  # proportions exposed form the last column, one per row
  proportion <- divide(c(a, c, a + c), c(a + b, c + d, a + b + c + d))
  grid <- c(counts_grid(a, b, c, d, "Controls"),
            list(c("Prop. exposed", format_fixed(proportion, 4))))
  list(table = table, stats = table_tests(a, b, c, d, exact), grid = grid,
       heading = "", counts = data.frame(a = a, b = b, c = c, d = d))
}

check_cells <- function(...) {
  cells <- list(...)
  ok <- vapply(cells, function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0
  }, TRUE)
  if (!all(ok)) {
    stop("each count must be a single number, 0 or more", call. = FALSE)
  }
}

iri <- function(a, b, n1, n0, exact = FALSE, level = 95) {
  check_cells(a, b, n1, n0)
  check_flags(list(exact = exact))
  one_epi(rate_report(a, b, n1, n0, exact, level), level)
}

csi <- function(a, b, c, d, or = FALSE, woolf = FALSE, exact = FALSE,
                level = 95) {
  check_cells(a, b, c, d)
  check_flags(list(or = or, woolf = woolf, exact = exact))
  one_epi(cohort_report(a, b, c, d, or, woolf, exact, level), level)
}

cci <- function(a, b, c, d, woolf = FALSE, cornfield = FALSE, exact = FALSE,
                level = 95) {
  check_cells(a, b, c, d)
  check_flags(list(woolf = woolf, cornfield = cornfield, exact = exact))
  method <- interval_method(woolf, cornfield)
  one_epi(case_control_report(a, b, c, d, method, exact, level), level)
}

interval_method <- function(woolf, cornfield) {
  if (woolf && cornfield) {
    stop("choose either 'woolf' or 'cornfield'", call. = FALSE)
  }
  if (woolf) "Woolf" else if (cornfield) "Cornfield" else "exact"
}

# data commands ----------------------------------------------------------------

# `standard` is "istandard", "estandard", or the name of a weight variable
standard_weights <- function(data, standard, kind_of_data, rows, strata, s) {
  if (is.null(standard)) return(NULL)
  if (!is.character(standard) || length(standard) != 1L) {
    stop("'standard' must be \"istandard\", \"estandard\" or a variable name",
         call. = FALSE)
  }
  internal <- standard == "istandard"
  if (internal || standard == "estandard") {
    w <- switch(kind_of_data,
      rate = if (internal) s$n1 else s$n0,
      cohort = if (internal) s$a + s$c else s$b + s$d,
      case_control = if (internal) s$c else s$d)
    label <- if (internal) "I. standardized" else "E. standardized"
    return(list(w = w, label = label))
  }
  if (!standard %in% names(data)) {
    stop("no variable named '", standard, "'", call. = FALSE)
  }
  values <- count_values(data[[standard]], standard)[rows]
  index <- strata$index[rows]
  w <- vapply(s$stratum, function(name) {
    found <- unique(values[index %in% match(name, strata$text) &
                             !is.na(values)])
    if (length(found) != 1L) {
      stop("'", standard, "' must have one value in each stratum",
           call. = FALSE)
    }
    found
  }, numeric(1))
  list(w = unname(w), label = "Standardized")
}

# stratum rows followed by crude and combined estimates
stratified_report <- function(s, kind, effect_rows, crude, weights, pool,
                              heading, level, test = "M-H", bd = FALSE,
                              tarone = FALSE) {
  z <- z_value(level)
  table <- effect_rows
  table$weight <- NA_real_
  mh <- NULL
  if (is.null(weights)) {
    if (kind %in% c("irr", "rr", "or")) {
      mh <- mantel_haenszel(s, kind, z)
      table$weight <- mh$weight
    }
  } else table$weight <- weights$w
  add <- function(measure, value, interval, method = "") {
    row <- estimate(measure, value, interval[1], interval[2], method)
    row$weight <- NA_real_
    table <<- rbind(table, row)
  }
  add("Crude", crude$estimate, c(crude$lower, crude$upper), crude$method)
  direct <- NULL
  if (pool) {
    if (!kind %in% c("irr", "ird", "rr", "rd", "or")) stop("cannot pool")
    direct <- pooled_direct(s, kind, z)
    add("Pooled (direct)", direct$estimate, direct$interval)
  }
  if (!is.null(weights)) {
    result <- standardized(s, kind, weights$w, z)
    add(weights$label, result$estimate, result$interval)
  } else if (!is.null(mh)) {
    add("M-H combined", mh$estimate, mh$interval)
  }
  tests <- NULL
  label <- function(frame, name) {
    if (is.null(frame)) NULL else cbind(test = name, frame)
  }
  if (!is.null(direct)) {
    tests <- label(homogeneity(s, kind, direct$estimate),
                   "Test of homogeneity (direct)")
  } else if (!is.null(mh)) {
    tests <- label(homogeneity(s, kind, mh$estimate),
                   "Test of homogeneity (M-H)")
  }
  if (kind == "or" && is.null(weights)) {
    if (bd) {
      tests <- rbind(tests, label(breslow_day(s, mh$estimate, FALSE),
                                  "Breslow-Day test of homogeneity"))
    }
    if (tarone) {
      tests <- rbind(tests, label(breslow_day(s, mh$estimate, TRUE),
                                  "Tarone test of homogeneity"))
    }
    tests <- rbind(tests, label(mh_test(s),
                                "Test that combined odds ratio = 1"))
  }
  rownames(table) <- NULL
  list(table = table, stats = tests, grid = NULL, heading = heading,
       counts = s)
}

check_strata_options <- function(strata, standard, pool) {
  if (is.null(strata) && (!is.null(standard) || pool)) {
    stop("'standard' and 'pool' need 'by'", call. = FALSE)
  }
}

ir <- function(data, case, exposed, time, by = NULL, weight = NULL,
               standard = NULL, ird = FALSE, pool = FALSE, exact = FALSE,
               level = 95) {
  check_data(data)
  check_flags(list(ird = ird, pool = pool, exact = exact))
  y <- epi_column(data, rlang::enquo(case), "case")
  e <- epi_column(data, rlang::enquo(exposed), "exposed")
  t <- epi_column(data, rlang::enquo(time), "time")
  strata <- strata_of(data, some_columns(data, rlang::enquo(by)))
  check_strata_options(strata, standard, pool)
  if (ird && is.null(standard)) stop("'ird' needs 'standard'", call. = FALSE)
  w <- weight_values(data, rlang::enquo(weight))
  cases <- count_values(data[[y]], names(data)[y])
  times <- count_values(data[[t]], names(data)[t])
  status <- indicator(data[[e]], names(data)[e])
  result <- by_group(data, function(rows) {
    s <- tally(cases, status, times, w, rows, strata)
    total <- as.list(colSums(s[c("a", "b", "n1", "n0")]))
    whole <- with(total, rate_report(a, b, n1, n0, exact, level))
    if (is.null(strata)) return(whole)
    kind <- if (ird) "ird" else "irr"
    z <- z_value(level)
    effects <- do.call(rbind, lapply(seq_len(nrow(s)), function(i) {
      one <- rate_report(s$a[i], s$b[i], s$n1[i], s$n0[i], exact, level)
      row <- one$table[if (ird) 1L else 2L, ]
      row$measure <- s$stratum[i]
      row
    }))
    crude <- whole$table[if (ird) 1L else 2L, ]
    stratified_report(s, kind, effects, crude,
                      standard_weights(data, standard, "rate", rows, strata, s),
                      pool, if (ird) "IRD" else "IRR", level)
  })
  new_epi(result, stats = collect_stats(result$reports), level = level)
}

cs <- function(data, case, exposed, by = NULL, weight = NULL, or = FALSE,
               woolf = FALSE, exact = FALSE, rd = FALSE, standard = NULL,
               pool = FALSE, level = 95) {
  check_data(data)
  check_flags(list(or = or, woolf = woolf, exact = exact, rd = rd,
                   pool = pool))
  y <- epi_column(data, rlang::enquo(case), "case")
  e <- epi_column(data, rlang::enquo(exposed), "exposed")
  strata <- strata_of(data, some_columns(data, rlang::enquo(by)))
  check_strata_options(strata, standard, pool)
  if (rd && is.null(standard)) stop("'rd' needs 'standard'", call. = FALSE)
  if (or && (rd || !is.null(standard))) {
    stop("'or' cannot be combined with 'rd' or 'standard'", call. = FALSE)
  }
  w <- weight_values(data, rlang::enquo(weight))
  outcome <- indicator(data[[y]], names(data)[y])
  status <- indicator(data[[e]], names(data)[e])
  result <- by_group(data, function(rows) {
    s <- tally(outcome, status, NULL, w, rows, strata)
    total <- as.list(colSums(s[c("a", "b", "c", "d")]))
    whole <- with(total, cohort_report(a, b, c, d, or, woolf, exact, level))
    if (is.null(strata)) return(whole)
    kind <- if (or) "or" else if (rd) "rd" else "rr"
    wanted <- c(or = "Odds ratio", rd = "Risk difference",
                rr = "Risk ratio")[[kind]]
    effects <- do.call(rbind, lapply(seq_len(nrow(s)), function(i) {
      one <- cohort_report(s$a[i], s$b[i], s$c[i], s$d[i], or, woolf, FALSE,
                           level)
      row <- one$table[one$table$measure == wanted, ]
      row$measure <- s$stratum[i]
      row
    }))
    crude <- whole$table[whole$table$measure == wanted, ]
    stratified_report(
      s, kind, effects, crude,
      standard_weights(data, standard, "cohort", rows, strata, s), pool,
      c(or = "Odds ratio", rd = "Risk diff.", rr = "Risk ratio")[[kind]],
      level)
  })
  new_epi(result, stats = collect_stats(result$reports), level = level)
}

cc <- function(data, case, exposed, by = NULL, weight = NULL, woolf = FALSE,
               cornfield = FALSE, exact = FALSE, bd = FALSE, tarone = FALSE,
               standard = NULL, pool = FALSE, level = 95) {
  check_data(data)
  check_flags(list(woolf = woolf, cornfield = cornfield, exact = exact,
                   bd = bd, tarone = tarone, pool = pool))
  method <- interval_method(woolf, cornfield)
  y <- epi_column(data, rlang::enquo(case), "case")
  e <- epi_column(data, rlang::enquo(exposed), "exposed")
  strata <- strata_of(data, some_columns(data, rlang::enquo(by)))
  check_strata_options(strata, standard, pool)
  if (is.null(strata) && (bd || tarone)) {
    stop("'bd' and 'tarone' need 'by'", call. = FALSE)
  }
  w <- weight_values(data, rlang::enquo(weight))
  outcome <- indicator(data[[y]], names(data)[y])
  status <- indicator(data[[e]], names(data)[e])
  result <- by_group(data, function(rows) {
    s <- tally(outcome, status, NULL, w, rows, strata)
    total <- as.list(colSums(s[c("a", "b", "c", "d")]))
    whole <- with(total, case_control_report(a, b, c, d, method, exact, level))
    if (is.null(strata)) return(whole)
    effects <- do.call(rbind, lapply(seq_len(nrow(s)), function(i) {
      row <- odds_row(s$a[i], s$b[i], s$c[i], s$d[i], level, method)
      row$measure <- s$stratum[i]
      row
    }))
    stratified_report(
      s, "or", effects, whole$table[1, ],
      standard_weights(data, standard, "case_control", rows, strata, s), pool,
      "Odds ratio", level, bd = bd, tarone = tarone)
  })
  new_epi(result, stats = collect_stats(result$reports), level = level)
}

collect_stats <- function(reports) {
  pieces <- lapply(reports, `[[`, "stats")
  if (!length(pieces)) return(NULL)
  do.call(rbind, pieces)
}

# matched pairs ----------------------------------------------------------------

mcci <- function(a, b, c, d, level = 95) {
  check_cells(a, b, c, d)
  one_epi(matched_report(a, b, c, d, level), level)
}

mcc <- function(data, case_exposed, control_exposed, weight = NULL,
                level = 95) {
  check_data(data)
  x <- epi_column(data, rlang::enquo(case_exposed), "case_exposed")
  y <- epi_column(data, rlang::enquo(control_exposed), "control_exposed")
  w <- weight_values(data, rlang::enquo(weight))
  first <- indicator(data[[x]], names(data)[x])
  second <- indicator(data[[y]], names(data)[y])
  result <- by_group(data, function(rows) {
    cell <- function(i, j) {
      sum(w[rows][first[rows] %in% i & second[rows] %in% j], na.rm = TRUE)
    }
    matched_report(cell(1, 1), cell(1, 0), cell(0, 1), cell(0, 0), level)
  })
  new_epi(result, stats = collect_stats(result$reports), level = level)
}

matched_report <- function(a, b, c, d, level) {
  z <- z_value(level)
  t <- a + b + c + d
  cases <- (a + b) / t
  controls <- (a + c) / t
  difference <- cases - controls
  se <- sqrt((a + d) * (b + c) + 4 * b * c) / t^1.5
  half <- z * se + 1 / t
  ratio <- divide(cases, controls)
  ratio_limits <- log_interval(ratio, sqrt((b + c) / ((a + b) * (a + c))), z)
  relative <- divide(b - c, b + d)
  relative_se <- sqrt((b + c + d) * (b * c + b * d + c * d) - b * c * d) /
    (b + d)^2
  odds <- divide(b, c)
  p <- if (b + c > 0) binomial_exact(b, b + c, level) else c(NA, NA)
  table <- rbind(
    estimate("difference", difference, difference - half, difference + half),
    estimate("ratio", ratio, ratio_limits[1], ratio_limits[2]),
    estimate("rel. diff.", relative, relative - z * relative_se,
             relative + z * relative_se),
    estimate("odds ratio", odds, p[1] / (1 - p[1]), p[2] / (1 - p[2]),
             "exact"))
  chi2 <- divide((b - c)^2, b + c)
  stats <- data.frame(
    chi2 = chi2, df = 1L, p = stats::pchisq(chi2, 1, lower.tail = FALSE),
    p_exact = if (b + c > 0) {
      min(1, 2 * stats::pbinom(min(b, c), b + c, 0.5))
    } else NA_real_,
    proportion_cases = cases, proportion_controls = controls)
  grid <- list(c("Cases \\ Controls", "Exposed", "Unexposed", "Total"),
               c("Exposed", a, c, a + c), c("Unexposed", b, d, b + d),
               c("Total", a + b, c + d, t))
  list(table = table, stats = stats, grid = grid, heading = "Matched pairs",
       counts = data.frame(a = a, b = b, c = c, d = d))
}

# printing ---------------------------------------------------------------------

print.mstats_epi <- function(x, ...) {
  print_report(x, function(report, width) epi_lines(report, x$level, width))
}

epi_lines <- function(report, level, width) {
  lines <- character()
  stratified <- is.null(report$grid)
  if (!stratified) {
    if (nzchar(report$heading)) lines <- c(lines, report$heading)
    lines <- c(lines, table_lines(lapply(report$grid, as.character), width,
                                  left = integer()))
  }
  table <- report$table
  limits <- paste0("[", level, "% CI")
  columns <- list(
    c(if (stratified) "Stratum" else "Measure", table$measure),
    c(if (stratified) report$heading else "Estimate",
      format_values(table$estimate)),
    c(limits, ifelse(is.na(table$lower), "", format_values(table$lower))),
    c("]", ifelse(is.na(table$upper), "", format_values(table$upper))),
    c("Method", table$method))
  if (stratified && any(!is.na(table$weight))) {
    columns <- c(columns, list(c("Weight", ifelse(
      is.na(table$weight), "", format_values(table$weight)))))
  }
  lines <- c(lines, table_lines(columns, width, left = integer()))
  c(lines, unlist(lapply(test_lines(report$stats), fit_text, width = width)))
}

test_lines <- function(stats) {
  if (is.null(stats)) return(character())
  p <- function(x) format_fixed(x, 4)
  if (!is.null(stats$test)) {
    return(paste0(stats$test, ": chi2(", stats$df, ") = ",
                  format_fixed(stats$chi2, 2), "  Pr>chi2 = ", p(stats$p)))
  }
  if (!is.null(stats$midp)) {
    kind <- if (stats$midp) "Mid-p" else "Exact"
    return(c(paste0(kind, " p-values: lower one-sided = ", p(stats$p_lower),
                    ", upper = ", p(stats$p_upper)),
             paste0("Two-sided p-value = ", p(stats$p))))
  }
  if (!is.null(stats$proportion_cases)) {
    return(c(paste0("McNemar's chi2(1) = ", format_fixed(stats$chi2, 2),
                    "  Prob > chi2 = ", p(stats$p)),
             paste("Exact McNemar significance probability =",
                   p(stats$p_exact)),
             paste0("Proportion with factor: cases ",
                    format_values(stats$proportion_cases), ", controls ",
                    format_values(stats$proportion_controls))))
  }
  if (!is.null(stats$p_exact)) {
    return(c(paste("1-sided Fisher's exact P =", p(stats$p_exact_one_sided)),
             paste("2-sided Fisher's exact P =", p(stats$p_exact))))
  }
  paste0("chi2(1) = ", format_fixed(stats$chi2, 2), "  Pr>chi2 = ",
         p(stats$p))
}
