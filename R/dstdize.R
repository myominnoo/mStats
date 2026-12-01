# dstdize and istdize: direct and indirect standardization, as in Stata.

# one text key per row from the strata variables, using value labels so that
# two datasets coded differently still match
key_of <- function(data, names) {
  if (!all(names %in% names(data))) {
    stop("variable '", setdiff(names, names(data))[1], "' is not in the data",
         call. = FALSE)
  }
  pieces <- lapply(names, function(name) {
    p <- categorise(data[[name]], name, FALSE)
    text <- category_names(p$value, p$label)[p$code]
    text[p$code == p$missing_code] <- NA
    text
  })
  key <- do.call(paste, c(pieces, sep = ", "))
  key[Reduce(`|`, lapply(pieces, is.na))] <- NA
  key
}

# row numbers for each study population
populations <- function(data, positions) {
  if (!length(positions)) return(list(list(title = "", rows = seq_len(nrow(data)))))
  s <- strata_of(data, positions)
  lapply(seq_along(s$text), function(i) {
    list(title = paste(s$name, "=", s$text[i]), name = s$text[i],
         rows = which(s$index %in% i))
  })
}

sum_by <- function(x, key, levels) {
  vapply(levels, function(level) sum(x[key %in% level], na.rm = TRUE),
         numeric(1), USE.NAMES = FALSE)
}

dstdize <- function(data, charvar, popvar, strata, by, using = NULL,
                    base = NULL, level = 95) {
  check_data(data)
  z <- z_value(level)
  y <- epi_column(data, rlang::enquo(charvar), "charvar")
  n <- epi_column(data, rlang::enquo(popvar), "popvar")
  strata_at <- some_columns(data, rlang::enquo(strata))
  if (!length(strata_at)) stop("'strata' is missing", call. = FALSE)
  by_at <- some_columns(data, rlang::enquo(by))
  if (!length(by_at)) stop("'by' is missing", call. = FALSE)
  if (!is.null(using) && !is.null(base)) {
    stop("choose either 'using' or 'base'", call. = FALSE)
  }
  cases <- count_values(data[[y]], names(data)[y])
  size <- count_values(data[[n]], names(data)[n])
  key <- key_of(data, names(data)[strata_at])
  key[is.na(cases) | is.na(size)] <- NA
  groups <- populations(data, by_at)

  if (!is.null(using)) {
    check_data(using)
    if (!names(data)[n] %in% names(using)) {
      stop("`using` needs the variable '", names(data)[n], "'", call. = FALSE)
    }
    standard_key <- key_of(using, names(data)[strata_at])
    standard_size <- count_values(using[[names(data)[n]]], names(data)[n])
  } else {
    chosen <- seq_len(nrow(data))
    if (!is.null(base)) {
      hit <- vapply(groups, function(g) identical(g$name, as.character(base)),
                    TRUE)
      if (!any(hit)) stop("'base' matches no population", call. = FALSE)
      chosen <- groups[[which(hit)[1]]]$rows
    }
    standard_key <- key[chosen]
    standard_size <- size[chosen]
  }
  levels <- unique(standard_key[!is.na(standard_key)])
  levels <- levels[levels %in% key]
  if (!length(levels)) stop("no strata are shared with the standard",
                            call. = FALSE)
  # keep the order in which strata appear in the data
  levels <- unique(key[key %in% levels])
  weight <- sum_by(standard_size, standard_key, levels)
  share <- weight / sum(weight)

  reports <- lapply(groups, function(g) {
    k <- key[g$rows]
    c_i <- sum_by(cases[g$rows], k, levels)
    n_i <- sum_by(size[g$rows], k, levels)
    present <- n_i > 0
    w <- share[present] / sum(share[present])
    rate <- c_i[present] / n_i[present]
    adjusted <- sum(w * rate)
    se <- sqrt(sum(w^2 * rate * (1 - rate) / n_i[present]))
    strata_table <- data.frame(
      stratum = levels[present], pop = n_i[present], cases = c_i[present],
      pop_dist = n_i[present] / sum(n_i), rate = rate, std_dist = w,
      product = w * rate)
    list(title = g$title, strata = strata_table,
         summary = data.frame(
           population = if (is.null(g$name)) "" else g$name,
           n = sum(n_i), cases = sum(c_i), crude = sum(c_i) / sum(n_i),
           adjusted = adjusted, lower = adjusted - z * se,
           upper = adjusted + z * se, se = se,
           adjusted_cases = adjusted * sum(n_i)))
  })
  new_report("mstats_dstdize",
             list(table = do.call(rbind, lapply(reports, `[[`, "summary")),
                  standard = data.frame(stratum = levels, pop = weight,
                                        dist = share),
                  level = level), reports)
}

istdize <- function(data, cases, pop, strata, using, popvars = NULL,
                    rate = NULL, crude = NULL, by = NULL, level = 95) {
  check_data(data)
  check_data(using)
  z_value(level)
  y <- epi_column(data, rlang::enquo(cases), "cases")
  n <- epi_column(data, rlang::enquo(pop), "pop")
  strata_at <- some_columns(data, rlang::enquo(strata))
  if (!length(strata_at)) stop("'strata' is missing", call. = FALSE)
  if (is.null(popvars) == is.null(rate)) {
    stop("give either 'popvars' or 'rate'", call. = FALSE)
  }
  needed <- function(name) {
    if (!is.character(name) || !name %in% names(using)) {
      stop("`using` needs the variable named in 'popvars' or 'rate'",
           call. = FALSE)
    }
    count_values(using[[name]], name)
  }
  standard_key <- key_of(using, names(data)[strata_at])
  if (anyDuplicated(standard_key[!is.na(standard_key)])) {
    stop("`using` must have one row per stratum", call. = FALSE)
  }
  if (!is.null(popvars)) {
    if (length(popvars) != 2L) {
      stop("'popvars' names the cases and the population", call. = FALSE)
    }
    standard_cases <- needed(popvars[1])
    standard_pop <- needed(popvars[2])
    standard_rate <- standard_cases / standard_pop
    crude <- sum(standard_cases, na.rm = TRUE) /
      sum(standard_pop, na.rm = TRUE)
  } else {
    standard_rate <- needed(rate)
    if (is.character(crude)) crude <- unique(stats::na.omit(needed(crude)))
    if (!is.numeric(crude) || length(crude) != 1L) {
      stop("'crude' must be one number, or a variable with one value",
           call. = FALSE)
    }
  }
  observed_all <- count_values(data[[y]], names(data)[y])
  size <- count_values(data[[n]], names(data)[n])
  key <- key_of(data, names(data)[strata_at])
  tail <- (1 - level / 100) / 2
  reports <- lapply(populations(data, some_columns(data, rlang::enquo(by))),
                    function(g) {
    observed <- unique(stats::na.omit(observed_all[g$rows]))
    if (length(observed) != 1L) {
      stop("'", names(data)[y], "' must hold one total in each population",
           call. = FALSE)
    }
    k <- key[g$rows]
    shared <- unique(k[k %in% standard_key & !is.na(k) &
                         !is.na(size[g$rows])])
    n_i <- sum_by(size[g$rows], k, shared)
    r_i <- standard_rate[match(shared, standard_key)]
    expected <- sum(n_i * r_i)
    smr <- observed / expected
    low <- if (observed > 0) stats::qchisq(tail, 2 * observed) / 2 else 0
    high <- stats::qchisq(1 - tail, 2 * observed + 2) / 2
    list(title = g$title,
         strata = data.frame(stratum = shared, rate = r_i, pop = n_i,
                             expected = n_i * r_i),
         summary = data.frame(
           population = if (is.null(g$name)) "" else g$name,
           observed = observed, expected = expected, smr = smr,
           smr_lower = low / expected, smr_upper = high / expected,
           crude = observed / sum(n_i), adjusted = crude * smr,
           lower = crude * low / expected, upper = crude * high / expected))
  })
  new_report("mstats_istdize",
             list(table = do.call(rbind, lapply(reports, `[[`, "summary")),
                  crude = crude, level = level), reports)
}

print.mstats_dstdize <- function(x, ...) {
  limits <- paste0("[", x$level, "% CI")
  print_report(x, function(report, width) {
    s <- report$strata
    m <- report$summary
    c(table_lines(list(c("Stratum", s$stratum), c("Pop.", format_values(s$pop)),
                       c("Cases", format_values(s$cases)),
                       c("Pop. dist.", format_fixed(s$pop_dist, 3)),
                       c("Rate", format_fixed(s$rate, 4)),
                       c("Std. dist.", format_fixed(s$std_dist, 3)),
                       c("s*P", format_fixed(s$product, 4))),
                  width, left = integer()),
      paste("Adjusted cases =", format_fixed(m$adjusted_cases, 1)),
      paste("Crude rate     =", format_values(m$crude)),
      paste("Adjusted rate  =", format_values(m$adjusted)),
      fit_text(paste0(limits, ": ", format_values(m$lower), ", ",
                      format_values(m$upper), "]"), width))
  })
}

print.mstats_istdize <- function(x, ...) {
  limits <- paste0("[", x$level, "% CI")
  print_report(x, function(report, width) {
    s <- report$strata
    m <- report$summary
    interval <- function(a, b) {
      paste0(limits, ": ", format_values(a), ", ", format_values(b), "]")
    }
    c(table_lines(list(c("Stratum", s$stratum),
                       c("Std. rate", format_fixed(s$rate, 4)),
                       c("Observed pop.", format_values(s$pop)),
                       c("Expected cases", format_fixed(s$expected, 2))),
                  width, left = integer()),
      paste("Observed cases =", format_values(m$observed)),
      paste("Expected cases =", format_fixed(m$expected, 2)),
      paste("SMR (Obs/Exp)  =", format_values(m$smr)),
      fit_text(paste("SMR exact", interval(m$smr_lower, m$smr_upper)), width),
      paste("Crude rate     =", format_values(m$crude)),
      paste("Adjusted rate  =", format_values(m$adjusted)),
      fit_text(interval(m$lower, m$upper), width))
  })
}
