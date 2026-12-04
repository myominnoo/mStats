# Equal-variance pairwise comparisons of group means, modelled on Stata pwmean.

pwmean <- function(data, outcome, ..., mcompare = "noadjust", level = 95,
                   control = NULL, display = "cieffects", sort = FALSE) {
  check_data(data)
  z_value(level)
  methods <- c("noadjust", "bonferroni", "sidak", "tukey", "scheffe",
               "snk", "duncan", "dunnett")
  if (!is.character(mcompare) || length(mcompare) != 1L || is.na(mcompare) ||
      !mcompare %in% methods) {
    stop("'mcompare' must be one of: ", paste(methods, collapse = ", "),
         call. = FALSE)
  }
  if (!is.null(control) && (length(control) != 1L || is.na(control))) {
    stop("'control' must be one non-missing group label", call. = FALSE)
  }
  if (!is.null(control) && mcompare != "dunnett") {
    stop("'control' is only used with mcompare = 'dunnett'", call. = FALSE)
  }
  displays <- c("cieffects", "pveffects", "effects", "cimeans", "groups")
  if (!is.character(display) || length(display) != 1L || is.na(display) ||
      !display %in% displays) {
    stop("'display' must be one of: ", paste(displays, collapse = ", "),
         call. = FALSE)
  }
  check_flags(list(sort = sort))
  if (display == "groups" && mcompare == "dunnett") {
    stop("'groups' requires comparisons among every pair of means",
         call. = FALSE)
  }
  if (mcompare == "dunnett" && !requireNamespace("mvtnorm", quietly = TRUE)) {
    stop("mcompare = 'dunnett' requires the optional 'mvtnorm' package",
         call. = FALSE)
  }
  y_pos <- some_columns(data, rlang::enquo(outcome))
  if (length(y_pos) != 1L) stop("name one outcome variable", call. = FALSE)
  over_pos <- select_columns(data, ...)
  grouped <- group_rows(data)
  if (!length(over_pos)) stop("select at least one comparison variable",
                              call. = FALSE)
  over_pos <- setdiff(over_pos, match(names(grouped$keys), names(data)))
  if (!length(over_pos)) stop("select at least one comparison variable",
                              call. = FALSE)
  if (y_pos %in% over_pos) stop("the outcome cannot also be a comparison variable",
                                call. = FALSE)
  y <- data[[y_pos]]
  if (!(is.numeric(y) && !is.complex(y)) ||
      any(!is.finite(y[!is.na(y)]))) {
    stop("the outcome must contain finite numeric values", call. = FALSE)
  }
  if (any(vapply(over_pos, function(i) {
    is.numeric(data[[i]]) && any(!is.finite(data[[i]][!is.na(data[[i]])]))
  }, logical(1)))) {
    stop("comparison variables cannot contain infinite values", call. = FALSE)
  }

  one_group <- function(rows) {
    valid <- !is.na(y[rows]) & stats::complete.cases(data[rows, over_pos,
                                                          drop = FALSE])
    rows <- rows[valid]
    if (!length(rows)) {
      stop("each analysis group needs at least two comparison levels",
           call. = FALSE)
    }
    keys <- data[rows, over_pos, drop = FALSE]
    id <- interaction(keys, drop = TRUE, lex.order = TRUE, sep = "\034")
    members <- split(rows, id, drop = TRUE)
    labels <- vapply(members, function(m) {
      first <- m[1]
      paste(vapply(over_pos, function(j) {
        paste(names(data)[j], value_label_text(data[[j]], data[[j]][first]),
              sep = " = ")
      }, character(1)), collapse = ", ")
    }, character(1))
    k <- length(members)
    n <- vapply(members, length, integer(1))
    means <- vapply(members, function(m) mean(y[m]), numeric(1))
    N <- sum(n)
    df <- N - k
    if (k < 2L || df <= 0) {
      stop("each analysis group needs at least two levels and positive residual degrees of freedom",
           call. = FALSE)
    }
    rss <- sum(vapply(seq_along(members), function(j) {
      sum((y[members[[j]]] - means[j])^2)
    }, numeric(1)))
    mse <- rss / df
    if (mcompare == "dunnett") {
      if (length(over_pos) != 1L) {
        stop("Dunnett comparisons require exactly one comparison variable",
             call. = FALSE)
      }
      control_index <- if (is.null(control)) 1L else {
        raw_levels <- vapply(members, function(m) {
          value_label_text(data[[over_pos]], data[[over_pos]][m[1]])
        }, character(1))
        which(labels == as.character(control) |
                raw_levels == as.character(control))
      }
      if (length(control_index) != 1L) {
        stop("'control' must match exactly one displayed group label",
             call. = FALSE)
      }
      first <- rep(control_index, k - 1L)
      second <- setdiff(seq_len(k), control_index)
    } else {
      pairs <- utils::combn(seq_len(k), 2L)
      first <- pairs[1, ]
      second <- pairs[2, ]
    }
    estimate <- means[second] - means[first]
    se <- sqrt(mse * (1 / n[first] + 1 / n[second]))
    statistic <- estimate / se
    raw_p <- 2 * stats::pt(-abs(statistic), df = df)
    comparisons <- length(raw_p)
    rank <- rank(means, ties.method = "first")
    span <- abs(rank[second] - rank[first]) + 1L
    p <- switch(mcompare,
      noadjust = raw_p,
      bonferroni = pmin(1, raw_p * comparisons),
      sidak = 1 - (1 - raw_p)^comparisons,
      tukey = stats::ptukey(abs(statistic) * sqrt(2), nmeans = k,
                            df = df, lower.tail = FALSE),
      scheffe = stats::pf(statistic^2 / (k - 1), df1 = k - 1, df2 = df,
                          lower.tail = FALSE),
      snk = stats::ptukey(abs(statistic) * sqrt(2), nmeans = span, df = df,
                          lower.tail = FALSE),
      duncan = 1 - (1 - stats::ptukey(abs(statistic) * sqrt(2),
                                      nmeans = span, df = df,
                                      lower.tail = FALSE))^(1 / (span - 1)),
      dunnett = dunnett_p(statistic, first, second, n, df)
    )
    alpha <- 1 - level / 100
    critical <- switch(mcompare,
      noadjust = stats::qt(1 - alpha / 2, df),
      bonferroni = stats::qt(1 - alpha / (2 * comparisons), df),
      sidak = stats::qt((1 + (1 - alpha)^(1 / comparisons)) / 2, df),
      tukey = stats::qtukey(1 - alpha, nmeans = k, df = df) / sqrt(2),
      scheffe = sqrt((k - 1) * stats::qf(1 - alpha, k - 1, df)),
      snk = stats::qtukey(1 - alpha, nmeans = span, df = df) / sqrt(2),
      duncan = stats::qtukey(1 - (1 - alpha)^(span - 1),
                              nmeans = span, df = df) / sqrt(2),
      dunnett = dunnett_critical(first, second, n, df, alpha)
    )
    tab <- data.frame(
      contrast = paste(labels[second], "vs", labels[first]),
      mean1 = means[first], mean2 = means[second], estimate = estimate,
      se = se, df = df, statistic = statistic, p = p,
      lower = estimate - critical * se, upper = estimate + critical * se,
      mcompare = mcompare, stringsAsFactors = FALSE
    )
    mean_tab <- data.frame(level = labels, obs = n, mean = means,
                           se = sqrt(mse / n),
                           lower = means - stats::qt(1 - alpha / 2, df) *
                             sqrt(mse / n),
                           upper = means + stats::qt(1 - alpha / 2, df) *
                             sqrt(mse / n), stringsAsFactors = FALSE)
    if (display == "groups") {
      mean_tab$groups <- compact_letters(k, first, second, p, alpha, means)
    }
    if (isTRUE(sort)) {
      if (display %in% c("cimeans", "groups")) {
        order_means <- order(mean_tab$mean)
        mean_tab <- mean_tab[order_means, , drop = FALSE]
      } else {
        order_pairs <- order(tab$estimate)
        tab <- tab[order_pairs, , drop = FALSE]
      }
    }
    list(table = tab, means = mean_tab,
         stats = data.frame(observations = N, levels = k, df = df,
                            mse = mse, comparisons = comparisons))
  }

  result <- by_group(data, one_group)
  means <- if (length(result$reports)) bind_groups(
    lapply(result$reports, `[[`, "means"), grouped$keys
  ) else data.frame()
  stats <- if (length(result$reports)) do.call(
    rbind, lapply(result$reports, `[[`, "stats")
  ) else data.frame(observations = integer(), levels = integer(),
                    df = integer(), mse = numeric(), comparisons = integer())
  new_report("mstats_pwmean",
             list(table = result$table, means = means, stats = stats,
                  mcompare = mcompare, level = level, display = display,
                  sort = sort), result$reports)
}

compact_letters <- function(k, first, second, p, alpha, means) {
  adjacent <- lapply(seq_len(k), function(i) integer())
  keep <- p >= alpha
  for (j in which(keep)) {
    a <- first[j]
    b <- second[j]
    adjacent[[a]] <- c(adjacent[[a]], b)
    adjacent[[b]] <- c(adjacent[[b]], a)
  }
  cliques <- list()
  walk <- function(r, pset, xset) {
    if (!length(pset) && !length(xset)) {
      cliques[[length(cliques) + 1L]] <<- r
      return(invisible())
    }
    while (length(pset)) {
      v <- pset[1]
      walk(c(r, v), intersect(pset, adjacent[[v]]),
           intersect(xset, adjacent[[v]]))
      pset <- pset[-1]
      xset <- union(xset, v)
    }
    invisible()
  }
  walk(integer(), seq_len(k), integer())
  first_mean <- vapply(cliques, function(z) min(means[z]), numeric(1))
  cliques <- cliques[order(first_mean)]
  letter <- function(i) {
    alphabet <- LETTERS
    out <- ""
    while (i > 0L) {
      digit <- (i - 1L) %% length(alphabet) + 1L
      out <- paste0(alphabet[digit], out)
      i <- (i - 1L) %/% length(alphabet)
    }
    out
  }
  codes <- rep("", k)
  for (i in seq_along(cliques)) {
    codes[cliques[[i]]] <- paste0(codes[cliques[[i]]], letter(i))
  }
  codes
}

dunnett_correlation <- function(first, second, n) {
  treatment <- n[second]
  control <- n[first[1]]
  cov <- control^-1
  se <- sqrt(1 / control + 1 / treatment)
  out <- matrix(cov, length(second), length(second)) / outer(se, se)
  diag(out) <- 1
  out
}

dunnett_probability <- function(bound, first = NULL, second = NULL, n = NULL,
                                df, corr = NULL) {
  if (is.null(corr)) corr <- dunnett_correlation(first, second, n)
  k <- if (is.null(second)) nrow(corr) else length(second)
  mvtnorm::pmvt(lower = rep(-bound, k), upper = rep(bound, k), df = df,
                corr = corr, algorithm = mvtnorm::GenzBretz(maxpts = 200000,
                                                             abseps = 1e-8),
                seed = 104729)
}

dunnett_p <- function(statistic, first, second, n, df) {
  vapply(abs(statistic), function(x) {
    1 - as.numeric(dunnett_probability(x, first, second, n, df))
  }, numeric(1))
}

dunnett_critical <- function(first, second, n, df, alpha) {
  stats::uniroot(function(x) {
    as.numeric(dunnett_probability(x, first, second, n, df)) - (1 - alpha)
  }, c(0, 12), tol = 1e-7)$root
}

dunnett_covariance_correlation <- function(v) {
  se <- sqrt(diag(v))
  v / outer(se, se)
}

dunnett_p_cov <- function(statistic, v, df) {
  corr <- dunnett_covariance_correlation(v)
  vapply(abs(statistic), function(x) {
    1 - as.numeric(mvtnorm::pmvt(
      lower = rep(-x, length(statistic)), upper = rep(x, length(statistic)),
      df = df, corr = corr,
      algorithm = mvtnorm::GenzBretz(maxpts = 200000, abseps = 1e-8),
      seed = 104729))
  }, numeric(1))
}

dunnett_critical_cov <- function(v, df, alpha) {
  corr <- dunnett_covariance_correlation(v)
  stats::uniroot(function(x) {
    as.numeric(mvtnorm::pmvt(
      lower = rep(-x, nrow(v)), upper = rep(x, nrow(v)), df = df,
      corr = corr,
      algorithm = mvtnorm::GenzBretz(maxpts = 200000, abseps = 1e-8),
      seed = 104729)) - (1 - alpha)
  }, c(0, 12), tol = 1e-7)$root
}

print.mstats_pwmean <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    title <- paste("Pairwise means [", x$mcompare, "]", sep = "")
    if (x$display %in% c("cimeans", "groups")) {
      m <- report$means
      fields <- list(c("Level", m$level), c("Mean", format_values(m$mean)),
                     c("Std. err.", format_values(m$se)))
      if (x$display == "groups") {
        fields <- c(fields, list(c("Groups", m$groups)))
      } else {
        fields <- c(fields, list(c("Lower", format_values(m$lower)),
                                 c("Upper", format_values(m$upper))))
      }
      lines <- c(title, table_lines(fields, width))
      if (x$display == "groups") {
        lines <- c(lines, "Means sharing a letter are not significantly different.")
      }
    } else {
      fields <- list(c("Contrast", t$contrast),
                     c("Difference", format_values(t$estimate)),
                     c("Std. err.", format_values(t$se)))
      if (x$display != "cieffects") {
        fields <- c(fields, list(c("t", format_values(t$statistic)),
                                 c("p", format_values(t$p))))
      }
      if (x$display != "pveffects") {
        fields <- c(fields, list(c("Lower", format_values(t$lower)),
                                 c("Upper", format_values(t$upper))))
      }
      lines <- c(title, table_lines(fields, width))
    }
    lines
  })
  invisible(x)
}
