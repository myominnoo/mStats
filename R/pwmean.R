# Equal-variance pairwise comparisons of group means, modelled on Stata pwmean.

pwmean <- function(data, outcome, ..., mcompare = "noadjust", level = 95) {
  check_data(data)
  z_value(level)
  methods <- c("noadjust", "bonferroni", "sidak", "tukey", "scheffe")
  if (!is.character(mcompare) || length(mcompare) != 1L || is.na(mcompare) ||
      !mcompare %in% methods) {
    stop("'mcompare' must be one of: ", paste(methods, collapse = ", "),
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
    pairs <- utils::combn(seq_len(k), 2L)
    first <- pairs[1, ]
    second <- pairs[2, ]
    estimate <- means[second] - means[first]
    se <- sqrt(mse * (1 / n[first] + 1 / n[second]))
    statistic <- estimate / se
    raw_p <- 2 * stats::pt(-abs(statistic), df = df)
    comparisons <- length(raw_p)
    p <- switch(mcompare,
      noadjust = raw_p,
      bonferroni = pmin(1, raw_p * comparisons),
      sidak = 1 - (1 - raw_p)^comparisons,
      tukey = stats::ptukey(abs(statistic) * sqrt(2), nmeans = k,
                            df = df, lower.tail = FALSE),
      scheffe = stats::pf(statistic^2 / (k - 1), df1 = k - 1, df2 = df,
                          lower.tail = FALSE)
    )
    alpha <- 1 - level / 100
    critical <- switch(mcompare,
      noadjust = stats::qt(1 - alpha / 2, df),
      bonferroni = stats::qt(1 - alpha / (2 * comparisons), df),
      sidak = stats::qt((1 + (1 - alpha)^(1 / comparisons)) / 2, df),
      tukey = stats::qtukey(1 - alpha, nmeans = k, df = df) / sqrt(2),
      scheffe = sqrt((k - 1) * stats::qf(1 - alpha, k - 1, df))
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
                  mcompare = mcompare, level = level), result$reports)
}

print.mstats_pwmean <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    lines <- c(paste("Pairwise means [", x$mcompare, "]", sep = ""),
               table_lines(list(c("Contrast", t$contrast),
                                c("Difference", format_values(t$estimate)),
                                c("Std. err.", format_values(t$se)),
                                c("t", format_values(t$statistic)),
                                c("p", format_values(t$p)),
                                c("Lower", format_values(t$lower)),
                                c("Upper", format_values(t$upper))), width))
    lines
  })
  invisible(x)
}
