# ranksum and signrank, modelled on Stata, with exact permutation p-values.

# Distribution of the sum of `size` values drawn from `scores` (whole numbers):
# probability of each total, found by dynamic programming.
subset_distribution <- function(scores, size) {
  scores <- sort(scores)
  top <- sum(utils::tail(scores, size))
  # ways[k + 1, s + 1]: ways to draw k values with total s, scaled to avoid
  # overflow
  ways <- matrix(0, size + 1L, top + 1L)
  ways[1, 1] <- 1
  for (score in scores) {
    for (k in rev(seq_len(size))) {
      if (score <= top) {
        keep <- seq_len(top + 1L - score)
        ways[k + 1L, keep + score] <- ways[k + 1L, keep + score] + ways[k, keep]
      }
    }
    biggest <- max(ways)
    if (biggest > 1e250) ways <- ways / biggest
  }
  counts <- ways[size + 1L, ]
  counts / sum(counts)
}

# distribution of the total when each score is included with probability 1/2
sign_distribution <- function(scores) {
  p <- 1
  for (score in scores) {
    p <- (c(p, numeric(score)) + c(numeric(score), p)) / 2
  }
  p
}

exact_limit <- 200L

ranksum_report <- function(values, groups, names, exact) {
  w <- c(values[groups$first], values[groups$second])
  n1 <- length(groups$first)
  n2 <- length(groups$second)
  n <- n1 + n2
  ranks <- rank(w)
  observed <- sum(ranks[seq_len(n1)])
  expected <- n1 * (n + 1) / 2
  unadjusted <- n1 * n2 * (n + 1) / 12
  # the same quantity as the sum of squares form, without cancellation error
  adjusted <- n1 * n2 / (n * (n - 1)) * sum((ranks - (n + 1) / 2)^2)
  z <- divide(observed - expected, sqrt(adjusted))
  p_exact <- NA_real_
  if (isTRUE(exact) || (is.null(exact) && n <= exact_limit)) {
    scores <- round(2 * ranks)
    probability <- subset_distribution(scores, n1)
    totals <- (seq_along(probability) - 1) / 2
    far <- abs(totals - expected) >= abs(observed - expected) - 1e-8
    p_exact <- min(1, sum(probability[far]))
  }
  table <- data.frame(group = c(names, "Combined"), obs = c(n1, n2, n),
                      rank_sum = c(observed, sum(ranks) - observed,
                                   sum(ranks)),
                      expected = c(expected, n2 * (n + 1) / 2,
                                   n * (n + 1) / 2))
  list(table = table,
       stats = data.frame(
         var_unadjusted = unadjusted, var_ties = adjusted - unadjusted,
         var_adjusted = adjusted, z = z, p = 2 * stats::pnorm(-abs(z)),
         p_exact = p_exact,
         porder = (observed - n1 * (n1 + 1) / 2) / (n1 * n2)))
}

ranksum <- function(data, x, by, exact = NULL) {
  check_data(data)
  if (!is.null(exact)) check_flags(list(exact = exact))
  first <- numeric_column(data, rlang::enquo(x), "x")
  by_at <- epi_column(data, rlang::enquo(by), "by")
  result <- by_group(data, function(rows) {
    rows <- rows[!is.na(first$values[rows])]
    groups <- two_groups(data, by_at, rows)
    ranksum_report(first$values, groups, groups$names, exact)
  })
  new_report("mstats_ranksum",
             list(table = result$table,
                  stats = collect_stats(result$reports)), result$reports)
}

signrank_report <- function(d, exact) {
  n <- length(d)
  # Round away noise so that equal differences are recognised as ties
  d <- signif(d, 14)
  ranks <- rank(abs(d))
  positive <- d > 0
  negative <- d < 0
  zero <- d == 0
  total <- sum(ranks[!zero])
  expected <- total / 2
  observed <- sum(ranks[positive])
  unadjusted <- n * (n + 1) * (2 * n + 1) / 24
  zeros <- sum(zero)
  zero_part <- -zeros * (zeros + 1) * (2 * zeros + 1) / 24
  adjusted <- sum(ranks[!zero]^2) / 4
  z <- divide(observed - expected, sqrt(adjusted))
  p_exact <- NA_real_
  if (any(!zero) &&
      (isTRUE(exact) || (is.null(exact) && n <= exact_limit))) {
    scores <- round(2 * ranks[!zero])
    probability <- sign_distribution(scores)
    totals <- (seq_along(probability) - 1) / 2
    far <- abs(totals - expected) >= abs(observed - expected) - 1e-8
    p_exact <- min(1, sum(probability[far]))
  }
  table <- data.frame(
    sign = c("Positive", "Negative", "Zero", "All"),
    obs = c(sum(positive), sum(negative), zeros, n),
    rank_sum = c(observed, sum(ranks[negative]), sum(ranks[zero]),
                 sum(ranks)),
    expected = c(expected, expected, sum(ranks[zero]), sum(ranks)))
  list(table = table,
       stats = data.frame(
         var_unadjusted = unadjusted,
         var_ties = adjusted - unadjusted - zero_part, var_zeros = zero_part,
         var_adjusted = adjusted, z = z, p = 2 * stats::pnorm(-abs(z)),
         p_exact = p_exact))
}

signrank <- function(data, x, y = NULL, mu = 0, exact = NULL) {
  check_data(data)
  if (!is.null(exact)) check_flags(list(exact = exact))
  first <- numeric_column(data, rlang::enquo(x), "x")
  second <- if (!rlang::quo_is_null(rlang::enquo(y))) {
    numeric_column(data, rlang::enquo(y), "y")$values
  } else {
    check_numbers(mu)
    rep(mu, nrow(data))
  }
  difference <- first$values - second
  result <- by_group(data, function(rows) {
    d <- difference[rows]
    signrank_report(d[!is.na(d)], exact)
  })
  new_report("mstats_ranksum",
             list(table = result$table,
                  stats = collect_stats(result$reports)), result$reports)
}

print.mstats_ranksum <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    s <- report$stats
    first <- if (!is.null(t$group)) t$group else t$sign
    columns <- list(c(if (!is.null(t$group)) "Group" else "Sign", first),
                    c("Obs", format_values(t$obs)),
                    c("Rank sum", format_values(t$rank_sum)),
                    c("Expected", format_values(t$expected)))
    lines <- c(
      paste("Unadjusted variance  ", format_fixed(s$var_unadjusted, 2)),
      paste("Adjustment for ties  ", format_fixed(s$var_ties, 2)),
      if (!is.null(s$var_zeros)) {
        paste("Adjustment for zeros ", format_fixed(s$var_zeros, 2))
      },
      paste("Adjusted variance    ", format_fixed(s$var_adjusted, 2)),
      paste("z =", format_fixed(s$z, 3)),
      paste("Prob > |z| =", format_fixed(s$p, 4)),
      if (!is.na(s$p_exact)) paste("Exact prob =", format_fixed(s$p_exact, 4)))
    c(table_lines(columns, width, left = integer()),
      unlist(lapply(lines, fit_text, width = width)))
  })
}
