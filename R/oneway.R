# oneway: one-way analysis of variance, modelled on Stata.

oneway_report <- function(y, group, rows, comparisons) {
  rows <- rows[!is.na(y[rows]) & group$code[rows] != group$missing_code]
  present <- present_codes(group, rows, FALSE)
  names <- category_names(group$value, group$label)[present]
  pieces <- lapply(present, function(g) y[rows][group$code[rows] == g])
  n <- lengths(pieces)
  means <- vapply(pieces, mean, numeric(1))
  total <- length(rows)
  k <- length(present)
  grand <- if (total) mean(y[rows]) else NA_real_
  between <- sum(n * (means - grand)^2)
  within <- sum(vapply(pieces, function(v) sum((v - mean(v))^2), numeric(1)))
  df <- c(k - 1, total - k)
  ms <- c(between, within) / df
  f <- if (k > 1L && total > k) ms[1] / ms[2] else NA_real_
  anova <- data.frame(
    source = c("Between groups", "Within groups", "Total"),
    ss = c(between, within, between + within), df = c(df, total - 1),
    ms = c(ms, (between + within) / (total - 1)), F = c(f, NA, NA),
    p = c(if (is.na(f)) NA_real_ else {
      stats::pf(f, df[1], df[2], lower.tail = FALSE)
    }, NA, NA))
  # Bartlett's test uses the groups with at least two observations
  usable <- n > 1L
  variances <- vapply(pieces[usable], stats::var, numeric(1))
  bartlett <- data.frame(chi2 = NA_real_, df = NA_real_, p = NA_real_)
  if (sum(usable) > 1L && all(variances > 0)) {
    nu <- n[usable] - 1
    pooled <- sum(nu * variances) / sum(nu)
    m <- sum(usable)
    chi2 <- (sum(nu) * log(pooled) - sum(nu * log(variances))) /
      (1 + (sum(1 / nu) - 1 / sum(nu)) / (3 * (m - 1)))
    bartlett <- data.frame(chi2 = chi2, df = m - 1,
                           p = stats::pchisq(chi2, m - 1, lower.tail = FALSE))
  }
  summary <- data.frame(
    group = c(names, "Total"),
    mean = c(means, grand),
    sd = c(vapply(pieces, sd_of, numeric(1)), sd_of(y[rows])),
    freq = c(n, total))
  pairs <- NULL
  if (length(comparisons) && k > 1L) {
    count <- k * (k - 1) / 2
    pairs <- do.call(rbind, lapply(seq_len(k)[-1], function(i) {
      do.call(rbind, lapply(seq_len(i - 1), function(j) {
        difference <- means[i] - means[j]
        t <- difference / sqrt(ms[2] * (1 / n[i] + 1 / n[j]))
        p <- 2 * stats::pt(-abs(t), df[2])
        do.call(rbind, lapply(comparisons, function(method) {
          adjusted <- switch(method,
            bonferroni = min(1, count * p),
            sidak = -expm1(count * log1p(-p)),
            scheffe = stats::pf(t^2 / (k - 1), k - 1, df[2],
                                lower.tail = FALSE))
          data.frame(method = method, row = names[i], column = names[j],
                     difference = difference, p = adjusted)
        }))
      }))
    }))
  }
  list(table = anova, bartlett = bartlett, summary = summary,
       comparisons = pairs)
}

oneway <- function(data, response, factor, tabulate = FALSE,
                   bonferroni = FALSE, scheffe = FALSE, sidak = FALSE) {
  check_data(data)
  flags <- list(tabulate = tabulate, bonferroni = bonferroni,
                scheffe = scheffe, sidak = sidak)
  check_flags(flags)
  y <- numeric_column(data, rlang::enquo(response), "response")
  at <- epi_column(data, rlang::enquo(factor), "factor")
  group <- categorise(data[[at]], names(data)[at], FALSE)
  comparisons <- names(which(unlist(flags[c("bonferroni", "scheffe",
                                            "sidak")])))
  result <- by_group(data, function(rows) {
    oneway_report(y$values, group, rows, comparisons)
  })
  pick <- function(name) {
    pieces <- lapply(result$reports, `[[`, name)
    if (length(pieces)) do.call(rbind, pieces)
  }
  new_report("mstats_oneway",
             list(table = result$table, bartlett = pick("bartlett"),
                  summary = pick("summary"),
                  comparisons = pick("comparisons"), tabulate = tabulate,
                  variables = c(y$name, names(data)[at])), result$reports)
}

print.mstats_oneway <- function(x, ...) {
  print_report(x, function(report, width) {
    lines <- character()
    if (x$tabulate) {
      s <- report$summary
      lines <- c(lines, fit_text(paste("Summary of", x$variables[1]), width),
                 table_lines(list(c(x$variables[2], s$group),
                                  c("Mean", format_values(s$mean)),
                                  c("Std. dev.", format_values(s$sd)),
                                  c("Freq.", format_values(s$freq))),
                             width, left = integer()))
    }
    a <- report$table
    blank <- function(v, text) ifelse(is.na(v), "", text)
    lines <- c(lines, "Analysis of variance", table_lines(list(
      c("Source", a$source), c("SS", format_values(a$ss)),
      c("df", format_values(a$df)), c("MS", format_values(a$ms)),
      c("F", blank(a$F, format_fixed(a$F, 2))),
      c("Prob > F", blank(a$p, format_fixed(a$p, 4)))), width,
      left = integer()))
    b <- report$bartlett
    if (!is.na(b$chi2)) {
      lines <- c(lines, fit_text(paste0(
        "Bartlett's equal-variances test: chi2(", b$df, ") = ",
        format_fixed(b$chi2, 4), "  Prob>chi2 = ", format_fixed(b$p, 3)),
        width))
    }
    pairs <- report$comparisons
    for (method in unique(pairs$method)) {
      p <- pairs[pairs$method == method, ]
      lines <- c(lines, fit_text(paste0(
        "Comparison of ", x$variables[1], " by ", x$variables[2], " (",
        method, "): row mean - column mean"), width),
        table_lines(list(c("Row", p$row), c("Column", p$column),
                         c("Difference", format_values(p$difference)),
                         c("P", format_fixed(p$p, 3))), width,
                    left = integer()))
    }
    lines
  })
}
