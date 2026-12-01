# correlate and pwcorr, modelled on Stata.

correlation_columns <- function(data, selected) {
  positions <- report_columns(data, selected, group_rows(data))
  numeric <- vapply(positions, function(i) {
    column_class(data[[i]]) %in% c("numeric", "logical")
  }, TRUE)
  # as Stata does, string variables are left out
  positions <- positions[numeric]
  if (!length(positions)) stop("no numeric variables", call. = FALSE)
  x <- do.call(cbind, lapply(positions, function(i) {
    as.numeric(unclass(data[[i]]))
  }))
  colnames(x) <- names(data)[positions]
  x
}

# the lower triangle in long form
triangle <- function(names, ...) {
  k <- length(names)
  at <- which(lower.tri(matrix(0, k, k), diag = TRUE), arr.ind = TRUE)
  at <- at[order(at[, 1], at[, 2]), , drop = FALSE]
  values <- lapply(list(...), function(m) m[at])
  data.frame(row = names[at[, 1]], column = names[at[, 2]], values)
}

correlate <- function(data, ..., covariance = FALSE) {
  check_data(data)
  check_flags(list(covariance = covariance))
  all <- correlation_columns(data, select_columns(data, ...))
  result <- by_group(data, function(rows) {
    x <- all[rows, , drop = FALSE]
    x <- x[rowSums(is.na(x)) == 0, , drop = FALSE]
    k <- ncol(x)
    v <- if (nrow(x) > 1L) stats::cov(x) else matrix(NA_real_, k, k)
    if (!covariance) {
      scale <- sqrt(diag(v))
      v <- v / outer(scale, scale)
      diag(v)[which(scale > 0)] <- 1
      v[!is.finite(v)] <- NA
    }
    dimnames(v) <- list(colnames(all), colnames(all))
    list(table = triangle(colnames(all), value = v), matrix = v, n = nrow(x))
  })
  new_report("mstats_correlate",
             list(table = result$table,
                  n = vapply(result$reports, `[[`, numeric(1) + 0L, "n"),
                  covariance = covariance), result$reports)
}

pwcorr <- function(data, ..., obs = FALSE, sig = FALSE, bonferroni = FALSE,
                   sidak = FALSE, star = NULL, print = NULL) {
  check_data(data)
  check_flags(list(obs = obs, sig = sig, bonferroni = bonferroni,
                   sidak = sidak))
  if (bonferroni && sidak) {
    stop("choose either 'bonferroni' or 'sidak'", call. = FALSE)
  }
  for (limit in list(star, print)) {
    if (!is.null(limit) && (!is.numeric(limit) || length(limit) != 1L)) {
      stop("'star' and 'print' take a significance level", call. = FALSE)
    }
  }
  all <- correlation_columns(data, select_columns(data, ...))
  k <- ncol(all)
  comparisons <- max(1, k * (k - 1) / 2)
  result <- by_group(data, function(rows) {
    x <- all[rows, , drop = FALSE]
    r <- p <- n <- matrix(NA_real_, k, k)
    for (i in seq_len(k)) {
      for (j in seq_len(i)) {
        both <- !is.na(x[, i]) & !is.na(x[, j])
        m <- sum(both)
        a <- x[both, i]
        b <- x[both, j]
        n[i, j] <- m
        if (m < 2L || stats::sd(a) == 0 || stats::sd(b) == 0) next
        r[i, j] <- if (i == j) 1 else stats::cor(a, b)
        if (i != j && m > 2L) {
          one <- 2 * stats::pt(-abs(r[i, j]) * sqrt(m - 2) /
                                 sqrt(max(0, 1 - r[i, j]^2)), m - 2)
          if (bonferroni) one <- min(1, comparisons * one)
          if (sidak) one <- min(1, -expm1(comparisons * log1p(-one)))
          p[i, j] <- one
        }
      }
    }
    list(table = triangle(colnames(all), value = r, p = p, obs = n),
         n = nrow(x))
  })
  new_report("mstats_pwcorr",
             list(table = result$table, obs = obs, sig = sig, star = star,
                  print = print), result$reports)
}

correlation_lines <- function(table, cells, width) {
  names <- unique(table$row)
  k <- length(names)
  per <- length(cells(table[1, ]))
  columns <- lapply(seq_len(k), function(j) {
    body <- unlist(lapply(seq_len(k), function(i) {
      hit <- table[table$row == names[i] & table$column == names[j], ]
      if (nrow(hit)) cells(hit) else rep("", per)
    }))
    c(abbreviate_name(names[j], 8L), body)
  })
  stub <- c("", as.vector(rbind(abbreviate_name(names, 8L),
                                matrix("", per - 1L, k))))
  table_lines(c(list(stub), columns), width, left = integer(),
              rules = seq_len(k - 1L) * per * (per > 1L))
}

print.mstats_correlate <- function(x, ...) {
  print_report(x, function(report, width) {
    cells <- function(hit) {
      if (x$covariance) format_values(hit$value) else {
        format_fixed(hit$value, 4)
      }
    }
    c(paste0("(obs=", report$n, ")"),
      correlation_lines(report$table, cells, width))
  })
}

print.mstats_pwcorr <- function(x, ...) {
  print_report(x, function(report, width) {
    cells <- function(hit) {
      hidden <- !is.null(x$print) && !is.na(hit$p) && hit$p > x$print
      starred <- !is.null(x$star) && !is.na(hit$p) && hit$p <= x$star
      c(if (hidden) "" else {
        paste0(format_fixed(hit$value, 4), if (starred) "*" else "")
      },
      if (x$sig) {
        if (hidden || is.na(hit$p)) "" else format_fixed(hit$p, 4)
      },
      if (x$obs) if (hidden) "" else format_values(hit$obs))
    }
    correlation_lines(report$table, cells, width)
  })
}
