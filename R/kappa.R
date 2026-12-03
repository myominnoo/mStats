# kap: modelled on Stata's `kap` for two raters, with optional agreement
# weights ("w", "w2" or a matrix, as kapwgt defines).

kap <- function(data, rater1, rater2, wgt = NULL, weight = NULL,
                absolute = FALSE, tab = FALSE) {
  check_data(data)
  check_flags(list(absolute = absolute, tab = tab))
  a <- some_columns(data, rlang::enquo(rater1))
  b <- some_columns(data, rlang::enquo(rater2))
  if (length(a) != 1L || length(b) != 1L) {
    stop("`kap` needs two rater variables", call. = FALSE)
  }
  f <- weight_values(data, rlang::enquo(weight))
  x <- as.numeric(unclass(data[[a]]))
  y <- as.numeric(unclass(data[[b]]))
  keep <- !is.na(x) & !is.na(y) & !is.na(f) & f > 0
  x <- x[keep]
  y <- y[keep]
  f <- f[keep]
  if (!length(x)) stop("no observations", call. = FALSE)
  # categories: values either rater used; with `absolute`, every whole number
  # between the smallest and largest, so weights reflect the rating scale
  values <- sort(unique(c(x, y)))
  if (absolute) {
    if (any(values != round(values))) {
      stop("'absolute' needs whole-number ratings", call. = FALSE)
    }
    values <- seq(min(values), max(values))
  }
  k <- length(values)
  counts <- matrix(0, k, k)
  index <- cbind(match(x, values), match(y, values))
  for (i in seq_along(f)) {
    counts[index[i, 1], index[i, 2]] <- counts[index[i, 1], index[i, 2]] + f[i]
  }
  w <- kappa_weights(wgt, k, values, absolute)
  n <- sum(counts)
  p <- counts / n
  row <- rowSums(p)
  col <- colSums(p)
  observed <- sum(w * p)
  expected <- sum(w * outer(row, col))
  kappa <- (observed - expected) / (1 - expected)
  # standard error under the null hypothesis (Fleiss, Cohen and Everitt 1969)
  row_bar <- drop(w %*% col)
  col_bar <- drop(row %*% w)
  inner <- sum(outer(row, col) * (w - outer(row_bar, col_bar, "+"))^2) -
    expected^2
  se <- sqrt(inner) / ((1 - expected) * sqrt(n))
  z <- kappa / se
  stats <- data.frame(n = n, agreement = observed, expected = expected,
                      kappa = kappa, se = se, z = z,
                      p = stats::pnorm(z, lower.tail = FALSE))
  dimnames(counts) <- list(format_values(values), format_values(values))
  new_report("mstats_kap",
             list(stats = stats, counts = counts,
                  weights = if (!is.null(wgt)) w, tab = tab,
                  raters = names(data)[c(a, b)]),
             list())
}

kappa_weights <- function(wgt, k, values, absolute) {
  if (is.null(wgt)) return(diag(k))
  if (is.matrix(wgt)) {
    if (!identical(dim(wgt), c(k, k))) {
      stop("'wgt' must be a ", k, " x ", k, " matrix", call. = FALSE)
    }
    if (any(diag(wgt) != 1) || any(wgt < 0 | wgt > 1) ||
        !isSymmetric(unname(wgt))) {
      stop("'wgt' must be symmetric, between 0 and 1, with 1s on the diagonal",
           call. = FALSE)
    }
    return(unname(wgt))
  }
  wgt <- match.arg(wgt, c("w", "w2"))
  if (k < 2L) return(matrix(1, 1, 1))
  # distances in category positions, or in rating values with `absolute`
  position <- if (absolute) values else seq_len(k)
  distance <- abs(outer(position, position, "-")) / (max(position) - min(position))
  if (wgt == "w") 1 - distance else 1 - distance^2
}

print.mstats_kap <- function(x, ...) {
  s <- x$stats
  width <- getOption("width")
  if (x$tab) {
    counts <- x$counts
    columns <- c(list(c(x$raters[1], rownames(counts), "Total")),
                 lapply(seq_len(ncol(counts)), function(j) {
                   c(colnames(counts)[j], format_values(c(counts[, j], sum(counts[, j]))))
                 }),
                 list(c("Total", format_values(c(rowSums(counts), sum(counts))))))
    cat(table_lines(columns, width, rules = nrow(counts) + 1L), sep = "\n")
    cat("\n")
  }
  if (!is.null(x$weights)) {
    cat("Ratings weighted by:\n")
    cat(apply(x$weights, 1, function(r) {
      paste(formatC(r, format = "f", digits = 4), collapse = " ")
    }), sep = "\n")
    cat("\n")
  }
  percent <- function(v) paste0(formatC(100 * v, format = "f", digits = 2), "%")
  columns <- list(c("Agreement", percent(s$agreement)),
                  c("Expected agreement", percent(s$expected)),
                  c("Kappa", formatC(s$kappa, format = "f", digits = 4)),
                  c("Std. err.", formatC(s$se, format = "f", digits = 4)),
                  c("Z", formatC(s$z, format = "f", digits = 2)),
                  c("Prob>Z", formatC(s$p, format = "f", digits = 4)))
  cells <- vapply(columns, function(c) {
    w <- max(nchar(c))
    formatC(c, width = w)
  }, character(2))
  cat(paste(cells[1, ], collapse = "  "), paste(cells[2, ], collapse = "  "),
      sep = "\n")
  invisible(x)
}
