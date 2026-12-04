# Paired-category symmetry and marginal-homogeneity tests.

symmetry <- function(data, before, after) {
  check_data(data)
  before_pos <- tidyselect::eval_select(rlang::enquo(before), data)
  after_pos <- tidyselect::eval_select(rlang::enquo(after), data)
  if (length(before_pos) != 1L || length(after_pos) != 1L) {
    stop("`before` and `after` must each select exactly one column",
         call. = FALSE)
  }
  before_value <- data[[before_pos]]
  after_value <- data[[after_pos]]
  if (!(is.factor(before_value) || is.character(before_value) ||
        is.numeric(before_value) || is.logical(before_value)) ||
      !(is.factor(after_value) || is.character(after_value) ||
        is.numeric(after_value) || is.logical(after_value))) {
    stop("`before` and `after` must be discrete values", call. = FALSE)
  }
  complete <- !is.na(before_value) & !is.na(after_value)
  if (!any(complete)) stop("no complete matched pairs remain", call. = FALSE)

  before_text <- as.character(before_value[complete])
  after_text <- as.character(after_value[complete])
  categories <- if (is.factor(before_value) || is.factor(after_value)) {
    levels_all <- unique(c(levels(before_value), levels(after_value)))
    levels_all[levels_all %in% c(before_text, after_text)]
  } else if (is.numeric(before_value) && is.numeric(after_value)) {
    as.character(sort(unique(c(before_value[complete], after_value[complete]))))
  } else {
    sort(unique(c(before_text, after_text)))
  }
  tab <- table(factor(before_text, levels = categories),
               factor(after_text, levels = categories))
  storage.mode(tab) <- "numeric"
  k <- nrow(tab)
  if (k < 2L) stop("at least two observed categories are required",
                   call. = FALSE)

  pair <- which(upper.tri(tab), arr.ind = TRUE)
  pair_total <- tab[pair] + tab[cbind(pair[, 2], pair[, 1])]
  pair_difference <- tab[pair] - tab[cbind(pair[, 2], pair[, 1])]
  informative <- pair_total > 0
  bowker <- sum(pair_difference[informative]^2 / pair_total[informative])
  bowker_df <- sum(informative)

  d <- rowSums(tab) - colSums(tab)
  v <- matrix(0, nrow = k, ncol = k)
  for (i in seq_len(k)) {
    v[i, i] <- rowSums(tab)[i] + colSums(tab)[i] - 2 * tab[i, i]
    for (j in seq_len(k)) {
      if (i != j) v[i, j] <- -(tab[i, j] + tab[j, i])
    }
  }
  marginal <- symmetry_quadratic(d[-k], v[-k, -k, drop = FALSE])
  tests <- data.frame(
    test = c("Symmetry (asymptotic)", "Marginal homogeneity (Stuart-Maxwell)"),
    chi2 = c(bowker, marginal$statistic),
    df = c(bowker_df, marginal$df),
    p = c(symmetry_chisq_p(bowker, bowker_df),
          symmetry_chisq_p(marginal$statistic, marginal$df)),
    stringsAsFactors = FALSE
  )
  structure(
    list(table = tests, stats = data.frame(
      pairs = sum(complete), excluded = sum(!complete), categories = k,
      stringsAsFactors = FALSE
    ), contingency = tab, call = match.call()),
    class = c("mstats_symmetry", "mstats_report")
  )
}

symmetry_quadratic <- function(difference, covariance) {
  decomposition <- eigen(covariance, symmetric = TRUE)
  tolerance <- max(1, max(abs(decomposition$values))) *
    sqrt(.Machine$double.eps)
  keep <- decomposition$values > tolerance
  degrees <- sum(keep)
  statistic <- if (degrees) {
    projection <- crossprod(decomposition$vectors[, keep, drop = FALSE],
                            difference)
    sum(as.numeric(projection)^2 / decomposition$values[keep])
  } else 0
  list(statistic = statistic, df = degrees)
}

symmetry_chisq_p <- function(statistic, df) {
  if (df == 0L) NA_real_ else stats::pchisq(statistic, df, lower.tail = FALSE)
}

print.mstats_symmetry <- function(x, ...) {
  cat("Symmetry and marginal homogeneity tests\n")
  cat("Matched pairs = ", format_values(x$stats$pairs),
      "; excluded = ", format_values(x$stats$excluded), "\n", sep = "")
  tab <- x$contingency
  cat("\nPaired-category table\n")
  cat(table_lines(c(list(c("Before \\ After", rownames(tab))),
                    lapply(seq_len(ncol(tab)), function(j) {
                      c(colnames(tab)[j], format_values(tab[, j]))
                    }),
                    list(c("Total", format_values(rowSums(tab))))),
                  getOption("width")), sep = "\n")
  t <- x$table
  cat("\nTests\n")
  cat(table_lines(list(c("Test", t$test),
                       c("chi2", format_values(t$chi2)),
                       c("df", format_values(t$df)),
                       c("Prob > chi2", format_values(t$p))),
                  getOption("width")), sep = "\n")
  invisible(x)
}
