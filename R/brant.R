# estat_brant: Brant's Wald test of the proportional-odds assumption.
#
# An ordered logit fits one set of slopes for every cutpoint. Brant's test
# fits the K - 1 binary logits "outcome above category j" and asks whether
# their slopes are equal, using the joint covariance of the separate fits
# (Brant 1990). A small p-value for a variable suggests its effect differs
# across the cutpoints.

estat_brant <- function(fit) {
  check_fit(fit)
  if (!identical(fit$command, "ologit")) {
    stop("`estat_brant` needs a model fitted by ologit()", call. = FALSE)
  }
  m <- fit$model
  outcome <- outcome_categories(m$y)
  y <- outcome$code
  k <- length(outcome$values)
  if (k < 3L) {
    stop("the outcome needs at least three categories", call. = FALSE)
  }
  x <- cbind("(Intercept)" = 1, m$x)
  keep <- !colnames(x) %in% fit$model$omitted
  x <- x[, keep, drop = FALSE]
  w <- m$w
  p <- ncol(x)
  slopes <- which(colnames(x) != "(Intercept)")
  cut_fit <- lapply(seq_len(k - 1L), function(j) {
    z <- as.numeric(y > j)
    g <- suppressWarnings(stats::glm.fit(x, z, weights = w,
                                         family = stats::binomial()))
    list(b = g$coefficients, pi = g$fitted.values)
  })
  bread <- lapply(cut_fit, function(f) {
    solve(crossprod(x * sqrt(w * f$pi * (1 - f$pi))))
  })
  joint <- matrix(0, (k - 1L) * p, (k - 1L) * p)
  for (a in seq_len(k - 1L)) {
    for (b in a:(k - 1L)) {
      # for a <= b: Cov(I(y > a), I(y > b)) = pi_b (1 - pi_a)
      weights <- w * cut_fit[[b]]$pi * (1 - cut_fit[[a]]$pi)
      block <- bread[[a]] %*% crossprod(x * weights, x) %*% bread[[b]]
      joint[(a - 1L) * p + seq_len(p), (b - 1L) * p + seq_len(p)] <- block
      joint[(b - 1L) * p + seq_len(p), (a - 1L) * p + seq_len(p)] <- t(block)
    }
  }
  beta <- unlist(lapply(cut_fit, `[[`, "b"))
  contrast <- function(columns) {
    rows <- lapply(seq_len(k - 2L), function(j) {
      d <- matrix(0, length(columns), (k - 1L) * p)
      for (i in seq_along(columns)) {
        d[i, (j - 1L) * p + columns[i]] <- 1
        d[i, j * p + columns[i]] <- -1
      }
      d
    })
    do.call(rbind, rows)
  }
  wald <- function(columns) {
    d <- contrast(columns)
    diff <- drop(d %*% beta)
    chi2 <- drop(crossprod(diff, solve(d %*% joint %*% t(d), diff)))
    c(chi2 = chi2, df = nrow(d),
      p = stats::pchisq(chi2, nrow(d), lower.tail = FALSE))
  }
  terms <- colnames(x)[slopes]
  table <- data.frame(
    variable = c("All", terms),
    do.call(rbind, c(list(wald(slopes)), lapply(slopes, wald))),
    row.names = NULL, stringsAsFactors = FALSE)
  new_report("mstats_brant",
             list(table = table, categories = k, n = nrow(x)), list())
}

print.mstats_brant <- function(x, ...) {
  t <- x$table
  width <- getOption("width")
  columns <- list(c("Variable", t$variable),
                  c("chi2", format_fixed(t$chi2, 2)),
                  c("P>chi2", format_fixed(t$p, 3)),
                  c("df", format_values(t$df)))
  cat("Brant test of parallel regression assumption",
      table_lines(columns, width, left = 1L),
      "A significant test statistic indicates that the parallel regression",
      "assumption is violated for that variable.", sep = "\n")
  invisible(x)
}
