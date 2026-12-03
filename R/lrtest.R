# lrtest: likelihood-ratio test of nested models, modelled on Stata's `lrtest`.
#
# Both fits must come from maximum-likelihood commands on the same
# observations. The model with fewer estimated parameters is taken as the
# restricted one.

lrtest <- function(fit1, fit2) {
  check_fit(fit1)
  check_fit(fit2)
  labels <- c(deparse(substitute(fit1)), deparse(substitute(fit2)))
  fits <- list(fit1, fit2)
  for (f in fits) {
    if (is.null(f$stats$ll)) {
      stop("`lrtest` needs models fitted by maximum likelihood, not ",
           f$command, call. = FALSE)
    }
    if (!is.null(f$stats$clusters)) {
      stop("`lrtest` is not valid with clustered standard errors",
           call. = FALSE)
    }
  }
  if (!identical(fit1$stats$n, fit2$stats$n)) {
    stop("the models were fitted to different numbers of observations",
         call. = FALSE)
  }
  rows <- lapply(fits, function(f) f$model$rows)
  if (all(lengths(rows) > 0L) && !identical(sort(rows[[1]]), sort(rows[[2]]))) {
    stop("the models were fitted to different observations", call. = FALSE)
  }
  k <- vapply(fits, model_rank, numeric(1))
  if (k[1] == k[2]) {
    stop("the models have the same number of parameters", call. = FALSE)
  }
  full <- if (k[1] > k[2]) 1L else 2L
  small <- 3L - full
  chi2 <- 2 * (fits[[full]]$stats$ll - fits[[small]]$stats$ll)
  df <- k[full] - k[small]
  if (chi2 < -1e-8) {
    stop("the restricted model has the higher likelihood; check that the ",
         "models are nested and fitted to the same data", call. = FALSE)
  }
  chi2 <- max(chi2, 0)
  new_report("mstats_lrtest",
             list(table = data.frame(chi2 = chi2, df = df,
                                     p = stats::pchisq(chi2, df, lower.tail = FALSE)),
                  full = labels[full], restricted = labels[small],
                  ll = c(full = fits[[full]]$stats$ll,
                         restricted = fits[[small]]$stats$ll)),
             list())
}

print.mstats_lrtest <- function(x, ...) {
  t <- x$table
  cat("Likelihood-ratio test",
      paste0("LR chi2(", t$df, ") = ", format_fixed(t$chi2, 2)),
      paste0("Prob > chi2 = ", format_fixed(t$p, 4)),
      paste0("Assumption: ", x$restricted, " nested within ", x$full),
      sep = "\n")
  invisible(x)
}
