# Specification and heteroskedasticity tests: Stata's linktest, estat ovtest
# and estat hettest.

linear_prediction <- function(fit) {
  x <- fit$model$x
  b <- fit$coefficients[colnames(x)]
  b[is.na(b)] <- 0
  drop(x %*% b)
}

response_name <- function(fit) {
  name <- deparse(fit$model$terms[[2L]])
  if (length(name) != 1L || !nzchar(name)) "y" else name
}

linktest <- function(fit) {
  require_command(fit, c("regress", "logit", "logistic", "poisson_reg",
                         "nbreg"), "linktest")
  hat <- linear_prediction(fit)
  outcome <- response_name(fit)
  data <- data.frame(fit$model$y, hat, hat^2)
  names(data) <- c(outcome, "_hat", "_hatsq")
  w <- fit$model$w
  formula <- stats::as.formula(paste0("`", outcome, "` ~ `_hat` + `_hatsq`"))
  command <- if (fit$command == "logistic") "logit" else fit$command
  refit <- if (all(w == 1)) {
    do.call(command, list(data, formula))
  } else {
    data$`_w` <- w
    do.call(command, list(data, formula, weight = quote(`_w`)))
  }
  clean <- function(x) gsub("`", "", x, fixed = TRUE)
  refit$table$term <- clean(refit$table$term)
  names(refit$coefficients) <- clean(names(refit$coefficients))
  dimnames(refit$vcov) <- lapply(dimnames(refit$vcov), clean)
  refit$title <- paste("Link test:", refit$title)
  refit
}

estat_ovtest <- function(fit) {
  require_command(fit, "regress", "estat_ovtest")
  x <- fit$model$x
  y <- fit$model$y
  w <- fit$model$w
  hat <- linear_prediction(fit)
  # powers of the fitted values, rescaled to [0, 1] for numerical stability;
  # with the original regressors the span, and so the test, is unchanged
  scaled <- (hat - min(hat)) / (max(hat) - min(hat))
  base <- stats::lm.wfit(x, y, w)
  extended <- stats::lm.wfit(cbind(x, scaled^2, scaled^3, scaled^4), y, w)
  rss0 <- sum(w * base$residuals^2)
  rss1 <- sum(w * extended$residuals^2)
  df1 <- extended$rank - base$rank
  df2 <- sum(w) - extended$rank
  f <- ((rss0 - rss1) / df1) / (rss1 / df2)
  stats <- data.frame(f = f, df1 = df1, df2 = df2,
                      p = stats::pf(f, df1, df2, lower.tail = FALSE))
  new_report("mstats_ovtest", list(stats = stats, outcome = response_name(fit)),
             list())
}

print.mstats_ovtest <- function(x, ...) {
  s <- x$stats
  cat("Ramsey RESET test for omitted variables",
      paste("Omitted: Powers of fitted values of", x$outcome),
      "H0: Model has no omitted variables", "",
      sprintf("F(%d, %s) = %s", as.integer(s$df1), format_values(s$df2),
              formatC(s$f, format = "f", digits = 2)),
      sprintf("Prob > F = %s", formatC(s$p, format = "f", digits = 4)),
      sep = "\n")
  invisible(x)
}

estat_hettest <- function(fit, ..., rhs = FALSE,
                          mtest = c("none", "bonferroni", "holm", "sidak")) {
  require_command(fit, "regress", "estat_hettest")
  check_flags(list(rhs = rhs))
  mtest <- match.arg(mtest)
  w <- fit$model$w
  x <- fit$model$x
  hat <- linear_prediction(fit)
  e <- fit$model$y - hat
  extra <- list(...)
  if (rhs) {
    keep <- colnames(x) != "(Intercept)" & !colnames(x) %in% fit$model$omitted
    z <- x[, keep, drop = FALSE]
  } else {
    z <- matrix(hat, ncol = 1, dimnames = list(NULL, "fitted values"))
  }
  if (length(extra)) {
    more <- do.call(cbind, lapply(extra, as.numeric))
    if (nrow(more) != length(e)) {
      stop("extra variables must have one value per estimation observation",
           call. = FALSE)
    }
    colnames(more) <- if (is.null(names(extra))) {
      paste0("v", seq_len(ncol(more)))
    } else names(extra)
    z <- if (rhs) cbind(z, more) else more
  }
  # Breusch-Pagan/Cook-Weisberg score test under normal errors:
  # half the explained sum of squares of e^2 / sigma^2 regressed on z
  score <- function(z) {
    g <- e^2 / (sum(w * e^2) / sum(w))
    design <- cbind(1, z)
    fitted <- stats::lm.wfit(design, g, w)$fitted.values
    chi2 <- sum(w * (fitted - stats::weighted.mean(g, w))^2) / 2
    df <- qr(design)$rank - 1L
    c(chi2 = chi2, df = df, p = stats::pchisq(chi2, df, lower.tail = FALSE))
  }
  overall <- score(z)
  table <- NULL
  if (mtest != "none" || (rhs && ncol(z) > 1L)) {
    each <- t(vapply(seq_len(ncol(z)), function(j) score(z[, j, drop = FALSE]),
                     numeric(3)))
    p <- each[, "p"]
    k <- length(p)
    adjusted <- switch(mtest,
      none = p,
      bonferroni = pmin(1, k * p),
      holm = stats::p.adjust(p, "holm"),
      sidak = 1 - (1 - p)^k)
    table <- data.frame(variable = colnames(z), chi2 = each[, "chi2"],
                        df = each[, "df"], p = adjusted,
                        stringsAsFactors = FALSE)
  }
  stats <- data.frame(chi2 = overall[["chi2"]], df = overall[["df"]],
                      p = overall[["p"]])
  new_report("mstats_hettest",
             list(stats = stats, table = table, mtest = mtest,
                  variables = if (rhs || length(extra)) colnames(z) else
                    paste("Fitted values of", response_name(fit))),
             list())
}

print.mstats_hettest <- function(x, ...) {
  s <- x$stats
  cat("Breusch-Pagan/Cook-Weisberg test for heteroskedasticity",
      "Assumption: Normal error terms", sep = "\n")
  if (is.null(x$table)) {
    cat(paste("Variable:", paste(x$variables, collapse = " ")), "\n", sep = "")
  }
  cat("H0: Constant variance\n\n")
  if (!is.null(x$table)) {
    t <- x$table
    star <- if (x$mtest == "none") "" else "*"
    columns <- list(c("Variable", t$variable, "Simultaneous"),
                    c("chi2", formatC(c(t$chi2, s$chi2), format = "f", digits = 2)),
                    c("df", c(t$df, s$df)),
                    c("p", paste0(formatC(c(t$p, s$p), format = "f", digits = 4),
                                  c(rep(star, nrow(t)), ""))))
    cat(table_lines(columns, getOption("width"), rules = nrow(t) + 1L),
        sep = "\n")
    if (nzchar(star)) {
      label <- c(bonferroni = "Bonferroni", holm = "Holm", sidak = "Sidak")
      cat("* ", label[[x$mtest]], "-adjusted p-values\n", sep = "")
    }
  } else {
    cat(sprintf("chi2(%d) = %s\n", as.integer(s$df),
                formatC(s$chi2, format = "f", digits = 2)),
        sprintf("Prob > chi2 = %s\n", formatC(s$p, format = "f", digits = 4)),
        sep = "")
  }
  invisible(x)
}
