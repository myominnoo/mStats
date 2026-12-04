# Shared by the estimation commands: the model data, the maximum-likelihood
# engine, variance estimators and the fitted object.

# A formula given directly, or built from bare names: outcome, then predictors.
model_formula <- function(expressions, env) {
  if (!length(expressions)) stop("give a model: outcome and predictors",
                                 call. = FALSE)
  named <- names(expressions)[nzchar(names(expressions))]
  if (length(named)) {
    stop("unknown argument '", named[1], "'", call. = FALSE)
  }
  first <- expressions[[1]]
  # a formula held in a variable
  if (length(expressions) == 1L && is.symbol(first)) {
    held <- get0(as.character(first), envir = env)
    if (inherits(held, "formula")) {
      first <- held
      env <- environment(held)
    }
  }
  if (rlang::is_call(first, "~") || inherits(first, "formula")) {
    if (length(expressions) > 1L) {
      stop("give either a formula or variable names", call. = FALSE)
    }
    if (length(first) != 3L) stop("the formula needs an outcome",
                                  call. = FALSE)
    if (!inherits(first, "formula")) {
      first <- stats::as.formula(first, env = env)
    }
    return(first)
  }
  right <- if (length(expressions) == 1L) 1 else {
    Reduce(function(a, b) call("+", a, b), expressions[-1])
  }
  stats::as.formula(call("~", first, right), env = env)
}

# haven labels are dropped: a labelled number is a number unless wrapped in
# factor(), as in Stata
plain_column <- function(v) {
  if (inherits(v, c("haven_labelled", "labelled"))) {
    v <- as.vector(unclass(v))
  }
  attr(v, "label") <- NULL
  attr(v, "labels") <- NULL
  attr(v, "format.stata") <- NULL
  v
}

plain_frame <- function(data, names) {
  frame <- lapply(names, function(name) plain_column(data[[name]]))
  names(frame) <- names
  structure(frame, class = "data.frame",
            row.names = .set_row_names(nrow(data)))
}

# Everything a fit needs, with incomplete rows removed. `extra` holds numeric or
# grouping vectors (one value per row) that must also be present.
model_data <- function(data, formula, extra = list(), constant = TRUE) {
  check_data(data)
  if (inherits(data, "grouped_df")) {
    stop("model commands do not take grouped data; fit each group separately",
         call. = FALSE)
  }
  if (!constant) formula <- stats::update(formula, . ~ . - 1)
  used <- all.vars(formula)
  if ("." %in% used) stop("'.' is not supported in formulas", call. = FALSE)
  used <- used[used %in% names(data) |
                 !vapply(used, exists, TRUE, envir = environment(formula))]
  missing <- setdiff(used, names(data))
  if (length(missing)) {
    stop("variable '", missing[1], "' is not in the data", call. = FALSE)
  }
  frame <- plain_frame(data, used)
  keep <- rep(TRUE, nrow(data))
  for (v in c(frame, extra)) keep <- keep & !is.na(v)
  # a zero frequency weight means the row is absent
  if (!is.null(extra$weight)) keep <- keep & !extra$weight %in% 0
  complete <- frame[keep, , drop = FALSE]
  if (!nrow(complete)) stop("no observations", call. = FALSE)
  mf <- stats::model.frame(formula, complete, na.action = stats::na.pass,
                           drop.unused.levels = TRUE)
  rows <- which(keep)
  # transformations such as log() can create further missing values
  finite <- stats::complete.cases(mf)
  mf <- mf[finite, , drop = FALSE]
  rows <- rows[finite]
  if (!length(rows)) stop("no observations", call. = FALSE)
  terms <- attr(mf, "terms")
  x <- stats::model.matrix(terms, mf)
  y <- stats::model.response(mf)
  w <- if (is.null(extra$weight)) rep(1, length(rows)) else extra$weight[rows]
  if (any(!is.finite(x))) stop("predictors must be finite", call. = FALSE)
  list(formula = formula, terms = terms, x = x, y = y, w = w, rows = rows,
       assign = attr(x, "assign"),
       xlevels = stats::.getXlevels(terms, mf),
       contrasts = attr(x, "contrasts"), data = data[used],
       extra = lapply(extra, function(v) v[rows]))
}

# columns that are not collinear with earlier ones
independent_columns <- function(x, w) {
  if (!ncol(x)) return(integer())
  # the constant comes first so that it is never the column dropped
  decomposition <- qr(x * sqrt(w), tol = 1e-11)
  sort(decomposition$pivot[seq_len(decomposition$rank)])
}

drop_collinear <- function(m) {
  keep <- independent_columns(m$x, m$w)
  m$omitted <- colnames(m$x)[setdiff(seq_len(ncol(m$x)), keep)]
  m$x <- m$x[, keep, drop = FALSE]
  m$assign <- m$assign[keep]
  m
}

weight_argument <- function(data, quo) {
  check_data(data)
  if (!length(some_columns(data, quo))) return(NULL)
  weight_values(data, quo)
}

analytic_weight_argument <- function(data, quo) {
  check_data(data)
  position <- some_columns(data, quo)
  if (!length(position)) return(NULL)
  if (length(position) > 1L) {
    stop("'weight' must name one variable", call. = FALSE)
  }
  value <- plain_column(data[[position]])
  if (!is.numeric(value) || is.complex(value) ||
      any(!is.finite(value[!is.na(value)])) ||
      any(value < 0, na.rm = TRUE) || any(value == 0, na.rm = TRUE)) {
    stop("'weight' must contain positive finite analytic weights",
         call. = FALSE)
  }
  as.numeric(value)
}

column_argument <- function(data, quo, name) {
  check_data(data)
  if (is.null(quo)) return(NULL)
  position <- some_columns(data, quo)
  if (!length(position)) return(NULL)
  if (length(position) > 1L) {
    stop("'", name, "' must name one variable", call. = FALSE)
  }
  plain_column(data[[position]])
}

vce_type <- function(vce, cluster) {
  if (!is.character(vce) || length(vce) != 1L ||
      !vce %in% c("default", "robust")) {
    stop("'vce' must be \"default\" or \"robust\"", call. = FALSE)
  }
  if (!is.null(cluster)) "cluster" else vce
}

# sandwich estimator; `scores` has one row per observation
sandwich_vcov <- function(bread, scores, w, cluster, small,
                          weight_type = "frequency") {
  if (is.null(cluster)) {
    meat_scores <- if (weight_type == "analytic") scores * w else {
      scores * sqrt(w)
    }
    meat <- crossprod(meat_scores)
    groups <- NULL
    n <- if (weight_type == "analytic") length(w) else sum(w)
    factor <- if (is.null(small)) n / (n - 1) else n / (n - small)
  } else {
    sums <- rowsum(scores * w, as.character(cluster))
    meat <- crossprod(sums)
    groups <- nrow(sums)
    if (groups < 2L) stop("need at least two clusters", call. = FALSE)
    factor <- groups / (groups - 1)
    if (!is.null(small)) factor <- factor * (sum(w) - 1) / (sum(w) - small)
  }
  v <- factor * bread %*% meat %*% bread
  dimnames(v) <- dimnames(bread)
  list(vcov = v, clusters = groups)
}

# inverse of a symmetric positive matrix, scaled for numerical stability
scaled_inverse <- function(m) {
  d <- sqrt(pmax(abs(diag(m)), .Machine$double.xmin))
  inverse <- tryCatch(solve(m / outer(d, d), tol = 1e-15),
                      error = function(e) NULL)
  if (is.null(inverse)) return(NULL)
  inverse / outer(d, d)
}

# Newton-Raphson maximum likelihood.
#   loglik(theta)  one value per observation
#   score(theta)   observations by parameters
#   scale          typical size of the variable behind each parameter, which
#                  sets the step of the numerical Hessian
# `hessian`, when given, returns the information matrix (minus the Hessian of
# the weighted log likelihood) analytically; otherwise it is found from
# differences of the gradient.
ml_fit <- function(start, loglik, score, w, scale, iterate = 200L,
                   hessian = NULL) {
  theta <- start
  p <- length(theta)
  objective <- function(t) {
    value <- sum(w * loglik(t))
    if (is.finite(value)) value else -Inf
  }
  gradient <- function(t) colSums(w * score(t))
  # Differences of the analytic gradient. The quicker two-point form guides the
  # steps; the five-point form gives the reported variance.
  information <- function(t, precise = FALSE) {
    if (!is.null(hessian)) return(hessian(t))
    h <- (if (precise) 1e-4 else 1e-5) / pmax(scale, 1e-8)
    m <- matrix(0, p, p)
    for (j in seq_len(p)) {
      step <- replace(numeric(p), j, h[j])
      m[, j] <- if (precise) {
        (gradient(t + 2 * step) - 8 * gradient(t + step) +
           8 * gradient(t - step) - gradient(t - 2 * step)) / (12 * h[j])
      } else {
        (gradient(t - step) - gradient(t + step)) / (2 * h[j])
      }
    }
    (m + t(m)) / 2
  }
  value <- objective(theta)
  if (!is.finite(value)) stop("cannot start the likelihood", call. = FALSE)
  converged <- p == 0L
  iterations <- 0L
  while (!converged && iterations < iterate) {
    iterations <- iterations + 1L
    g <- gradient(theta)
    info <- information(theta)
    ridge <- 0
    repeat {
      inverse <- scaled_inverse(info + diag(ridge * (abs(diag(info)) + 1), p))
      step <- if (!is.null(inverse)) drop(inverse %*% g)
      if (!is.null(step) && sum(step * g) >= 0) break
      ridge <- max(1e-6, ridge * 10)
      if (ridge > 1e12) stop("the likelihood could not be maximised",
                             call. = FALSE)
    }
    gain <- sum(step * g)
    size <- 1
    repeat {
      proposal <- theta + size * step
      new <- objective(proposal)
      if (new >= value - 1e-12 * abs(value) || size < 1e-10) break
      size <- size / 2
    }
    if (new >= value - 1e-12 * abs(value)) {
      theta <- proposal
      value <- new
    }
    converged <- ridge == 0 && (gain < 1e-11 || size < 1e-10 && gain < 1e-6)
  }
  vcov <- if (p) {
    scaled_inverse(information(theta, precise = TRUE))
  } else matrix(0, 0, 0)
  if (is.null(vcov)) {
    stop("the variance matrix is singular; check for perfect prediction or ",
         "collinear variables", call. = FALSE)
  }
  dimnames(vcov) <- list(names(start), names(start))
  if (!converged || any(diag(vcov) < 0) ||
      any(sqrt(abs(diag(vcov))) * pmax(scale, 1e-8) > 1e3)) {
    warning("estimates may not have converged: check for perfect prediction",
            call. = FALSE)
  }
  list(coefficients = theta, vcov = vcov, loglik = value,
       iterations = iterations, converged = converged)
}

column_scale <- function(x) {
  if (!ncol(x)) return(numeric())
  apply(abs(x), 2, max)
}

# Wald chi-squared that the chosen coefficients are all zero
wald_chi2 <- function(b, v, which) {
  if (!length(which)) return(list(chi2 = NA_real_, df = 0L))
  inverse <- scaled_inverse(v[which, which, drop = FALSE])
  if (is.null(inverse)) return(list(chi2 = NA_real_, df = length(which)))
  list(chi2 = drop(b[which] %*% inverse %*% b[which]), df = length(which))
}

# one row per coefficient; `df` finite gives t statistics
coefficient_table <- function(b, v, df, level, eform = FALSE,
                              omitted = character(), equation = NULL) {
  se <- sqrt(diag(v))
  statistic <- b / se
  p <- 2 * stats::pt(-abs(statistic), df)
  half <- stats::qt(1 - (1 - level / 100) / 2, df) * se
  table <- data.frame(term = names(b), estimate = unname(b), se = unname(se),
                      statistic = unname(statistic), p = unname(p),
                      lower = unname(b - half), upper = unname(b + half))
  if (eform) {
    table$se <- exp(table$estimate) * table$se
    for (name in c("estimate", "lower", "upper")) {
      table[[name]] <- exp(table[[name]])
    }
  }
  if (length(omitted)) {
    table <- rbind(table, data.frame(
      term = omitted, estimate = NA_real_, se = NA_real_,
      statistic = NA_real_, p = NA_real_, lower = NA_real_, upper = NA_real_))
  }
  rownames(table) <- NULL
  table
}

new_fit <- function(command, title, model, estimates, table, stats, df, level,
                    eform = FALSE, heading = "Coefficient", ...) {
  fields <- list(
    table = table, stats = stats, command = command, title = title,
    coefficients = estimates$coefficients, vcov = estimates$vcov, df = df,
    level = level, eform = eform, heading = heading, model = model, ...)
  structure(fields, class = c("mstats_fit", "mstats_report"))
}

coef.mstats_fit <- function(object, ...) object$coefficients

vcov.mstats_fit <- function(object, ...) object$vcov

nobs.mstats_fit <- function(object, ...) object$stats$n

logLik.mstats_fit <- function(object, ...) {
  structure(object$stats$ll, df = length(object$coefficients),
            nobs = object$stats$n, class = "logLik")
}

fit_header <- function(x, width) {
  s <- x$stats
  number <- function(label, value, digits = NULL) {
    if (is.null(value) || all(is.na(value))) return(NULL)
    text <- if (is.null(digits)) format_values(value) else {
      format_fixed(value, digits)
    }
    paste(label, "=", text)
  }
  lines <- c(
    x$title,
    number("Number of obs", s[["n"]]),
    number("Number of clusters", s[["clusters"]]),
    if (!is.null(s[["f"]])) {
      c(number(paste0("F(", s[["df_model"]], ", ", s[["df_residual"]], ")"), s[["f"]], 2),
        number("Prob > F", s[["p"]], 4))
    },
    if (!is.null(s[["chi2"]])) {
      c(number(paste0(s[["test"]], " chi2(", s[["df_model"]], ")"), s[["chi2"]], 2),
        number("Prob > chi2", s[["p"]], 4))
    },
    if (x$command != "regress") number("Log likelihood", s[["ll"]]),
    number("Pseudo R2", s[["r2_pseudo"]], 4),
    number("R-squared", s[["r2"]], 4),
    number("Adj R-squared", s[["r2_adjusted"]], 4),
    number("Root MSE", s[["root_mse"]]),
    number("Residual df", s[["df_deviance"]]),
    number("Deviance", s[["deviance"]]),
    number("Pearson", s[["pearson"]]),
    number("Scale parameter", s[["dispersion"]]),
    number("AIC", s[["aic"]]),
    number("BIC", s[["bic"]]))
  unlist(lapply(lines, fit_text, width = width))
}

print.mstats_fit <- function(x, ...) {
  width <- getOption("width")
  t <- x$table
  blank <- function(values, text) ifelse(is.na(values), "", text)
  term <- t$term
  estimate <- ifelse(is.na(t$estimate), "(omitted)",
                     format_values(t$estimate))
  lines <- fit_header(x, width)
  if (!is.null(x$anova)) {
    a <- x$anova
    lines <- c(lines, table_lines(list(
      c("Source", a$source), c("SS", format_values(a$ss)),
      c("df", format_values(a$df)), c("MS", format_values(a$ms))), width,
      left = integer()))
  }
  columns <- list(
    c("Term", term),
    c(x$heading, estimate),
    c("Std. err.", blank(t$se, format_values(t$se))),
    c(if (is.finite(x$df)) "t" else "z",
      blank(t$statistic, format_fixed(t$statistic, 2))),
    c("P>|.|", blank(t$p, format_fixed(t$p, 3))),
    c(paste0("[", x$level, "% CI"),
      blank(t$lower, format_values(t$lower))),
    c("]", blank(t$upper, format_values(t$upper))))
  lines <- c(lines, table_lines(columns, width, left = integer()),
             unlist(lapply(x$notes, fit_text, width = width)))
  cat(lines, sep = "\n")
  invisible(x)
}
