# After estimation: predict, test_parm, lincom and margins.

check_fit <- function(fit) {
  if (!inherits(fit, "mstats_fit")) {
    stop("`fit` must come from an mStats model command", call. = FALSE)
  }
}

# design matrix for new data, with rows kept when values are missing
design_matrix <- function(fit, data) {
  m <- fit$model
  terms <- stats::delete.response(m$terms)
  used <- intersect(all.vars(terms), names(data))
  absent <- setdiff(intersect(all.vars(terms), names(m$data)), names(data))
  if (length(absent)) {
    stop("variable '", absent[1], "' is not in the new data", call. = FALSE)
  }
  frame <- plain_frame(data, used)
  mf <- stats::model.frame(terms, frame, na.action = stats::na.pass,
                           xlev = m$xlevels)
  x <- stats::model.matrix(terms, mf, contrasts.arg = m$contrasts,
                           xlev = m$xlevels)
  x[, colnames(m$x), drop = FALSE]
}

# offset for new data: from the same exposure or offset variable
offset_for <- function(fit, data) {
  if (is.null(fit$model$offset) || all(fit$model$offset == 0)) {
    return(rep(0, nrow(data)))
  }
  source <- fit$model$offset_source
  if (!is.null(source) && source$name %in% names(data)) {
    values <- as.numeric(unclass(data[[source$name]]))
    return(if (source$log) log(values) else values)
  }
  if (nrow(data) == length(fit$model$offset)) return(fit$model$offset)
  stop("new data need the exposure or offset variable", call. = FALSE)
}

# probabilities of each outcome category for a design matrix
category_probabilities <- function(fit, x, b) {
  k <- length(fit$outcomes)
  if (fit$command %in% c("ologit", "oprobit")) {
    p <- ncol(x)
    eta <- drop(x %*% b[seq_len(p)]) + numeric(nrow(x))
    cumulative <- vapply(b[p + seq_len(k - 1L)], function(cut) {
      if (fit$command == "ologit") stats::plogis(cut - eta) else {
        stats::pnorm(cut - eta)
      }
    }, numeric(nrow(x)))
    cumulative <- cbind(0, matrix(cumulative, nrow(x)), 1)
    result <- cumulative[, -1, drop = FALSE] -
      cumulative[, -(k + 1L), drop = FALSE]
  } else {
    eta <- matrix(0, nrow(x), k)
    eta[, -fit$base] <- x %*% matrix(b, ncol(x), k - 1L)
    scaled <- exp(eta)
    result <- scaled / rowSums(scaled)
  }
  colnames(result) <- fit$outcomes
  result
}

# the prediction a margin averages: the mean, or one outcome's probability
mean_function <- function(fit, outcome) {
  if (fit$command %in% c("ologit", "oprobit", "mlogit")) {
    if (is.null(outcome)) {
      stop("choose an 'outcome': ", paste(fit$outcomes, collapse = ", "),
           call. = FALSE)
    }
    at <- match(as.character(outcome), fit$outcomes)
    if (is.na(at)) stop("unknown outcome", call. = FALSE)
    return(function(x, b, offset, trials) {
      category_probabilities(fit, x, b)[, at]
    })
  }
  if (fit$command == "clogit_reg") {
    stop("not available after conditional logistic regression", call. = FALSE)
  }
  inverse <- switch(fit$command,
    regress = identity,
    logit = , logistic = stats::plogis,
    poisson_reg = , tpoisson = , tnbreg = , nbreg = exp,
    glm_reg = fit$family$linkinv,
    stop("not available after ", fit$command, call. = FALSE))
  function(x, b, offset, trials) {
    trials * inverse(drop(x %*% b[seq_len(ncol(x))]) + offset)
  }
}

predict.mstats_fit <- function(object, newdata = NULL, type = NULL,
                               outcome = NULL, ...) {
  fit <- object
  extra <- list(...)
  if (length(extra)) stop("unknown argument to predict", call. = FALSE)
  categorical <- fit$command %in% c("ologit", "oprobit", "mlogit")
  default <- switch(fit$command, regress = "xb", logit = "pr",
                    logistic = "pr", ologit = "pr", oprobit = "pr", mlogit = "pr",
                    poisson_reg = "n", tpoisson = "n", tnbreg = "n",
                    nbreg = "n", glm_reg = "mu",
                    clogit_reg = "xb", stcox = "hr", streg = "time",
                    stintreg = "time", stintcox = "hr")
  if (is.null(type)) type <- default
  allowed <- switch(fit$command,
    regress = c("xb", "stdp", "stdf", "residuals", "rstandard", "rstudent",
                "leverage", "cooksd"),
    logit = , logistic = c("pr", "xb", "stdp", "pearson", "deviance",
                           "rstandard", "hat", "dx2", "ddeviance", "dbeta",
                           "number"),
    ologit = c("pr", "xb", "stdp"), oprobit = c("pr", "xb", "stdp"),
    mlogit = "pr",
    poisson_reg = c("n", "ir", "xb", "stdp", "pearson", "deviance"),
    tpoisson = c("n", "ir", "xb", "stdp"),
    tnbreg = c("n", "ir", "xb", "stdp"),
    nbreg = c("n", "ir", "xb", "stdp"),
    glm_reg = c("mu", "xb", "stdp", "pearson", "deviance"),
    clogit_reg = c("xb", "stdp"),
    stcox = c("hr", "xb", "stdp", "csnell", "mgale", "schoenfeld"),
    streg = c("time", "surv", "hr", "xb", "stdp"),
    stintreg = c("time", "xb"), stintcox = c("hr", "xb"))
  if (!type %in% allowed) {
    stop("'type' must be one of ", paste(allowed, collapse = ", "),
         call. = FALSE)
  }
  # residuals and influence: defined on the estimation sample only
  residual_types <- c("pearson", "deviance", "hat", "dx2", "ddeviance",
                      "dbeta", "number", "csnell", "mgale", "schoenfeld")
  if (type %in% residual_types ||
      (type == "rstandard" && fit$command != "regress")) {
    if (!is.null(newdata)) {
      stop("'", type, "' is for the estimation data", call. = FALSE)
    }
    n <- nrow(fit$model$data)
    if (type == "schoenfeld") return(schoenfeld_residuals(fit, n))
    return(predict_residuals(fit, type, n))
  }
  data <- if (is.null(newdata)) fit$model$data else newdata
  check_data(data)
  x <- design_matrix(fit, data)
  b <- fit$coefficients
  if (fit$command == "stintcox") {
    return(predict_stintcox(fit, x, type))
  }
  if (fit$command == "stintreg") {
    return(predict_stintreg(fit, data, type, x, b))
  }
  if (fit$command %in% c("stcox", "streg")) {
    return(predict_survival(fit, data, type, x, b))
  }
  if (categorical && type == "pr") {
    p <- category_probabilities(fit, x, b)
    if (is.null(outcome)) return(as.data.frame(p, optional = TRUE))
    at <- match(as.character(outcome), fit$outcomes)
    if (is.na(at)) stop("unknown outcome", call. = FALSE)
    return(unname(p[, at]))
  }
  p <- ncol(x)
  main <- seq_len(p)
  offset <- offset_for(fit, data)
  xb <- unname(drop(x %*% b[main]) + offset)
  if (type == "xb") return(xb)
  if (type %in% c("pr", "n", "mu")) {
    trials <- if (is.null(fit$trials) || all(fit$trials == 1)) 1 else {
      if (!is.null(newdata)) {
        stop("predicting binomial counts for new data is not supported",
             call. = FALSE)
      }
      replace(rep(NA_real_, nrow(data)), fit$model$rows, fit$trials)
    }
    return(unname(mean_function(fit, outcome)(x, b, offset, trials)))
  }
  if (type == "ir") return(unname(exp(drop(x %*% b[main]))))
  quadratic <- function(v) unname(rowSums((x %*% v) * x))
  variance <- quadratic(fit$vcov[main, main, drop = FALSE])
  if (type == "stdp") return(sqrt(variance))
  if (type == "stdf") return(sqrt(variance + fit$sigma^2))
  # the remaining quantities are defined for linear regression
  if (!is.null(newdata) && type != "residuals") {
    stop("'", type, "' is for the estimation data", call. = FALSE)
  }
  response <- all.vars(fit$model$terms)[1]
  if (!response %in% names(data)) {
    stop("residuals need the outcome variable", call. = FALSE)
  }
  y <- eval(fit$model$terms[[2]], plain_frame(data, intersect(
    all.vars(fit$model$terms[[2]]), names(data))))
  residual <- unname(y - xb)
  if (type == "residuals") return(residual)
  weight <- replace(rep(NA_real_, nrow(data)), fit$model$rows, fit$model$w)
  leverage <- quadratic(fit$bread)
  leverage[is.na(weight)] <- NA
  if (type == "leverage") return(leverage)
  residual[is.na(weight)] <- NA
  s <- fit$sigma
  standardised <- residual / (s * sqrt(1 - leverage))
  n <- sum(fit$model$w)
  switch(type,
    rstandard = standardised,
    rstudent = standardised *
      sqrt((n - p - 1) / (n - p - standardised^2)),
    cooksd = standardised^2 * leverage / ((1 - leverage) * p))
}

# linear expressions in the coefficients ---------------------------------------

# weights and constant of an expression such as "2 * wt - foreign + 1"
linear_form <- function(expression, names) {
  at <- function(values) {
    env <- list2env(as.list(stats::setNames(values, names)),
                    parent = baseenv())
    result <- tryCatch(eval(expression, env), error = function(e) {
      stop("cannot use '", paste(deparse(expression), collapse = ""),
           "': ", conditionMessage(e), ". Coefficient names are: ",
           paste(names, collapse = ", "), call. = FALSE)
    })
    if (!is.numeric(result) || length(result) != 1L) {
      stop("the expression must give one number", call. = FALSE)
    }
    result
  }
  k <- length(names)
  constant <- at(numeric(k))
  weights <- vapply(seq_len(k), function(j) {
    at(replace(numeric(k), j, 1)) - constant
  }, numeric(1))
  probe <- seq_len(k) / (k + 1) + 1
  if (!isTRUE(all.equal(at(probe), constant + sum(weights * probe)))) {
    stop("the expression is not linear in the coefficients", call. = FALSE)
  }
  list(weights = weights, constant = constant)
}

lincom <- function(fit, expression, eform = FALSE, level = 95) {
  check_fit(fit)
  check_flags(list(eform = eform))
  z_value(level)
  quoted <- rlang::enexpr(expression)
  if (rlang::quo_is_missing(rlang::enquo(expression))) {
    stop("'expression' is missing", call. = FALSE)
  }
  if (is.character(quoted)) quoted <- str2lang(quoted)
  b <- fit$coefficients
  form <- linear_form(quoted, names(b))
  value <- sum(form$weights * b) + form$constant
  se <- sqrt(drop(form$weights %*% fit$vcov %*% form$weights))
  table <- coefficient_table(
    stats::setNames(value, paste(deparse(quoted), collapse = "")),
    matrix(se^2), fit$df, level, eform)
  new_report("mstats_lincom",
             list(table = table, level = level, df = fit$df),
             list(list(title = "", table = table)))
}

print.mstats_lincom <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    table_lines(list(
      c("Combination", t$term), c("Estimate", format_values(t$estimate)),
      c("Std. err.", format_values(t$se)),
      c(if (is.finite(x$df)) "t" else "z", format_fixed(t$statistic, 2)),
      c("P>|.|", format_fixed(t$p, 3)),
      c(paste0("[", x$level, "% CI"), format_values(t$lower)),
      c("]", format_values(t$upper))), width, left = integer())
  })
}

# joint Wald test. Each argument is a coefficient name, a model term (all its
# coefficients) or an equality such as "x1 = x2".
test_parm <- function(fit, ...) {
  check_fit(fit)
  wanted <- unlist(list(...))
  if (!is.character(wanted) || !length(wanted)) {
    stop("give coefficient names or equalities as text", call. = FALSE)
  }
  b <- fit$coefficients
  names <- names(b)
  term_labels <- attr(fit$model$terms, "term.labels")
  constraints <- list()
  one <- function(j) {
    list(weights = replace(numeric(length(b)), j, 1), constant = 0)
  }
  for (item in wanted) {
    j <- match(item, names)
    if (!is.na(j)) {
      constraints <- c(constraints, list(one(j)))
      next
    }
    term <- match(item, term_labels)
    if (is.na(term)) {
      term <- match(paste0("factor(", item, ")"), term_labels)
    }
    if (!is.na(term)) {
      own <- colnames(fit$model$x)[fit$model$assign == term]
      # coefficients of several equations are named "outcome:column"
      hit <- which(names %in% own |
                     (fit$command == "mlogit" &
                        sub("^[^:]*:", "", names) %in% own))
      constraints <- c(constraints, lapply(hit, one))
      next
    }
    sides <- strsplit(item, "==?")[[1]]
    if (length(sides) > 2L) stop("cannot read '", item, "'", call. = FALSE)
    expression <- if (length(sides) == 2L) {
      call("-", str2lang(sides[1]), call("(", str2lang(sides[2])))
    } else str2lang(item)
    constraints <- c(constraints, list(linear_form(expression, names)))
  }
  r <- do.call(rbind, lapply(constraints, `[[`, "weights"))
  value <- drop(r %*% b) +
    vapply(constraints, `[[`, numeric(1), "constant")
  # leave out constraints that repeat others
  decomposition <- qr(t(r))
  keep <- sort(decomposition$pivot[seq_len(decomposition$rank)])
  if (!length(keep)) stop("nothing to test", call. = FALSE)
  r <- r[keep, , drop = FALSE]
  value <- value[keep]
  inverse <- scaled_inverse(r %*% fit$vcov %*% t(r))
  if (is.null(inverse)) stop("the test cannot be computed", call. = FALSE)
  chi2 <- drop(value %*% inverse %*% value)
  q <- length(keep)
  table <- if (is.finite(fit$df)) {
    f <- chi2 / q
    data.frame(F = f, df = q, df_residual = fit$df,
               p = stats::pf(f, q, fit$df, lower.tail = FALSE))
  } else {
    data.frame(chi2 = chi2, df = q,
               p = stats::pchisq(chi2, q, lower.tail = FALSE))
  }
  new_report("mstats_test", list(table = table, hypotheses = wanted),
             list(list(title = "", table = table)))
}

print.mstats_test <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    result <- if (!is.null(t$F)) {
      c(paste0("F(", t$df, ", ", t$df_residual, ") = ", format_fixed(t$F, 2)),
        paste("Prob > F =", format_fixed(t$p, 4)))
    } else {
      c(paste0("chi2(", t$df, ") = ", format_fixed(t$chi2, 2)),
        paste("Prob > chi2 =", format_fixed(t$p, 4)))
    }
    unlist(lapply(c(paste("Hypothesis:", x$hypotheses), result), fit_text,
                  width = width))
  })
}

# margins ----------------------------------------------------------------------

# derivative of the mean (or outcome probability) when the design matrix moves
# at rate `dx`, worked out analytically so that only the design is differenced
slope_function <- function(fit, outcome) {
  if (fit$command == "mlogit") {
    at <- match(as.character(outcome), fit$outcomes)
    return(function(x, dx, b, offset, trials) {
      p <- category_probabilities(fit, x, b)
      change <- matrix(0, nrow(x), length(fit$outcomes))
      change[, -fit$base] <- dx %*% matrix(b, ncol(x), ncol(change) - 1L)
      p[, at] * (change[, at] - rowSums(p * change))
    })
  }
  if (fit$command == "ologit") {
    at <- match(as.character(outcome), fit$outcomes)
    return(function(x, dx, b, offset, trials) {
      p <- ncol(x)
      eta <- drop(x %*% b[seq_len(p)]) + numeric(nrow(x))
      edges <- c(-Inf, b[p + seq_len(length(fit$outcomes) - 1L)], Inf)
      (stats::dlogis(edges[at] - eta) - stats::dlogis(edges[at + 1L] - eta)) *
        drop(dx %*% b[seq_len(p)])
    })
  }
  density <- switch(fit$command,
    regress = function(eta) rep(1, length(eta)),
    logit = , logistic = stats::dlogis,
    poisson_reg = , tpoisson = , tnbreg = , nbreg = exp,
    glm_reg = fit$family$mu_eta)
  function(x, dx, b, offset, trials) {
    main <- seq_len(ncol(x))
    trials * density(drop(x %*% b[main]) + offset) * drop(dx %*% b[main])
  }
}

margins <- function(fit, ..., dydx = NULL, at = NULL, atmeans = FALSE,
                    over = NULL, contrast = FALSE, outcome = NULL,
                    level = 95, asbalanced = FALSE) {
  check_fit(fit)
  check_flags(list(atmeans = atmeans, contrast = contrast,
                   asbalanced = asbalanced))
  z_value(level)
  predict_mean <- mean_function(fit, outcome)
  predict_slope <- slope_function(fit, outcome)
  m <- fit$model
  data <- plain_frame(m$data, names(m$data))[m$rows, , drop = FALSE]
  b <- fit$coefficients
  w <- m$w
  offset <- m$offset
  if (is.null(offset)) offset <- rep(0, nrow(data))
  trials <- if (is.null(fit$trials)) rep(1, nrow(data)) else fit$trials
  predictors <- all.vars(stats::delete.response(m$terms))
  variables <- vapply(rlang::exprs(...), function(e) {
    paste(deparse(e), collapse = "")
  }, "")
  unknown <- setdiff(c(variables, dydx, base::names(at)), predictors)
  if (length(unknown)) {
    stop("'", unknown[1], "' is not a predictor", call. = FALSE)
  }
  if (contrast && (!length(variables) || length(dydx))) {
    stop("'contrast' compares the margins of the variables named in ...",
         call. = FALSE)
  }
  if (!is.null(over)) {
    if (!is.character(over) || length(over) != 1L ||
        !over %in% base::names(m$data)) {
      stop("'over' must name one variable used in the model", call. = FALSE)
    }
    over_values <- plain_frame(m$data, base::names(m$data))[m$rows, over]
  }
  discrete <- function(name) {
    v <- data[[name]]
    is.factor(v) || is.character(v) || is.logical(v) ||
      any(grepl(paste0("factor(", name, ")"),
                attr(m$terms, "term.labels"), fixed = TRUE))
  }
  # one average prediction as a function of the coefficients
  average <- function(frame) {
    if (!atmeans) {
      reference <- frame
      reference_w <- w
      reference_offset <- offset
      reference_trials <- trials
      if (length(balance_vars)) {
        n_grid <- nrow(balance_grid)
        reference <- frame[rep(seq_len(nrow(frame)), each = n_grid),
                           , drop = FALSE]
        for (name in balance_vars) {
          original <- frame[[name]]
          value <- rep(balance_grid[[name]], times = nrow(frame))
          reference[[name]] <- if (is.factor(original)) {
            factor(value, levels = levels(original))
          } else value
        }
        reference_w <- rep(w / n_grid, each = n_grid)
        reference_offset <- rep(offset, each = n_grid)
        reference_trials <- rep(trials, each = n_grid)
      }
      x <- design_matrix(fit, reference)
      return(function(beta) {
        sum(reference_w * predict_mean(x, beta, reference_offset,
                                       reference_trials)) / sum(reference_w)
      })
    }
    categorical <- predictors[vapply(predictors, discrete, TRUE)]
    mean_of <- function(v) sum(w * v) / sum(w)
    if (!length(categorical)) {
      one <- frame[1, , drop = FALSE]
      for (name in predictors) one[[name]] <- mean_of(frame[[name]])
      x <- design_matrix(fit, one)
    } else if (all(attr(m$terms, "order") <= 1L)) {
      full <- design_matrix(fit, frame)
      x <- matrix(colSums(full * w) / sum(w), 1,
                  dimnames = list(NULL, colnames(full)))
    } else {
      stop("'atmeans' with both factors and interactions is not supported",
           call. = FALSE)
    }
    function(beta) predict_mean(x, beta, mean_of(offset), mean_of(trials))
  }
  settings <- if (length(at)) {
    expand.grid(at, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  }
  scenarios <- if (is.null(settings)) 1L else nrow(settings)
  estimates <- list()
  gradients <- list()
  labels <- character()
  keys <- character()
  key <- ""
  add <- function(label, f) {
    value <- f(b)
    gradient <- vapply(seq_along(b), function(j) {
      column <- (j - 1L) %% ncol(m$x) + 1L
      scale <- max(abs(m$x[, column]), 1)
      h <- 1e-5 / scale
      step <- replace(numeric(length(b)), j, h)
      (f(b + step) - f(b - step)) / (2 * h)
    }, numeric(1))
    estimates[[length(estimates) + 1L]] <<- value
    gradients[[length(gradients) + 1L]] <<- gradient
    labels[length(labels) + 1L] <<- label
    keys[length(keys) + 1L] <<- key
  }
  with_value <- function(frame, name, value) {
    original <- frame[[name]]
    frame[[name]] <- if (is.factor(original)) {
      factor(rep(value, nrow(frame)), levels = levels(original))
    } else rep(value, nrow(frame))
    frame
  }
  levels_of <- function(name) {
    v <- data[[name]]
    if (is.factor(v)) levels(droplevels(v)) else sort(unique(v))
  }
  balance_vars <- if (asbalanced) {
    setdiff(predictors[vapply(predictors, discrete, TRUE)],
            c(variables, base::names(at), over))
  } else character()
  balance_grid <- if (length(balance_vars)) {
    do.call(expand.grid, c(stats::setNames(lapply(balance_vars, levels_of),
                                          balance_vars),
                           list(KEEP.OUT.ATTRS = FALSE,
                                stringsAsFactors = FALSE)))
  } else NULL
  all_data <- data
  all_w <- w
  all_offset <- offset
  all_trials <- trials
  groups <- if (is.null(over)) list(NULL) else {
    as.list(sort(unique(over_values[!is.na(over_values)])))
  }
  for (group in groups) {
  prefix <- character()
  if (!is.null(group)) {
    selected <- !is.na(over_values) & over_values == group
    data <- all_data[selected, , drop = FALSE]
    w <- all_w[selected]
    offset <- all_offset[selected]
    trials <- all_trials[selected]
    prefix <- paste0(over, "=", format(group))
  }
  for (i in seq_len(scenarios)) {
    frame <- data
    suffix <- character()
    for (name in base::names(settings)) {
      frame <- with_value(frame, name, settings[[name]][i])
      suffix <- c(suffix, paste0(name, "=", format(settings[[name]][i])))
    }
    describe_at <- function(label) {
      paste(c(prefix, label[nzchar(label)], suffix), collapse = ", ")
    }
    if (length(dydx)) {
      for (name in dydx) {
        if (discrete(name)) {
          values <- levels_of(name)
          first <- average(with_value(frame, name, values[1]))
          for (value in values[-1]) {
            other <- average(with_value(frame, name, value))
            add(describe_at(paste0("d ", name, "=", value, " vs ",
                                   values[1])),
                local({
                  a <- other
                  z <- first
                  function(beta) a(beta) - z(beta)
                }))
          }
        } else {
          h <- 6e-6 * max(stats::sd(data[[name]]), abs(mean(data[[name]])),
                          1e-3)
          base_frame <- frame
          offsets <- offset
          counts <- trials
          if (atmeans) {
            # derivative of the prediction at the means
            if (any(vapply(predictors, discrete, TRUE))) {
              stop("'atmeans' derivatives with factors are not supported",
                   call. = FALSE)
            }
            base_frame <- frame[1, , drop = FALSE]
            for (other in predictors) {
              base_frame[[other]] <- sum(w * frame[[other]]) / sum(w)
            }
            offsets <- sum(w * offset) / sum(w)
            counts <- sum(w * trials) / sum(w)
          }
          weights <- if (atmeans) 1 else w
          up <- base_frame
          down <- base_frame
          up[[name]] <- base_frame[[name]] + h
          down[[name]] <- base_frame[[name]] - h
          add(describe_at(paste("d", name)),
              local({
                design <- design_matrix(fit, base_frame)
                change <- (design_matrix(fit, up) -
                             design_matrix(fit, down)) / (2 * h)
                weight <- weights
                o <- offsets
                n <- counts
                function(beta) {
                  sum(weight * predict_slope(design, change, beta, o, n)) /
                    sum(weight)
                }
              }))
        }
      }
    } else if (length(variables)) {
      for (name in variables) {
        key <- paste(c(name, prefix, suffix), collapse = "\r")
        for (value in levels_of(name)) {
          add(describe_at(paste0(name, "=", value)),
              average(with_value(frame, name, value)))
        }
      }
      key <- ""
    } else {
      add(describe_at(if (length(suffix) || length(prefix)) "" else "overall"),
          average(frame))
    }
  }
  }
  g <- do.call(rbind, gradients)
  value <- stats::setNames(unlist(estimates), labels)
  if (contrast) {
    return(margins_contrasts(fit, value, g, keys, data = m$data,
                             level = level))
  }
  v <- g %*% fit$vcov %*% t(g)
  table <- coefficient_table(value, v, fit$df, level)
  new_report("mstats_margins",
             list(table = table, level = level, df = fit$df,
                  derivative = length(dydx) > 0L, atmeans = atmeans,
                  over = over, estimates = value, gradients = g,
                  margins_vcov = v, keys = keys,
                  asbalanced = asbalanced),
             list(list(title = "", table = table)))
}

# Each level against the first (Stata's r. operator), with a joint Wald test
# per variable.
margins_contrasts <- function(fit, value, g, keys, data, level) {
  value_label <- function(name, x) {
    labels <- attr(data[[name]], "labels", exact = TRUE)
    if (is.null(labels)) return(x)
    hit <- match(x, as.character(labels))
    ifelse(is.na(hit), x, base::names(labels)[hit])
  }
  estimates <- numeric()
  gradients <- list()
  labels <- character()
  tests <- list()
  for (k in unique(keys[nzchar(keys)])) {
    at <- which(keys == k)
    parts <- strsplit(k, "\r", fixed = TRUE)[[1]]
    name <- parts[1]
    context <- parts[-1]
    lead <- if (length(context)) paste0(paste(context, collapse = ", "), ": ") else ""
    levels <- vapply(base::names(value)[at], function(label) {
      piece <- strsplit(label, ", ", fixed = TRUE)[[1]]
      sub(paste0("^", name, "="), "", piece[startsWith(piece, paste0(name, "="))])
    }, "")
    shown <- value_label(name, levels)
    d <- cbind(-1, diag(length(at) - 1L))
    est <- drop(d %*% value[at])
    grad <- d %*% g[at, , drop = FALSE]
    vc <- grad %*% fit$vcov %*% t(grad)
    chi2 <- drop(t(est) %*% solve(vc, est))
    df <- length(est)
    tests[[length(tests) + 1L]] <- data.frame(
      term = paste0(lead, name), df = df, chi2 = chi2,
      p = stats::pchisq(chi2, df, lower.tail = FALSE),
      stringsAsFactors = FALSE)
    estimates <- c(estimates, est)
    labels <- c(labels, paste0(lead, name, " (", shown[-1], " vs ", shown[1], ")"))
    gradients[[length(gradients) + 1L]] <- grad
  }
  grad <- do.call(rbind, gradients)
  v <- grad %*% fit$vcov %*% t(grad)
  table <- coefficient_table(stats::setNames(estimates, labels), v, fit$df,
                             level)
  tests <- do.call(rbind, tests)
  new_report("mstats_margins_contrast",
             list(table = table, tests = tests, level = level, df = fit$df),
             list(list(title = "", table = table)))
}

print.mstats_margins_contrast <- function(x, ...) {
  width <- getOption("width")
  t <- x$tests
  cat("Contrasts of predictive margins (delta method)\n\n")
  cat(table_lines(list(c("", t$term), c("df", t$df),
                       c("chi2", format_fixed(t$chi2, 2)),
                       c("P>chi2", format_fixed(t$p, 4))), width), sep = "\n")
  cat("\n")
  tab <- x$table
  cat(table_lines(list(
    c("Contrast of", tab$term),
    c("Contrast", format_values(tab$estimate)),
    c("Std. err.", format_values(tab$se)),
    c(paste0("[", x$level, "% conf."), format_values(tab$lower)),
    c("interval]", format_values(tab$upper))), width), sep = "\n")
  invisible(x)
}

# A plot of margins with their confidence intervals, like Stata's marginsplot.
marginsplot <- function(x, ...) {
  if (!inherits(x, c("mstats_margins", "mstats_margins_contrast"))) {
    stop("`marginsplot` takes the result of margins()", call. = FALSE)
  }
  t <- x$table
  k <- nrow(t)
  graphics::plot(seq_len(k), t$estimate, ylim = range(t$lower, t$upper),
                 xlim = c(0.5, k + 0.5), xaxt = "n", pch = 19,
                 xlab = "", ylab = if (inherits(x, "mstats_margins_contrast"))
                   "Contrast" else "Margin", ...)
  graphics::arrows(seq_len(k), t$lower, seq_len(k), t$upper, angle = 90,
                   code = 3, length = 0.05)
  graphics::axis(1, at = seq_len(k), labels = t$term, cex.axis = 0.8)
  if (inherits(x, "mstats_margins_contrast")) graphics::abline(h = 0, lty = 2)
  invisible(x)
}

print.mstats_margins <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    c(if (x$derivative) "Marginal effects (delta method)" else {
      "Margins (delta method)"
    }, table_lines(list(
      c("At", t$term),
      c(if (x$derivative) "dy/dx" else "Margin", format_values(t$estimate)),
      c("Std. err.", format_values(t$se)),
      c(if (is.finite(x$df)) "t" else "z", format_fixed(t$statistic, 2)),
      c("P>|.|", format_fixed(t$p, 3)),
      c(paste0("[", x$level, "% CI"), format_values(t$lower)),
      c("]", format_values(t$upper))), width, left = integer()))
  })
}
