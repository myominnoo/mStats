# Stata-style stepwise selection with explicit entry and removal criteria.

stepwise <- function(data, formula, pe = NULL, pr = NULL, forward = FALSE,
                     lockterm1 = FALSE, lr = FALSE,
                     method = c("regress", "logit", "logistic",
                                "poisson_reg", "nbreg"),
                     weight = NULL, level = 95) {
  check_flags(list(forward = forward, lockterm1 = lockterm1, lr = lr))
  z_value(level)
  method <- match.arg(method)
  for (item in list(pe = pe, pr = pr)) {
    if (!is.null(item) && (!is.numeric(item) || length(item) != 1L ||
                           is.na(item) || !is.finite(item) ||
                           item <= 0 || item >= 1)) {
      stop("'pe' and 'pr' must be NULL or one p-value threshold in (0, 1)",
           call. = FALSE)
    }
  }
  if (is.null(pe) && is.null(pr)) {
    stop("specify an entry criterion 'pe' or removal criterion 'pr'",
         call. = FALSE)
  }
  if (forward && (is.null(pe) || is.null(pr))) {
    stop("'forward = TRUE' requires both 'pe' and 'pr'", call. = FALSE)
  }
  if (lr && method == "regress") {
    stop("'lr = TRUE' requires a likelihood model", call. = FALSE)
  }
  if (!inherits(formula, "formula") || length(formula) != 3L) {
    stop("'formula' must be a two-sided formula", call. = FALSE)
  }
  if (!is.data.frame(data)) check_data(data)
  if (inherits(data, "grouped_df")) {
    stop("stepwise selection does not take grouped data", call. = FALSE)
  }
  terms_object <- stats::terms(formula)
  terms <- attr(terms_object, "term.labels")
  if (!length(terms)) stop("'formula' must include candidate terms",
                           call. = FALSE)
  if (lockterm1 && !length(terms)) {
    stop("'lockterm1' requires a first model term", call. = FALSE)
  }
  weight_expression <- substitute(weight)
  weight_name <- if (missing(weight) || identical(weight_expression,
                                                  quote(NULL))) NULL else {
    deparse(weight_expression)
  }
  if (!is.null(weight_name) && !weight_name %in% names(data)) {
    stop("'weight' must name a column in 'data'", call. = FALSE)
  }
  weight_values <- if (is.null(weight_name)) NULL else data[[weight_name]]
  fit_model <- function(selected, frame) {
    rhs <- if (length(selected)) selected else character()
    f <- stats::reformulate(rhs, response = deparse(formula[[2L]]),
                            intercept = attr(terms_object, "intercept") == 1L,
                            env = environment(formula))
    command <- switch(method, regress = regress, logit = logit,
                      logistic = logistic, poisson_reg = poisson_reg,
                      nbreg = nbreg)
    call <- as.call(list(command, quote(frame), quote(f),
                         level = quote(level)))
    if (!is.null(weight_name)) call$weight <- as.name(weight_name)
    eval(call, envir = environment())
  }

  # Fit the full model once to establish a common analysis sample for every
  # nested candidate model, including rows excluded by transformations.
  full_fit <- fit_model(terms, data)
  sample_data <- data[full_fit$model$rows, , drop = FALSE]
  locked <- if (lockterm1) terms[1L] else character()
  is_forward <- is.null(pr) || isTRUE(forward)
  selected <- if (is_forward) locked else terms
  history <- data.frame(step = integer(), action = character(), term = character(),
                        p = numeric(), df = integer(), stringsAsFactors = FALSE)

  test_term <- function(fit, term, reduced = NULL) {
    if (lr) {
      if (is.null(reduced)) {
        labels <- attr(fit$model$terms, "term.labels")
        reduced <- fit_model(setdiff(labels, term), sample_data)
      }
      comparison <- lrtest(reduced, fit)$table
      return(c(p = comparison$p, df = comparison$df))
    }
    labels <- attr(fit$model$terms, "term.labels")
    term_id <- match(term, labels)
    columns <- which(fit$model$assign == term_id)
    columns <- columns[names(fit$coefficients)[columns] %in%
                         names(fit$coefficients)]
    if (!length(columns)) return(c(p = NA_real_, df = 0))
    test <- wald_chi2(fit$coefficients, fit$vcov, columns)
    df <- test$df
    if (!df || !is.finite(test$chi2)) return(c(p = NA_real_, df = df))
    if (method == "regress") {
      statistic <- test$chi2 / df
      c(p = stats::pf(statistic, df, fit$stats$df_residual,
                      lower.tail = FALSE), df = df)
    } else {
      c(p = stats::pchisq(test$chi2, df, lower.tail = FALSE), df = df)
    }
  }
  log_step <- function(action, term, p, df) {
    history <<- rbind(history, data.frame(step = nrow(history) + 1L,
      action = action, term = term, p = unname(p), df = as.integer(df),
      stringsAsFactors = FALSE))
  }

  # Backward elimination and bidirectional selection begin at the full model;
  # forward selection begins with the intercept and any locked first term.
  current <- fit_model(selected, sample_data)
  max_steps <- max(10L, length(terms) * length(terms) * 4L)
  converged <- FALSE
  for (iteration in seq_len(max_steps)) {
    changed <- FALSE
    if (!is.null(pr)) {
      removable <- setdiff(selected, locked)
      if (length(removable)) {
        tests <- lapply(removable, function(term) test_term(current, term))
        p <- vapply(tests, `[[`, numeric(1), "p")
        eligible <- which(is.finite(p) & p >= pr)
        if (length(eligible)) {
          at <- eligible[which.max(p[eligible])]
          term <- removable[at]
          log_step("remove", term, p[at], tests[[at]]["df"])
          selected <- setdiff(selected, term)
          current <- fit_model(selected, sample_data)
          changed <- TRUE
        }
      }
    }
    if (!is.null(pe)) {
      candidates <- setdiff(terms, selected)
      if (length(candidates)) {
        tests <- lapply(candidates, function(term) {
          candidate_fit <- fit_model(c(selected, term), sample_data)
          list(test = test_term(candidate_fit, term,
                                if (lr) current else NULL), fit = candidate_fit)
        })
        p <- vapply(tests, function(x) x$test["p"], numeric(1))
        eligible <- which(is.finite(p) & p < pe)
        if (length(eligible)) {
          at <- eligible[which.min(p[eligible])]
          term <- candidates[at]
          log_step("enter", term, p[at], tests[[at]]$test["df"])
          selected <- c(selected, term)
          current <- tests[[at]]$fit
          changed <- TRUE
        }
      }
    }
    if (!changed) {
      converged <- TRUE
      break
    }
  }
  if (!converged) warning("stepwise selection reached its iteration limit",
                          call. = FALSE)
  final_tests <- lapply(selected, function(term) test_term(current, term))
  selected_table <- if (length(selected)) data.frame(
    term = selected,
    p = vapply(final_tests, `[[`, numeric(1), "p"),
    df = as.integer(vapply(final_tests, `[[`, numeric(1), "df")),
    locked = selected %in% locked, stringsAsFactors = FALSE
  ) else data.frame(term = character(), p = numeric(), df = integer(),
                    locked = logical())
  new_report("mstats_stepwise",
    list(table = selected_table, fit = current, selected = selected,
         history = history, method = method, pe = pe, pr = pr,
         forward = forward, lr = lr, converged = converged,
         iterations = iteration), list())
}

print.mstats_stepwise <- function(x, ...) {
  cat("Stepwise selection (", x$method, ")", sep = "")
  if (length(x$selected)) {
    cat("\nSelected terms: ", paste(x$selected, collapse = ", "), sep = "")
  } else cat("\nSelected terms: (intercept only)")
  if (nrow(x$history)) {
    cat("\n\nSelection history\n")
    print(x$history, row.names = FALSE)
  }
  cat("\nFinal model\n")
  print(x$fit)
  invisible(x)
}
