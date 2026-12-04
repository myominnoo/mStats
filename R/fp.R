# Generate fractional-polynomial power columns, modelled on Stata's fp generate.

fp_generate <- function(data, x, powers, scale = NULL, center = NULL,
                        zero = FALSE, catzero = FALSE, prefix = NULL,
                        center_weights = NULL) {
  check_data(data)
  if (!is.numeric(powers) || !length(powers) || any(!is.finite(powers))) {
    stop("'powers' must be a nonempty vector of finite numbers", call. = FALSE)
  }
  position <- some_columns(data, rlang::enquo(x))
  if (length(position) != 1L) stop("'x' must name one variable", call. = FALSE)
  raw <- data[[position]]
  variable <- names(data)[position]
  if (!(is.numeric(raw) && !is.complex(raw)) ||
      any(!is.finite(raw[!is.na(raw)]))) {
    stop("'x' must contain finite numeric values", call. = FALSE)
  }
  check_flags(list(zero = zero, catzero = catzero))
  if (!is.null(scale) && (!is.numeric(scale) || length(scale) != 2L ||
                          any(!is.finite(scale)) || scale[2] == 0)) {
    stop("'scale' must be c(a, b) with finite values and nonzero b",
         call. = FALSE)
  }
  if (catzero) zero <- TRUE
  if (!is.null(center_weights) &&
      (!is.numeric(center_weights) || is.complex(center_weights) ||
       length(center_weights) != nrow(data) ||
       any(!is.finite(center_weights[!is.na(center_weights)])) ||
       any(center_weights < 0, na.rm = TRUE))) {
    stop("'center_weights' must contain one finite nonnegative value per row",
         call. = FALSE)
  }
  z <- if (is.null(scale)) raw else (raw + scale[1]) / scale[2]
  positive <- !is.na(z) & z > 0
  if (!zero && any(!is.na(z) & z <= 0)) {
    stop("scaled 'x' must be positive; use 'zero = TRUE' to set nonpositive values to zero",
         call. = FALSE)
  }
  if (!is.null(center)) {
    if (isTRUE(center)) {
      center_rows <- positive
      if (!is.null(center_weights)) {
        center_rows <- center_rows & !is.na(center_weights) &
          center_weights > 0
      }
      if (!any(center_rows)) stop("cannot center without positive scaled values",
                                  call. = FALSE)
      center_value <- if (is.null(center_weights)) mean(z[center_rows]) else {
        stats::weighted.mean(z[center_rows], center_weights[center_rows])
      }
    } else if (is.numeric(center) && length(center) == 1L &&
               is.finite(center)) {
      center_value <- center
    } else {
      stop("'center' must be TRUE or one finite number", call. = FALSE)
    }
    if (center_value <= 0) stop("'center' must be positive after scaling",
                                call. = FALSE)
  }
  if (!is.null(prefix) && (!is.character(prefix) || length(prefix) != 1L ||
                           is.na(prefix) || !nzchar(prefix))) {
    stop("'prefix' must be one nonempty character value", call. = FALSE)
  }

  transform_powers <- function(values) {
    output <- vector("list", length(powers))
    for (j in seq_along(powers)) {
      p <- powers[j]
      if (j > 1L && p == powers[j - 1L]) {
        output[[j]] <- output[[j - 1L]] * log(values)
      } else if (p == 0) {
        output[[j]] <- log(values)
      } else {
        output[[j]] <- values^p
      }
    }
    output
  }
  transform_z <- z
  if (zero) transform_z[!is.na(z) & z <= 0] <- 1
  transformed <- transform_powers(transform_z)
  if (!is.null(center)) {
    at_center <- transform_powers(center_value)
    transformed <- Map(`-`, transformed, at_center)
  }
  if (zero) {
    transformed <- lapply(transformed, function(value) {
      value[!is.na(z) & z <= 0] <- 0
      value
    })
  }

  result <- data
  stub <- if (is.null(prefix)) variable else prefix
  new_names <- paste0(stub, "_", seq_along(powers))
  if (catzero) new_names <- c(paste0(stub, "_0"), new_names)
  collisions <- new_names %in% names(result)
  if (any(collisions)) {
    stop("generated fractional-polynomial column already exists: ",
         paste(new_names[collisions], collapse = ", "), call. = FALSE)
  }
  offset <- if (catzero) 1L else 0L
  if (catzero) result[[new_names[1]]] <- as.integer(!is.na(z) & z <= 0)
  for (j in seq_along(transformed)) {
    result[[new_names[j + offset]]] <- transformed[[j]]
  }
  attr(result, "fp_powers") <- stats::setNames(list(powers), variable)
  attr(result, "fp_scale") <- if (is.null(scale)) NULL else
    stats::setNames(list(scale), variable)
  attr(result, "fp_center") <- if (is.null(center)) NULL else
    stats::setNames(list(center_value), variable)
  result
}

# Fit a model type supported by the FP search commands.
fp_fit_model <- function(data, formula, method, level, weight = NULL,
                         family = NULL, link = NULL,
                         weight_type = "frequency") {
  if (method == "glm_reg") {
    fit_call <- rlang::call2("glm_reg", rlang::expr(data), formula,
                             family = family, link = link,
                             level = rlang::expr(level))
    if (!is.null(weight)) fit_call$weight <- rlang::sym(weight)
    return(eval(fit_call, envir = environment()))
  }
  if (is.null(weight)) {
    fitter <- switch(method, regress = regress, logistic = logistic,
                     probit = probit, cloglog = cloglog,
                     poisson_reg = poisson_reg, nbreg = nbreg)
    if (method %in% c("probit", "cloglog")) {
      fit_call <- rlang::call2(fitter, rlang::expr(data), formula,
                               level = rlang::expr(level))
      return(eval(fit_call, envir = environment()))
    }
    return(fitter(data, formula, level = level))
  }
  if (method == "regress" && weight_type == "analytic") {
    fit_call <- rlang::call2(regress, data, formula,
                             weight = rlang::sym(weight),
                             weight_type = "analytic", level = level)
    return(eval(fit_call, envir = environment()))
  }
  fit_call <- rlang::call2(method, data, formula,
                           weight = rlang::sym(weight), level = level)
  eval(fit_call, envir = environment())
}

fp_deviance <- function(fit, method) {
  if (method == "regress") {
    fit$stats$n * (1 + log(2 * pi * fit$stats$rss / fit$stats$n))
  } else {
    -2 * fit$stats$ll
  }
}

fp_check_engine <- function(method, family, link) {
  if (method == "glm_reg") {
    if (is.null(family) || !is.character(family) || length(family) != 1L ||
        family == "gaussian") {
      stop("'family' must be a non-Gaussian glm_reg family", call. = FALSE)
    }
    glm_family(family, link, k = 1)
  } else if (!is.null(family) || !is.null(link)) {
    stop("'family' and 'link' are available only with method = 'glm_reg'",
         call. = FALSE)
  }
  invisible(NULL)
}

fp_auto_scale <- function(x) {
  values <- sort(unique(x[!is.na(x)]))
  minimum <- values[1L]
  adjustment <- if (minimum <= 0) -minimum + min(diff(values)) else 0
  scaled <- values + adjustment
  extent <- diff(range(scaled))
  log_extent <- log10(extent)
  exponent <- sign(log_extent) * floor(abs(log_extent))
  c(adjustment, 10^exponent)
}

# Search the standard fractional-polynomial forms for one predictor.
fp_search <- function(data, formula, x, powers = c(-2, -1, -.5, 0, .5, 1, 2, 3),
                      dimension = 2L, scale = NULL, level = 95,
                      method = c("regress", "logistic", "probit", "cloglog",
                                 "poisson_reg", "nbreg", "glm_reg"),
                      weight = NULL, zero = FALSE, catzero = FALSE,
                      family = NULL, link = NULL,
                      weight_type = c("frequency", "analytic")) {
  check_data(data)
  z_value(level)
  method <- match.arg(method)
  weight_type <- match.arg(weight_type)
  fp_check_engine(method, family, link)
  if (weight_type == "analytic" && method != "regress") {
    stop("analytic weights are currently supported only with method = 'regress'",
         call. = FALSE)
  }
  check_flags(list(zero = zero, catzero = catzero))
  if (catzero) zero <- TRUE
  if (!is.numeric(dimension) || length(dimension) != 1L || is.na(dimension) ||
      !is.finite(dimension) || !dimension %in% 1:2) {
    stop("'dimension' must be 1 or 2", call. = FALSE)
  }
  if (!is.numeric(powers) || !length(powers) || any(!is.finite(powers)) ||
      anyDuplicated(powers)) {
    stop("'powers' must be a nonempty vector of unique finite numbers",
         call. = FALSE)
  }
  if (!inherits(formula, "formula") || length(formula) != 3L) {
    stop("'formula' must be a two-sided model formula", call. = FALSE)
  }
  x_position <- some_columns(data, rlang::enquo(x))
  if (length(x_position) != 1L) stop("'x' must name one variable", call. = FALSE)
  variable <- names(data)[x_position]
  if (!is.numeric(data[[variable]]) || is.complex(data[[variable]]) ||
      any(!is.finite(data[[variable]][!is.na(data[[variable]])]))) {
    stop("'x' must contain finite numeric values", call. = FALSE)
  }
  if (length(unique(data[[variable]][!is.na(data[[variable]])])) < 2L) {
    stop("'x' needs at least two distinct values", call. = FALSE)
  }
  weight_position <- some_columns(data, rlang::enquo(weight))
  if (length(weight_position) > 1L) {
    stop("'weight' must name one variable", call. = FALSE)
  }
  weight_name <- if (length(weight_position)) names(data)[weight_position] else NULL
  if (weight_type == "analytic" && is.null(weight_name)) {
    stop("'weight' is required when weight_type = 'analytic'", call. = FALSE)
  }
  if (identical(scale, "auto")) scale <- fp_auto_scale(data[[variable]])
  term_labels <- attr(stats::terms(formula), "term.labels")
  if (sum(term_labels == variable) != 1L) {
    stop("'formula' must contain 'x' as an untransformed main effect",
         call. = FALSE)
  }
  if ("." %in% all.vars(formula)) {
    stop("'.' is not supported in 'formula'", call. = FALSE)
  }

  covariates <- term_labels[term_labels != variable]
  if (any(vapply(covariates, function(term) {
    selected <- all.vars(stats::as.formula(paste("~", term),
                                            env = environment(formula)))
    variable %in% selected
  }, logical(1)))) {
    stop("other formula terms cannot transform or interact with 'x'",
         call. = FALSE)
  }
  response <- paste(deparse(formula[[2L]], width.cutoff = 500L), collapse = "")
  make_formula <- function(terms) {
    rhs <- c(covariates, terms)
    text <- if (length(rhs)) paste(rhs, collapse = " + ") else "1"
    stats::as.formula(paste(response, "~", text), env = environment(formula))
  }
  candidates <- list(list(label = "omitted", powers = numeric(), terms = character()))
  candidates[[2L]] <- list(label = "linear", powers = 1, terms = variable)
  for (p in powers) {
    candidates[[length(candidates) + 1L]] <-
      list(label = paste0("FP1 ", as.character(p)), powers = p)
  }
  if (dimension == 2L) {
    pairs <- expand.grid(first = powers, second = powers,
                         KEEP.OUT.ATTRS = FALSE)
    pairs <- pairs[pairs$first <= pairs$second, , drop = FALSE]
    for (i in seq_len(nrow(pairs))) {
      pair <- unname(as.numeric(pairs[i, ]))
      candidates[[length(candidates) + 1L]] <-
        list(label = paste("FP2", paste(as.character(pair), collapse = ", ")),
             powers = pair)
    }
  }

  fit_candidate <- function(candidate, index) {
    is_fp <- length(candidate$powers) > 0L && candidate$label != "linear"
    if (is_fp || catzero) {
      prefix <- paste0(".mstats_fp", index)
      generated_powers <- if (is_fp) candidate$powers else 1
      generate_call <- rlang::call2(
        "fp_generate", data, rlang::sym(variable), powers = generated_powers,
        scale = scale, zero = zero, catzero = catzero, prefix = prefix)
      generated <- eval(generate_call, envir = environment())
      generated_names <- if (is_fp) {
        paste0(prefix, "_", seq_along(candidate$powers))
      } else character()
      terms <- if (candidate$label == "linear") candidate$terms else {
        generated_names
      }
      extra <- if (catzero) paste0(prefix, "_0") else character()
      f <- make_formula(c(terms, extra))
      fit <- fp_fit_model(generated, f, method, level, weight_name,
                          family, link, weight_type)
    } else {
      f <- make_formula(candidate$terms)
      fit <- fp_fit_model(data, f, method, level, weight_name, family, link,
                          weight_type)
    }
    candidate$fit <- fit
    candidate$deviance <- fp_deviance(fit, method)
    candidate$resid_sd <- if (method == "regress") fit$stats$root_mse else NA_real_
    candidate$dimension <- length(candidate$powers)
    candidate
  }
  fitted <- lapply(seq_along(candidates), function(i) {
    tryCatch(fit_candidate(candidates[[i]], i), error = function(e) {
      stop("could not fit ", candidates[[i]]$label, ": ",
           conditionMessage(e), call. = FALSE)
    })
  })
  fp_indices <- which(vapply(fitted, function(z) length(z$powers) > 0L &&
                              z$label != "linear", logical(1)))
  best_fp1 <- fp_indices[vapply(fitted[fp_indices], function(z) {
    length(z$powers) == 1L
  }, logical(1))]
  best_fp1 <- best_fp1[which.min(vapply(fitted[best_fp1], `[[`, 0.0,
                                         "deviance"))]
  best_full <- if (dimension == 1L) best_fp1 else {
    fp2 <- fp_indices[vapply(fitted[fp_indices], function(z) {
      length(z$powers) == 2L
    }, logical(1))]
    fp2[which.min(vapply(fitted[fp2], `[[`, 0.0, "deviance"))]
  }
  selected_indices <- c(1L, 2L, best_fp1, best_full)
  selected_indices <- unique(selected_indices)
  full <- fitted[[best_full]]
  n <- full$fit$stats$n
  full_dimension <- full$dimension
  df2 <- full$fit$stats$df_residual - full_dimension
  tab <- do.call(rbind, lapply(selected_indices, function(i) {
    item <- fitted[[i]]
    item_power_df <- if (startsWith(item$label, "FP")) item$dimension else 0L
    ddf <- (length(full$fit$coefficients) - length(item$fit$coefficients)) +
      full_dimension - item_power_df
    difference <- item$deviance - full$deviance
    p <- if (ddf <= 0L || (method == "regress" && df2 <= 0L) ||
             !is.finite(difference) ||
             difference < -sqrt(.Machine$double.eps)) NA_real_ else {
      if (method == "regress") {
        f <- df2 / ddf * (exp(max(0, difference) / n) - 1)
        stats::pf(f, ddf, df2, lower.tail = FALSE)
      } else stats::pchisq(max(0, difference), ddf, lower.tail = FALSE)
    }
    data.frame(model = item$label, test_df = ddf,
               deviance = item$deviance, residual_sd = item$resid_sd,
               deviance_difference = difference, p = p,
               powers = if (length(item$powers)) {
                 paste(as.character(item$powers), collapse = ", ")
               } else "", stringsAsFactors = FALSE)
  }))
  rownames(tab) <- NULL
  new_report("mstats_fp_search",
             list(table = tab, fit = full$fit, powers = full$powers,
                  predictor = variable, dimension = dimension, level = level,
                  method = method, family = family, link = link,
                  scale = scale, weight = weight_name,
                  weight_type = weight_type,
                  zero = zero, catzero = catzero),
             list(list(title = "", table = tab)))
}

print.mstats_fp_search <- function(x, ...) {
  print_report(x, function(report, width) {
    a <- report$table
    table_lines(list(c("Model", a$model), c("df", format_values(a$test_df)),
                     c("Deviance", format_values(a$deviance)),
                     c("Resid. SD", format_values(a$residual_sd)),
                     c("Diff", format_values(a$deviance_difference)),
                     c("P", format_fixed(a$p, 3)), c("Powers", a$powers)),
                width)
  })
}

# Closed-test multivariable fractional-polynomial selection.
mfp <- function(data, formula, x, powers = c(-2, -1, -.5, 0, .5, 1, 2, 3),
                select = 0.05, alpha = 0.05, cycles = 5L, scale = "auto",
                level = 95,
                method = c("regress", "logistic", "probit", "cloglog",
                           "poisson_reg", "nbreg", "glm_reg"),
                weight = NULL, zero = FALSE, catzero = FALSE,
                family = NULL, link = NULL,
                weight_type = c("frequency", "analytic")) {
  check_data(data)
  z_value(level)
  method <- match.arg(method)
  weight_type <- match.arg(weight_type)
  fp_check_engine(method, family, link)
  if (weight_type == "analytic" && method != "regress") {
    stop("analytic weights are currently supported only with method = 'regress'",
         call. = FALSE)
  }
  check_flags(list(zero = zero, catzero = catzero))
  if (catzero) zero <- TRUE
  if (!is.numeric(select) || length(select) != 1L || is.na(select) ||
      select <= 0 || select > 1) {
    stop("'select' must be greater than 0 and at most 1", call. = FALSE)
  }
  if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) ||
      alpha <= 0 || alpha >= 1) {
    stop("'alpha' must be between 0 and 1", call. = FALSE)
  }
  if (!is.numeric(cycles) || length(cycles) != 1L || is.na(cycles) ||
      cycles < 1 || cycles != floor(cycles)) {
    stop("'cycles' must be a positive integer", call. = FALSE)
  }
  if (!is.numeric(powers) || !length(powers) || any(!is.finite(powers)) ||
      anyDuplicated(powers)) {
    stop("'powers' must be a nonempty vector of unique finite numbers",
         call. = FALSE)
  }
  if (!inherits(formula, "formula") || length(formula) != 3L) {
    stop("'formula' must be a two-sided model formula", call. = FALSE)
  }
  positions <- some_columns(data, rlang::enquo(x))
  if (!length(positions)) stop("select at least one predictor in 'x'",
                                call. = FALSE)
  variables <- names(data)[positions]
  if (anyDuplicated(variables)) stop("'x' contains duplicate predictors",
                                     call. = FALSE)
  weight_position <- some_columns(data, rlang::enquo(weight))
  if (length(weight_position) > 1L) {
    stop("'weight' must name one variable", call. = FALSE)
  }
  weight_name <- if (length(weight_position)) names(data)[weight_position] else NULL
  if (weight_type == "analytic" && is.null(weight_name)) {
    stop("'weight' is required when weight_type = 'analytic'", call. = FALSE)
  }
  term_labels <- attr(stats::terms(formula), "term.labels")
  if (any(!variables %in% term_labels)) {
    stop("each selected predictor must occur as an untransformed main effect in 'formula'",
         call. = FALSE)
  }
  if ("." %in% term_labels) stop("'.' is not supported in 'formula'",
                                  call. = FALSE)
  for (name in variables) {
    value <- data[[name]]
    if (!is.numeric(value) || is.complex(value) ||
        any(!is.finite(value[!is.na(value)]))) {
      stop("'", name, "' must contain finite numeric values", call. = FALSE)
    }
    if (length(unique(value[!is.na(value)])) < 2L) {
      stop("'", name, "' needs at least two distinct values", call. = FALSE)
    }
  }
  covariates <- term_labels[!term_labels %in% variables]
  if (any(vapply(covariates, function(term) {
    selected <- all.vars(stats::as.formula(paste("~", term),
                                            env = environment(formula)))
    any(variables %in% selected)
  }, logical(1)))) {
    stop("other formula terms cannot transform or interact with selected predictors",
         call. = FALSE)
  }
  response <- paste(deparse(formula[[2L]], width.cutoff = 500L), collapse = "")
  intercept <- attr(stats::terms(formula), "intercept") == 1L
  make_formula <- function(rhs) {
    if (!length(rhs)) rhs <- "1"
    text <- paste(rhs, collapse = " + ")
    if (!intercept) text <- paste(text, "- 1")
    stats::as.formula(paste(response, "~", text), env = environment(formula))
  }
  deviance <- function(fit) fp_deviance(fit, method)
  initial_dimension <- vapply(variables, function(name) {
    distinct <- length(unique(data[[name]][!is.na(data[[name]])]))
    if (distinct <= 3L) 0L else if (distinct <= 5L) 1L else 2L
  }, integer(1))
  scales <- stats::setNames(lapply(variables, function(name) {
    if (identical(scale, "auto")) fp_auto_scale(data[[name]]) else NULL
  }), variables)
  if (!is.null(scale)) {
    if (identical(scale, "auto")) {
      # Stata's mfp scales each continuous predictor automatically.
    } else if (is.list(scale) && !is.null(names(scale))) {
      unknown <- setdiff(names(scale), variables)
      if (length(unknown)) stop("'scale' names unknown predictor '", unknown[1],
                                "'", call. = FALSE)
      scales[names(scale)] <- scale
    } else {
      scales[] <- rep(list(scale), length(variables))
    }
  }
  fit_forms <- function(forms) {
    frame <- data
    rhs <- covariates
    for (j in seq_along(variables)) {
      name <- variables[j]
      form <- forms[[name]]
      if (form$type == "omit") {
        if (catzero) {
          prefix <- paste0(".mstats_mfp", j)
          generate_call <- rlang::call2(
            "fp_generate", frame, rlang::sym(name), powers = 1,
            scale = scales[[name]], zero = TRUE, catzero = TRUE,
            prefix = prefix)
          frame <- eval(generate_call, envir = environment())
          rhs <- c(rhs, paste0(prefix, "_0"))
        }
        next
      }
      if (form$type == "linear") {
        rhs <- c(rhs, name)
        if (catzero) {
          prefix <- paste0(".mstats_mfp", j)
          generate_call <- rlang::call2(
            "fp_generate", frame, rlang::sym(name), powers = 1,
            scale = scales[[name]], zero = TRUE, catzero = TRUE,
            prefix = prefix)
          frame <- eval(generate_call, envir = environment())
          rhs <- c(rhs, paste0(prefix, "_0"))
        }
        next
      }
      prefix <- paste0(".mstats_mfp", j)
      generate_call <- rlang::call2(
        "fp_generate", frame, rlang::sym(name), powers = form$powers,
        scale = scales[[name]], center = TRUE, zero = zero,
        catzero = catzero, prefix = prefix,
        center_weights = if (is.null(weight_name)) NULL else frame[[weight_name]])
      frame <- eval(generate_call, envir = environment())
      rhs <- c(rhs, paste0(prefix, "_", seq_along(form$powers)))
      if (catzero) rhs <- c(rhs, paste0(prefix, "_0"))
    }
    fit_formula <- make_formula(rhs)
    fp_fit_model(frame, fit_formula, method, level, weight_name, family, link,
                 weight_type)
  }
  estimate_power_df <- function(form) {
    if (form$type != "fp") return(0L)
    length(form$powers)
  }
  test_p <- function(reduced, full, extra_df, full_power_df = extra_df) {
    ddf <- length(full$coefficients) - length(reduced$coefficients) + extra_df
    df2 <- full$stats$df_residual - full_power_df
    difference <- deviance(reduced) - deviance(full)
    if (ddf <= 0L || (method == "regress" && df2 <= 0L) ||
        !is.finite(difference) ||
        difference < -sqrt(.Machine$double.eps)) return(NA_real_)
    if (method == "regress") {
      statistic <- df2 / ddf * (exp(max(0, difference) / full$stats$n) - 1)
      stats::pf(statistic, ddf, df2, lower.tail = FALSE)
    } else stats::pchisq(max(0, difference), ddf, lower.tail = FALSE)
  }

  forms <- stats::setNames(lapply(variables, function(name) {
    list(type = "linear", powers = numeric())
  }), variables)
  histories <- stats::setNames(vector("list", length(variables)), variables)
  for (cycle in seq_len(cycles)) {
    before <- lapply(forms, function(form) form)
    for (name in variables) {
      degree <- initial_dimension[[name]]
      base_forms <- forms
      base_forms[[name]] <- list(type = "omit", powers = numeric())
      null_fit <- fit_forms(base_forms)
      linear_forms <- forms
      linear_forms[[name]] <- list(type = "linear", powers = numeric())
      linear_fit <- fit_forms(linear_forms)
      if (degree == 0L) {
        p_inclusion <- test_p(null_fit, linear_fit, 0L)
        chosen <- if (select >= 1 ||
                      (is.finite(p_inclusion) && p_inclusion < select)) {
          linear_forms[[name]]
        } else base_forms[[name]]
        p_nonlinearity <- p_simplification <- NA_real_
        best_full <- linear_fit
      } else {
        candidates <- if (degree == 1L) {
          lapply(powers, function(p) list(type = "fp", powers = p))
        } else {
          pairs <- expand.grid(first = powers, second = powers,
                               KEEP.OUT.ATTRS = FALSE)
          pairs <- pairs[pairs$first <= pairs$second, , drop = FALSE]
          lapply(seq_len(nrow(pairs)), function(i) {
            list(type = "fp", powers = unname(as.numeric(pairs[i, ])))
          })
        }
        full_fits <- lapply(candidates, function(candidate) {
          current <- forms
          current[[name]] <- candidate
          fit_forms(current)
        })
        best_index <- which.min(vapply(full_fits, deviance, 0.0))
        best_form <- candidates[[best_index]]
        best_full <- full_fits[[best_index]]
        full_forms <- forms
        full_forms[[name]] <- best_form
        forms_full <- full_forms
        p_inclusion <- test_p(null_fit, best_full,
                              estimate_power_df(best_form),
                              estimate_power_df(best_form))
        p_nonlinearity <- test_p(linear_fit, best_full,
                                 estimate_power_df(best_form),
                                 estimate_power_df(best_form))
        if (degree == 1L) {
          p_simplification <- NA_real_
          chosen <- if (select < 1 &&
                        (!is.finite(p_inclusion) || p_inclusion >= select)) {
            base_forms[[name]]
          } else if (!is.finite(p_nonlinearity) || p_nonlinearity >= alpha) {
            linear_forms[[name]]
          } else best_form
        } else {
          fp1_candidates <- lapply(powers, function(p) list(type = "fp", powers = p))
          fp1_fits <- lapply(fp1_candidates, function(candidate) {
            current <- forms
            current[[name]] <- candidate
            fit_forms(current)
          })
          fp1_index <- which.min(vapply(fp1_fits, deviance, 0.0))
          fp1_form <- fp1_candidates[[fp1_index]]
          fp1_fit <- fp1_fits[[fp1_index]]
          p_simplification <- test_p(fp1_fit, best_full,
                                     estimate_power_df(best_form) -
                                       estimate_power_df(fp1_form),
                                     estimate_power_df(best_form))
          chosen <- if (select < 1 &&
                        (!is.finite(p_inclusion) || p_inclusion >= select)) {
            base_forms[[name]]
          } else if (!is.finite(p_nonlinearity) || p_nonlinearity >= alpha) {
            linear_forms[[name]]
          } else if (!is.finite(p_simplification) ||
                     p_simplification >= alpha) fp1_form else best_form
        }
      }
      forms[[name]] <- chosen
      histories[[name]] <- list(
        predictor = name, max_dimension = degree, selected = chosen$type != "omit",
        form = if (chosen$type == "fp") "fractional polynomial" else chosen$type,
        powers = if (chosen$type == "fp") {
          paste(as.character(chosen$powers), collapse = ", ")
        } else "",
        p_inclusion = p_inclusion, p_nonlinearity = p_nonlinearity,
        p_simplification = p_simplification, cycle = cycle)
    }
    if (identical(before, forms)) break
  }
  converged <- identical(before, forms)
  final_fit <- fit_forms(forms)
  table <- do.call(rbind, lapply(variables, function(name) {
    as.data.frame(histories[[name]], stringsAsFactors = FALSE)
  }))
  rownames(table) <- NULL
  stats <- list(n = final_fit$stats$n, deviance = deviance(final_fit),
                cycles = cycle, converged = converged)
  new_report("mstats_mfp",
             list(table = table, fit = final_fit, stats = stats,
                  method = method, family = family, link = link,
                  scales = scales, weight = weight_name,
                  weight_type = weight_type,
                  zero = zero, catzero = catzero,
                  powers = lapply(forms, function(form) {
                    if (form$type == "fp") form$powers else NULL
                  }), converged = converged),
             list(list(title = "", table = table)))
}

print.mstats_mfp <- function(x, ...) {
  print_report(x, function(report, width) {
    a <- report$table
    table_lines(list(c("Predictor", a$predictor), c("Max df", a$max_dimension),
                     c("Selected", ifelse(a$selected, "in", "out")),
                     c("Form", a$form), c("Powers", a$powers),
                     c("Inclusion P", format_fixed(a$p_inclusion, 3)),
                     c("Nonlinear P", format_fixed(a$p_nonlinearity, 3)),
                     c("Simplify P", format_fixed(a$p_simplification, 3))),
                width)
  })
}
