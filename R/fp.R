# Generate fractional-polynomial power columns, modelled on Stata's fp generate.

fp_generate <- function(data, x, powers, scale = NULL, center = NULL,
                        zero = FALSE, catzero = FALSE, prefix = NULL) {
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
  z <- if (is.null(scale)) raw else (raw + scale[1]) / scale[2]
  positive <- !is.na(z) & z > 0
  if (!zero && any(!is.na(z) & z <= 0)) {
    stop("scaled 'x' must be positive; use 'zero = TRUE' to set nonpositive values to zero",
         call. = FALSE)
  }
  if (!is.null(center)) {
    if (isTRUE(center)) {
      if (!any(positive)) stop("cannot center without positive scaled values",
                               call. = FALSE)
      center_value <- mean(z[positive])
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

# Search the standard fractional-polynomial forms for one predictor.
fp_search <- function(data, formula, x, powers = c(-2, -1, -.5, 0, .5, 1, 2, 3),
                      dimension = 2L, scale = NULL, level = 95) {
  check_data(data)
  z_value(level)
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
  if (!is.numeric(data[[variable]]) || is.complex(data[[variable]])) {
    stop("'x' must be numeric", call. = FALSE)
  }
  term_labels <- attr(stats::terms(formula), "term.labels")
  if (sum(term_labels == variable) != 1L) {
    stop("'formula' must contain 'x' as an untransformed main effect",
         call. = FALSE)
  }
  if ("." %in% all.vars(formula)) {
    stop("'.' is not supported in 'formula'", call. = FALSE)
  }

  covariates <- term_labels[term_labels != variable]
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
    if (length(candidate$powers) > 0L && candidate$label != "linear") {
      prefix <- paste0(".mstats_fp", index)
      generate_call <- rlang::call2(
        "fp_generate", data, rlang::sym(variable), powers = candidate$powers,
        scale = scale, prefix = prefix)
      generated <- eval(generate_call, envir = environment())
      generated_names <- paste0(prefix, "_", seq_along(candidate$powers))
      f <- make_formula(generated_names)
      fit <- regress(generated, f, level = level)
    } else {
      f <- make_formula(candidate$terms)
      fit <- regress(data, f, level = level)
    }
    candidate$fit <- fit
    candidate$deviance <- fit$stats$n *
      (1 + log(2 * pi * fit$stats$rss / fit$stats$n))
    candidate$resid_sd <- fit$stats$root_mse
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
    p <- if (ddf <= 0L || df2 <= 0L || !is.finite(difference) ||
             difference < -sqrt(.Machine$double.eps)) NA_real_ else {
      f <- df2 / ddf * (exp(max(0, difference) / n) - 1)
      stats::pf(f, ddf, df2, lower.tail = FALSE)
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
                  predictor = variable, dimension = dimension, level = level),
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
