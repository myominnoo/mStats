# Generate spline basis columns, modelled on Stata's makespline.

makespline <- function(data, ..., knots = NULL, nknots = 3, basis = NULL,
                       type = c("linear", "bspline", "piecewise", "rcs"),
                       order = NULL, local = FALSE, harrell = FALSE,
                       replace = FALSE, rescale = NULL, rescaled = NULL,
                       uniform = FALSE, distinct = 10, bsepsilon = 0.01) {
  check_data(data)
  check_flags(list(local = local, harrell = harrell, replace = replace,
                   uniform = uniform))
  type <- match.arg(type)
  if (is.null(order)) order <- if (type == "linear") 1L else 3L
  if (!is.numeric(order) || length(order) != 1L || is.na(order) ||
      !is.finite(order) || order != floor(order) || !order %in% 1:3) {
    stop("'order' must be 1, 2, or 3", call. = FALSE)
  }
  if (type %in% c("linear", "rcs") &&
      order != if (type == "linear") 1L else 3L) {
    stop("'order' must be 1 for linear or 3 for restricted cubic splines",
         call. = FALSE)
  }
  if (local && !(type == "linear" ||
                 (type == "piecewise" && order == 1L))) {
    stop("'local' is supported for linear or first-order piecewise bases",
         call. = FALSE)
  }
  if (harrell && type != "rcs") {
    stop("'harrell' is supported only for restricted cubic splines",
         call. = FALSE)
  }
  harrell_probs <- list(
    `3` = c(10, 50, 90),
    `4` = c(5, 35, 65, 95),
    `5` = c(5, 27.5, 50, 72.5, 95),
    `6` = c(5, 23, 41, 59, 77, 95),
    `7` = c(2.5, 18.33, 34.17, 50, 65.83, 81.67, 97.5)
  )
  if (harrell && !is.null(knots)) {
    stop("give 'nknots' rather than explicit 'knots' with 'harrell'",
         call. = FALSE)
  }
  if (harrell && !as.character(nknots) %in% names(harrell_probs)) {
    stop("'harrell' requires 3 to 7 knots", call. = FALSE)
  }
  if (uniform && !is.null(knots)) {
    stop("give 'nknots' rather than explicit 'knots' with 'uniform'",
         call. = FALSE)
  }
  if (uniform && harrell) {
    stop("'uniform' and 'harrell' cannot be combined", call. = FALSE)
  }
  if (!is.numeric(distinct) || length(distinct) != 1L || is.na(distinct) ||
      !is.finite(distinct) || distinct < 1 || distinct != floor(distinct)) {
    stop("'distinct' must be a positive integer", call. = FALSE)
  }
  if (!is.numeric(bsepsilon) || length(bsepsilon) != 1L || is.na(bsepsilon) ||
      !is.finite(bsepsilon) || bsepsilon < 0 || bsepsilon >= 0.5) {
    stop("'bsepsilon' must be one finite value in [0, 0.5)", call. = FALSE)
  }
  if (type != "bspline" && bsepsilon != 0.01) {
    stop("'bsepsilon' applies only to B-spline bases", call. = FALSE)
  }
  if (is.null(rescale)) rescale <- type != "linear" || local
  if (!is.logical(rescale) || length(rescale) != 1L || is.na(rescale)) {
    stop("'rescale' must be TRUE or FALSE", call. = FALSE)
  }
  if (type == "linear" && rescale && !local) {
    stop("the linear basis always uses the original variable scale",
         call. = FALSE)
  }
  if (type == "bspline" && !rescale) {
    stop("B-splines always use range-rescaled variables", call. = FALSE)
  }
  if (local && !rescale) {
    stop("the local basis requires range-rescaled variables", call. = FALSE)
  }
  if (!is.null(rescaled) && (type %in% c("linear", "bspline") || !rescale)) {
    stop("'rescaled' names are supported for rescaled piecewise or ",
         "restricted-cubic bases", call. = FALSE)
  }
  selected <- select_columns(data, ...)
  if (!length(selected)) stop("select at least one variable", call. = FALSE)
  if (is.list(knots)) {
    selected_names <- names(data)[selected]
    knot_names <- names(knots)
    if (is.null(knot_names)) {
      if (length(knots) != length(selected)) {
        stop("unnamed 'knots' lists must provide one entry per selected variable",
             call. = FALSE)
      }
      names(knots) <- selected_names
    } else {
      if (anyNA(knot_names) || any(!nzchar(knot_names)) ||
          anyDuplicated(knot_names) || !setequal(knot_names, selected_names)) {
        stop("named 'knots' lists must name each selected variable once",
             call. = FALSE)
      }
      knots <- knots[selected_names]
    }
  }
  if (!is.null(rescaled) &&
      (!is.character(rescaled) || !length(rescaled) || anyNA(rescaled) ||
       any(!nzchar(rescaled)) || anyDuplicated(rescaled))) {
    stop("'rescaled' must be one prefix or one unique name per input variable",
         call. = FALSE)
  }
  rescaled_names <- if (is.null(rescaled)) NULL else if (
    length(rescaled) == 1L) {
    paste0(rescaled, seq_along(selected))
  } else {
    if (length(rescaled) != length(selected)) {
      stop("'rescaled' must provide one name per input variable",
           call. = FALSE)
    }
    rescaled
  }
  if (is.null(knots)) {
    if (!is.numeric(nknots) || length(nknots) != 1L || is.na(nknots) ||
        !is.finite(nknots) || nknots < 0 || nknots != floor(nknots)) {
      stop("'nknots' must be one nonnegative integer", call. = FALSE)
    }
  } else if (is.list(knots) && (!length(knots) || any(vapply(knots, function(z) {
    !is.numeric(z) || is.complex(z) || !length(z) || any(!is.finite(z))
  }, logical(1))))) {
    stop("each 'knots' entry must contain finite numeric values",
         call. = FALSE)
  } else if (!is.list(knots) &&
             (!is.numeric(knots) || is.complex(knots) || !length(knots) ||
              any(!is.finite(knots)))) {
    stop("'knots' must contain finite numeric values", call. = FALSE)
  }
  if (!is.null(basis) && (!is.character(basis) || !length(basis) ||
                          anyNA(basis) || any(!nzchar(basis)) ||
                          anyDuplicated(basis))) {
    stop("'basis' must contain nonempty, unique character names or a prefix",
         call. = FALSE)
  }

  result <- data
  knot_map <- list()
  basis_index <- 1L
  for (i in selected) {
    x <- data[[i]]
    if (!(is.numeric(x) && !is.complex(x)) ||
        any(!is.finite(x[!is.na(x)]))) {
      stop("'", names(data)[i], "' must contain finite numeric values",
           call. = FALSE)
    }
    values <- x[!is.na(x)]
    if (length(unique(values)) < 2L) {
      stop("'", names(data)[i], "' needs at least two distinct values",
           call. = FALSE)
    }
    if (length(unique(values)) < distinct) {
      stop("'", names(data)[i], "' must have at least ", distinct,
           " distinct observed values; reduce 'distinct' to allow this variable",
           call. = FALSE)
    }
    current_knots <- if (is.null(knots)) {
      probs <- if (harrell) harrell_probs[[as.character(nknots)]] / 100 else {
        seq_len(nknots) / (nknots + 1)
      }
      if (!nknots) numeric() else if (uniform) {
        seq(min(values), max(values), length.out = nknots + 2L)[
          seq_len(nknots) + 1L]
      } else {
        unique(unname(stats::quantile(values, probs = probs, type = 2)))
      }
    } else {
      variable_knots <- if (is.list(knots)) knots[[names(data)[i]]] else knots
      sort(unique(variable_knots))
    }
    if (any(current_knots <= min(values) | current_knots >= max(values))) {
      stop("knots must lie strictly inside the observed range of '",
           names(data)[i], "'", call. = FALSE)
    }
    knot_map[[names(data)[i]]] <- current_knots
    x_range <- diff(range(values))
    basis_x <- if (rescale) (x - min(values)) / x_range else x
    basis_knots <- if (rescale) (current_knots - min(values)) / x_range else {
      current_knots
    }
    bs_boundary <- if (rescale) c(bsepsilon, 1 - bsepsilon) else {
      range(values) + c(1, -1) * bsepsilon * x_range
    }
    if (type == "bspline" && length(basis_knots) &&
        any(basis_knots <= bs_boundary[1] |
            basis_knots >= bs_boundary[2])) {
      stop("B-spline knots must lie inside the boundaries set by ",
           "'bsepsilon'; reduce 'bsepsilon' or change the knot locations",
           call. = FALSE)
    }
    prefix <- if (is.null(basis)) names(data)[i] else if (length(basis) == 1L) {
      if (length(selected) == 1L) basis else paste(basis, names(data)[i],
                                                   sep = "_")
    } else NULL
    local_basis <- function(value, knot_values) {
      scaled <- (value - min(values)) / diff(range(values))
      scaled_knots <- (knot_values - min(values)) / diff(range(values))
      if (!length(scaled_knots)) return(matrix(scaled, ncol = 1L))
      pieces <- c(
        list(pmin(scaled, scaled_knots[1L])),
        if (length(scaled_knots) > 1L) lapply(
          seq.int(2L, length(scaled_knots)), function(j) {
          pmax(pmin(scaled, scaled_knots[j]), scaled_knots[j - 1L]) -
            scaled_knots[j - 1L]
        }) else list(),
        list(pmax(scaled - scaled_knots[length(scaled_knots)], 0)))
      do.call(cbind, pieces)
    }
    matrix <- switch(type,
      linear = if (local) local_basis(x, current_knots) else {
        do.call(cbind, lapply(current_knots, function(k) {
          pmax(x - k, 0)
        }))
      },
      piecewise = {
        if (local) local_basis(x, current_knots) else {
          base <- lapply(seq_len(order), function(power) basis_x^power)
          hinge <- unlist(lapply(basis_knots, function(k) {
            lapply(seq_len(order), function(power) pmax(basis_x - k, 0)^power)
          }), recursive = FALSE)
          do.call(cbind, c(base, hinge))
        }
      },
      bspline = suppressWarnings(splines::bs(
        basis_x, knots = basis_knots, degree = order,
        Boundary.knots = bs_boundary, intercept = TRUE)),
      rcs = splines::ns(basis_x, knots = basis_knots,
                        Boundary.knots = if (rescale) c(0, 1) else {
                          range(values)
                        }, intercept = FALSE)
    )
    matrix <- as.matrix(matrix)
    columns <- lapply(seq_len(ncol(matrix)), function(k) matrix[, k])
    new_names <- if (!is.null(basis) && length(basis) > 1L) {
      last <- basis_index + length(columns) - 1L
      if (last > length(basis)) {
        stop("'basis' does not provide enough names for the generated terms",
             call. = FALSE)
      }
      current <- basis[basis_index:last]
      basis_index <- last + 1L
      current
    } else if (type == "linear") {
      paste0(prefix, "_1_", seq_along(columns))
    } else paste0(prefix, "_", seq_along(columns))
    collisions <- new_names %in% names(result)
    if (replace && any(collisions)) {
      result <- result[, !names(result) %in% new_names, drop = FALSE]
      collisions <- new_names %in% names(result)
    }
    if (any(collisions)) {
      stop("generated spline column already exists: ",
           paste(new_names[collisions], collapse = ", "),
           call. = FALSE)
    }
    for (k in seq_along(columns)) result[[new_names[k]]] <- columns[[k]]
    if (!is.null(rescaled_names)) {
      rescaled_name <- rescaled_names[match(i, selected)]
      if (rescaled_name %in% new_names) {
        stop("a rescaled column name cannot match a basis column name",
             call. = FALSE)
      }
      if (rescaled_name %in% names(result)) {
        if (replace) {
          result <- result[, names(result) != rescaled_name, drop = FALSE]
        } else {
          stop("rescaled column already exists: ", rescaled_name,
               call. = FALSE)
        }
      }
      result[[rescaled_name]] <- basis_x
    }
  }
  if (!is.null(basis) && length(basis) > 1L && basis_index <= length(basis)) {
    stop("'basis' contains more names than the generated terms", call. = FALSE)
  }
  attr(result, "spline_knots") <- knot_map
  attr(result, "spline_local") <- local
  attr(result, "spline_rescale") <- rescale
  attr(result, "spline_bsepsilon") <- bsepsilon
  result
}
