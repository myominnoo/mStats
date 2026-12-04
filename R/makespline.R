# Generate linear spline basis columns, modelled on Stata's makespline linear.

makespline <- function(data, ..., knots = NULL, nknots = 3, basis = NULL) {
  check_data(data)
  selected <- select_columns(data, ...)
  if (!length(selected)) stop("select at least one variable", call. = FALSE)
  if (is.null(knots)) {
    if (!is.numeric(nknots) || length(nknots) != 1L || is.na(nknots) ||
        !is.finite(nknots) || nknots < 0 || nknots != floor(nknots)) {
      stop("'nknots' must be one nonnegative integer", call. = FALSE)
    }
  } else if (!is.numeric(knots) || is.complex(knots) || !length(knots) ||
             any(!is.finite(knots))) {
    stop("'knots' must contain finite numeric values", call. = FALSE)
  }
  if (!is.null(basis) && (!is.character(basis) || length(basis) != 1L ||
                          is.na(basis) || !nzchar(basis))) {
    stop("'basis' must be one nonempty character prefix", call. = FALSE)
  }

  result <- data
  knot_map <- list()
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
    current_knots <- if (is.null(knots)) {
      if (nknots) unique(unname(stats::quantile(
        values, probs = seq_len(nknots) / (nknots + 1), type = 2
      ))) else numeric()
    } else sort(unique(knots))
    if (any(current_knots <= min(values) | current_knots >= max(values))) {
      stop("knots must lie strictly inside the observed range of '",
           names(data)[i], "'", call. = FALSE)
    }
    knot_map[[names(data)[i]]] <- current_knots
    prefix <- if (is.null(basis)) names(data)[i] else if (length(selected) == 1L) {
      basis
    } else paste(basis, names(data)[i], sep = "_")
    columns <- lapply(seq_along(current_knots), function(k) {
      pmax(x - current_knots[k], 0)
    })
    new_names <- paste0(prefix, "_1_", seq_along(current_knots))
    if (any(new_names %in% names(result))) {
      stop("generated spline column already exists: ",
           paste(new_names[new_names %in% names(result)], collapse = ", "),
           call. = FALSE)
    }
    for (k in seq_along(columns)) result[[new_names[k]]] <- columns[[k]]
  }
  attr(result, "spline_knots") <- knot_map
  result
}
