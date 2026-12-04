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
