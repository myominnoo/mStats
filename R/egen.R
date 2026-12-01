# egen: modelled on Stata's `egen`.
#
# Each expression is evaluated one group at a time in a data mask where the
# names of Stata's egen functions take precedence over base R.

egen <- function(data, ..., by = NULL) {
  check_data(data)
  expressions <- rlang::enquos(...)
  check_new_names(names(expressions), names(data), length(expressions))
  by_columns <- by_positions(data, rlang::enquo(by))
  sets <- row_sets(data, by_columns)

  for (n in seq_along(expressions)) {
    name <- names(expressions)[n]
    pieces <- lapply(sets, function(rows) {
      mask <- take_rows(data, rows)
      value <- rlang::eval_tidy(
        rlang::quo_set_env(expressions[[n]],
                           egen_functions(rlang::quo_get_env(
                             expressions[[n]]), length(rows))),
        data = mask)
      if (!length(value) %in% c(1L, length(rows))) {
        stop("`", name, "` gave a result of length ", length(value),
             " for ", length(rows), " rows", call. = FALSE)
      }
      if (length(value) == 1L) value <- rep(value, length(rows))
      # a new variable does not inherit the labels of the ones it came from
      attr(value, "label") <- NULL
      attr(value, "labels") <- NULL
      value
    })
    data[[name]] <- if (length(pieces)) {
      do.call(c, pieces)[order(unlist(sets))]
    } else logical()
  }
  data
}

check_new_names <- function(new, existing, count) {
  if (count && (is.null(new) || any(!nzchar(new)))) {
    stop("give every new variable a name, as in `total = rowtotal(a, b)`",
         call. = FALSE)
  }
  taken <- c(new[new %in% existing], new[duplicated(new)])
  if (length(taken)) {
    stop("variable '", taken[1], "' already exists", call. = FALSE)
  }
}

by_positions <- function(data, quo) {
  if (rlang::quo_is_null(quo)) {
    keys <- group_rows(data)$keys
    return(match(names(keys), names(data)))
  }
  if (inherits(data, "grouped_df")) {
    stop("use either `by` or grouped data, not both", call. = FALSE)
  }
  unname(tidyselect::eval_select(quo, data))
}

# The rows of every combination of the `by` columns, in sorted order.
row_sets <- function(data, by_columns) {
  if (!length(by_columns)) {
    return(if (nrow(data)) list(seq_len(nrow(data))) else list())
  }
  id <- group_id(lapply(by_columns, function(i) data[[i]]))
  unname(split(seq_len(nrow(data)), id))
}

# Numbers rows by their combination of values: equal rows share a number, and
# numbers follow the sorted order, with missing values last.
group_id <- function(columns) {
  if (!length(columns)) return(integer())
  codes <- lapply(columns, function(x) {
    values <- if (is.factor(x)) as.integer(x) else as.vector(unclass(x))
    if (is.character(values)) values <- valid_text(values)
    match(values, sort(unique(values), method = "radix", na.last = TRUE))
  })
  order <- do.call(order, codes)
  changed <- logical(length(order))
  for (code in codes) {
    sorted <- code[order]
    changed <- changed | c(TRUE, sorted[-1L] != sorted[-length(sorted)])[
      seq_along(sorted)]
  }
  id <- integer(length(order))
  id[order] <- cumsum(changed)
  id
}

# The functions available inside egen() expressions.
egen_functions <- function(parent, size) {
  present <- function(x) x[!is.na(x)]
  from_present <- function(x, f, at_least = 1L) {
    x <- present(x)
    if (length(x) >= at_least) f(x) else NA_real_
  }
  rows <- function(...) {
    columns <- list(...)
    if (!length(columns)) stop("row functions need variables", call. = FALSE)
    matrix(unlist(lapply(columns, function(x) as.numeric(unclass(x)))),
           ncol = length(columns))
  }
  by_row <- function(m, f) {
    vapply(seq_len(nrow(m)), function(i) f(m[i, ]), numeric(1))
  }

  functions <- list(
    # constant within group
    mean = function(x) from_present(x, base::mean),
    median = function(x) from_present(x, stats::median),
    sd = function(x) from_present(x, stats::sd, 2L),
    max = function(x) from_present(x, base::max),
    min = function(x) from_present(x, base::min),
    total = function(x, missing = FALSE) {
      if (missing && !length(present(x))) NA_real_ else sum(present(x))
    },
    count = function(x) length(present(x)),
    pctile = function(x, p = 50) from_present(x, function(v) percentile(v, p)),
    iqr = function(x) {
      from_present(x, function(v) percentile(v, 75) - percentile(v, 25))
    },
    skew = function(x) from_present(x, skewness_of, 2L),
    kurt = function(x) from_present(x, kurtosis_of, 2L),
    mode = function(x) {
      x <- present(x)
      if (!length(x)) return(NA)
      values <- unique(x)
      counts <- tabulate(match(x, values))
      best <- values[counts == base::max(counts)]
      # as in Stata, no single mode gives a missing value
      if (length(best) == 1L) best else x[NA_integer_]
    },
    pc = function(x, prop = FALSE) {
      x / sum(present(x)) * if (prop) 1 else 100
    },
    std = function(x, mean = 0, sd = 1) {
      (x - base::mean(present(x))) / stats::sd(present(x)) * sd + mean
    },
    seq = function(from = 1L, to = NULL, block = 1L) {
      if (is.null(to)) to <- from + ceiling(size / block) - 1L
      rep_len(rep(from:to, each = block), size)
    },
    rank = function(x, field = FALSE, track = FALSE, unique = FALSE) {
      method <- if (field || track) "min" else if (unique) "first" else
        "average"
      as.numeric(base::rank(if (field) -x else x, na.last = "keep",
                            ties.method = method))
    },
    cut = function(x, at, icodes = FALSE) {
      i <- findInterval(x, at)
      i[i == 0L | i == length(at)] <- NA
      if (icodes) i - 1L else at[i]
    },
    # identifiers
    group = function(..., missing = FALSE) {
      columns <- list(...)
      id <- group_id(columns)
      if (!missing) {
        incomplete <- Reduce(`|`, lapply(columns, is.na))
        id[incomplete] <- NA
        id <- match(id, sort(unique(id)))
      }
      id
    },
    tag = function(..., missing = FALSE) {
      columns <- list(...)
      first <- !duplicated(group_id(columns))
      if (!missing) first <- first & !Reduce(`|`, lapply(columns, is.na))
      as.integer(first)
    },
    # across variables, row by row
    rowtotal = function(..., missing = FALSE) {
      m <- rows(...)
      total <- rowSums(m, na.rm = TRUE)
      if (missing) total[rowSums(!is.na(m)) == 0] <- NA
      total
    },
    rowmean = function(...) {
      by_row(rows(...), function(v) from_present(v, base::mean))
    },
    rowmedian = function(...) {
      by_row(rows(...), function(v) from_present(v, stats::median))
    },
    rowmin = function(...) {
      by_row(rows(...), function(v) from_present(v, base::min))
    },
    rowmax = function(...) {
      by_row(rows(...), function(v) from_present(v, base::max))
    },
    rowsd = function(...) {
      by_row(rows(...), function(v) from_present(v, stats::sd, 2L))
    },
    rowfirst = function(...) {
      by_row(rows(...), function(v) present(v)[1])
    },
    rowlast = function(...) {
      by_row(rows(...), function(v) rev(present(v))[1])
    },
    rowmiss = function(...) as.integer(rowSums(is.na(rows(...)))),
    rownonmiss = function(...) as.integer(rowSums(!is.na(rows(...)))),
    anycount = function(..., values) {
      m <- rows(...)
      as.integer(rowSums(matrix(m %in% values, nrow(m))))
    },
    anymatch = function(..., values) {
      m <- rows(...)
      as.integer(rowSums(matrix(m %in% values, nrow(m))) > 0)
    },
    concat = function(..., punct = "") {
      parts <- lapply(list(...), function(x) {
        text <- if (is.numeric(x)) format_values(x) else as.character(x)
        text[is.na(text)] <- ""
        text
      })
      do.call(paste, c(parts, sep = punct))
    }
  )
  list2env(functions, parent = parent)
}
