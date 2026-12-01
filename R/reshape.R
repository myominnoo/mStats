# reshape_long and reshape_wide: modelled on Stata's `reshape`.

# A stub such as "inc" or "x@r": the j value goes where the "@" is.
split_stub <- function(stub) {
  at <- regexpr("@", stub, fixed = TRUE)
  if (at < 0L) return(list(before = stub, after = "", name = stub))
  before <- substr(stub, 1L, at - 1L)
  after <- substring(stub, at + 1L)
  list(before = before, after = after, name = paste0(before, after))
}

check_stubs <- function(stubs) {
  if (!is.character(stubs) || !length(stubs) || anyNA(stubs)) {
    stop("`stubs` must be variable name stems as text", call. = FALSE)
  }
  lapply(stubs, split_stub)
}

reshape_long <- function(data, stubs, i, j = "j", string = FALSE) {
  check_data(data)
  check_flags(list(string = string))
  parts <- check_stubs(stubs)
  ids <- unname(tidyselect::eval_select(rlang::enquo(i), data))
  if (!length(ids)) stop("`i` must name the identifier", call. = FALSE)
  if (anyDuplicated(group_id(lapply(ids, function(n) data[[n]])))) {
    stop("`i` does not uniquely identify the observations", call. = FALSE)
  }

  # which columns belong to which stub, and with what j value
  found <- lapply(parts, function(part) {
    candidates <- names(data)[-ids]
    middle <- nchar(candidates) - nchar(part$before) - nchar(part$after)
    hit <- startsWith(candidates, part$before) &
      endsWith(candidates, part$after) & middle > 0L
    values <- substr(candidates, nchar(part$before) + 1L,
                     nchar(candidates) - nchar(part$after))
    if (!string) hit <- hit & grepl("^[0-9]+$", values)
    if (!any(hit)) {
      stop("no variables found for stub '", part$name, "'",
           if (!string) " with numeric suffixes (see `string = TRUE`)",
           call. = FALSE)
    }
    stats::setNames(candidates[hit], values[hit])
  })
  levels <- unique(unlist(lapply(found, names)))
  numeric_j <- all(grepl("^[0-9]+$", levels))
  levels <- if (numeric_j) {
    levels[order(as.numeric(levels))]
  } else sort(levels, method = "radix")

  new <- c(j, vapply(parts, `[[`, character(1), "name"))
  rest <- setdiff(names(data), c(names(data)[ids], unlist(found)))
  check_new_names(new, c(names(data)[ids], rest), length(new))

  n <- nrow(data)
  sorted <- order(group_id(lapply(ids, function(c) data[[c]])))
  row <- rep(sorted, each = length(levels))
  level <- rep(seq_along(levels), times = n)

  columns <- take_rows(data, row, ids)
  columns[[j]] <- if (numeric_j) {
    as.numeric(levels)[level]
  } else levels[level]
  for (name in rest) columns[[name]] <- take(data[[name]], row)
  for (s in seq_along(parts)) {
    sources <- found[[s]]
    template <- data[[sources[1]]]
    stacked <- NULL
    for (value in levels) {
      source <- sources[value]
      column <- if (is.na(source)) {
        missing_like(template, n)
      } else data[[source]]
      if (value_family(column) != value_family(template)) {
        stop("variables for stub '", parts[[s]]$name,
             "' have different types", call. = FALSE)
      }
      stacked <- if (is.null(stacked)) column else bind_values(stacked, column)
    }
    # stacked is ordered by level then row; pick each (row, level) pair
    columns[[parts[[s]]$name]] <- take(stacked, (level - 1L) * n + row)
  }
  keep_class(new_frame(unclass(columns)[seq_along(columns)], length(row)),
             data)
}

reshape_wide <- function(data, stubs, i, j) {
  check_data(data)
  parts <- check_stubs(stubs)
  ids <- unname(tidyselect::eval_select(rlang::enquo(i), data))
  j_column <- unname(tidyselect::eval_select(rlang::enquo(j), data))
  if (!length(ids) || length(j_column) != 1L) {
    stop("name the identifier in `i` and one variable in `j`", call. = FALSE)
  }
  stub_names <- vapply(parts, `[[`, character(1), "name")
  absent <- setdiff(stub_names, names(data))
  if (length(absent)) {
    stop("variable '", absent[1], "' not found", call. = FALSE)
  }
  j_values <- data[[j_column]]
  j_text <- if (is.numeric(j_values)) {
    format_values(as.vector(unclass(j_values)))
  } else as.character(j_values)
  if (anyNA(j_values) || any(j_text == "")) {
    stop("`j` has missing values", call. = FALSE)
  }
  id <- group_id(lapply(ids, function(n) data[[n]]))
  if (anyDuplicated(group_id(list(id, j_text)))) {
    stop("values of `j` are not unique within `i`", call. = FALSE)
  }
  first <- match(seq_len(max(c(0L, id))), id)
  rest <- setdiff(seq_along(data),
                  c(ids, j_column, match(stub_names, names(data))))
  for (n in rest) {
    x <- data[[n]]
    expected <- x[first][id]
    same <- (is.na(x) & is.na(expected)) |
      (!is.na(x) & !is.na(expected) & x == expected)
    if (!all(same)) {
      stop("variable '", names(data)[n], "' is not constant within `i`",
           call. = FALSE)
    }
  }
  levels <- j_text[!duplicated(j_text)]
  levels <- levels[order(j_values[!duplicated(j_text)])]

  columns <- take_rows(data, first, ids)
  for (value in levels) {
    rows <- which(j_text == value)
    at <- rows[match(seq_along(first), id[rows])]
    for (part in parts) {
      name <- paste0(part$before, value, part$after)
      check_new_names(name, names(columns), 1L)
      columns[[name]] <- take(data[[part$name]], at)
    }
  }
  for (n in rest) {
    check_new_names(names(data)[n], names(columns), 1L)
    columns[[names(data)[n]]] <- take(data[[n]], first)
  }
  keep_class(new_frame(unclass(columns)[seq_along(columns)], length(first)),
             data)
}
