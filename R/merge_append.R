# merge_data and append_data: modelled on Stata's `merge` and `append`.

# What a column holds, for deciding whether two can be stacked.
value_family <- function(x) {
  class <- column_class(x)
  # 1 day and 1 hour must not become two equal numbers
  if (inherits(x, "difftime")) return(paste("difftime in", attr(x, "units")))
  if (class %in% c("numeric", "logical")) return("numeric")
  if (class %in% c("string", "factor")) return("text")
  class
}

# `y` stacked under `x`, keeping factor levels and labels.
bind_values <- function(x, y) {
  result <- if (is.factor(x) || is.factor(y)) {
    levels <- unique(c(levels(x), levels(y),
                       if (!is.factor(x)) as.character(x[!is.na(x)]),
                       if (!is.factor(y)) as.character(y[!is.na(y)])))
    factor(c(as.character(x), as.character(y)), levels = levels,
           ordered = is.ordered(x))
  } else if (inherits(x, "difftime")) {
    .difftime(c(unclass(x), unclass(y)), attr(x, "units"))
  } else if (column_class(x) %in% c("date", "datetime")) {
    c(x, y)
  } else if (column_class(x) == "other") {
    c(x, y)
  } else {
    c(as.vector(unclass(x)), as.vector(unclass(y)))
  }
  attr(result, "label") <- attr(x, "label", exact = TRUE)
  if (is.null(attr(result, "label", exact = TRUE))) {
    attr(result, "label") <- attr(y, "label", exact = TRUE)
  }
  labels <- attr(x, "labels", exact = TRUE)
  more <- attr(y, "labels", exact = TRUE)
  # the first data set's labels win, as in Stata
  labels <- c(labels, more[!more %in% labels])
  if (length(labels)) attr(result, "labels") <- labels
  result
}

# A column of missing values shaped like `x`.
missing_like <- function(x, n) take(x, rep(NA_integer_, n))

keep_class <- function(result, template) {
  class(result) <- setdiff(class(template), "grouped_df")
  attr(result, "label") <- attr(template, "label", exact = TRUE)
  result
}

new_frame <- function(columns, rows) {
  structure(columns, class = "data.frame", row.names = .set_row_names(rows))
}

append_data <- function(data, ..., generate = NULL, keep = NULL,
                        force = FALSE) {
  check_data(data)
  check_flags(list(force = force))
  others <- list(...)
  if (!length(others) || !all(vapply(others, is.data.frame, logical(1)))) {
    stop("give one or more data frames to append", call. = FALSE)
  }
  frames <- c(list(data), others)
  all_names <- unique(unlist(lapply(frames, names)))
  keep_quo <- rlang::enquo(keep)
  if (!rlang::quo_is_null(keep_quo)) {
    pool <- stats::setNames(as.list(seq_along(all_names)), all_names)
    all_names <- names(tidyselect::eval_select(keep_quo, pool))
  }
  if (!is.null(generate)) {
    check_generate(generate, stats::setNames(as.list(all_names), all_names))
  }
  sizes <- vapply(frames, nrow, integer(1))

  columns <- lapply(all_names, function(name) {
    result <- NULL
    done <- 0L
    for (n in seq_along(frames)) {
      x <- frames[[n]][[name]]
      if (!is.null(x)) {
        if (is.null(result)) {
          result <- bind_values(missing_like(x, done), x)
        } else if (value_family(x) == value_family(result)) {
          result <- bind_values(result, x)
        } else if (force) {
          warning("variable '", name, "': types differ, values set to ",
                  "missing", call. = FALSE)
          result <- bind_values(result, missing_like(result, sizes[n]))
        } else {
          stop("variable '", name, "' has different types; ",
               "use `force = TRUE`", call. = FALSE)
        }
      } else if (!is.null(result)) {
        result <- bind_values(result, missing_like(result, sizes[n]))
      }
      done <- done + sizes[n]
    }
    result
  })
  names(columns) <- all_names
  if (!is.null(generate)) {
    columns[[generate]] <- rep(seq_along(frames) - 1L, sizes)
  }
  keep_class(new_frame(columns, sum(sizes)), data)
}

merge_codes <- c("master only" = 1L, "using only" = 2L, "matched" = 3L,
                 "missing updated" = 4L, "nonmissing conflict" = 5L)

merge_words <- c(master = 1L, using = 2L, match = 3L, matched = 3L,
                 match_update = 4L, match_conflict = 5L)

result_codes <- function(x, what) {
  codes <- if (is.numeric(x)) x else merge_words[x]
  if (anyNA(codes) || !all(codes %in% 1:5)) {
    stop("`", what, "` takes \"master\", \"using\", \"match\", ",
         "\"match_update\", \"match_conflict\" or 1 to 5", call. = FALSE)
  }
  unname(codes)
}

merge_data <- function(data, using, by, type = c("1:1", "m:1", "1:m"),
                       keep = NULL, keepusing = NULL, generate = "_merge",
                       nogenerate = FALSE, update = FALSE, replace = FALSE,
                       assert = NULL, report = TRUE) {
  check_data(data)
  if (!is.data.frame(using)) {
    stop("`using` must be a data frame", call. = FALSE)
  }
  if (identical(type, "m:m")) {
    stop("m:m merges are not supported: Stata pairs rows by position, ",
         "which is rarely wanted", call. = FALSE)
  }
  type <- match.arg(type)
  check_flags(list(nogenerate = nogenerate, update = update,
                   replace = replace, report = report))
  if (replace && !update) stop("`replace` needs `update`", call. = FALSE)
  if (!nogenerate) check_generate(generate, data)

  keys <- names(tidyselect::eval_select(rlang::enquo(by), data))
  if (!length(keys)) stop("`by` must name the key variables", call. = FALSE)
  missing_keys <- setdiff(keys, names(using))
  if (length(missing_keys)) {
    stop("key '", missing_keys[1], "' is not in `using`", call. = FALSE)
  }
  for (key in keys) {
    if (value_family(data[[key]]) != value_family(using[[key]])) {
      stop("key '", key, "' has a different type in `using`", call. = FALSE)
    }
  }
  n <- nrow(data)
  m <- nrow(using)
  id <- group_id(lapply(keys, function(key) {
    both <- bind_values(data[[key]], using[[key]])
    if (is.factor(both)) as.character(both) else both
  }))
  left <- id[seq_len(n)]
  right <- id[n + seq_len(m)]
  if (type %in% c("1:1", "1:m") && anyDuplicated(left)) {
    stop("the key variables do not uniquely identify rows of `data`",
         call. = FALSE)
  }
  if (type %in% c("1:1", "m:1") && anyDuplicated(right)) {
    stop("the key variables do not uniquely identify rows of `using`",
         call. = FALSE)
  }

  # master rows in their order, each followed by its matches, then using only
  matches <- split(seq_len(m), factor(right, levels = seq_len(max(c(0L, id)))))
  found <- unname(matches[left])
  times <- pmax(1L, lengths(found))
  master_row <- rep(seq_len(n), times)
  using_row <- unlist(lapply(found, function(f) {
    if (length(f)) f else NA_integer_
  }), use.names = FALSE)
  alone <- which(!right %in% left)
  master_row <- c(master_row, rep(NA_integer_, length(alone)))
  using_row <- c(as.integer(using_row), alone)
  # as.integer: ifelse() on no rows would give an empty logical
  code <- as.integer(
    ifelse(is.na(master_row), 2L, ifelse(is.na(using_row), 1L, 3L)))

  using_names <- setdiff(names(using), keys)
  keep_quo <- rlang::enquo(keepusing)
  if (!rlang::quo_is_null(keep_quo)) {
    using_names <- setdiff(names(tidyselect::eval_select(keep_quo, using)),
                           keys)
  }

  # picks each row's value from the master or the using data
  pick <- function(x, y, from_using) {
    both <- bind_values(x, y)
    take(both, ifelse(from_using, n + using_row, master_row))
  }
  columns <- lapply(names(data), function(name) {
    x <- data[[name]]
    if (name %in% keys) return(pick(x, using[[name]], is.na(master_row)))
    if (!name %in% using_names) return(take(x, master_row))
    y <- using[[name]]
    if (value_family(x) != value_family(y)) {
      stop("variable '", name, "' has a different type in `using`",
           call. = FALSE)
    }
    from_using <- is.na(master_row)
    if (update) {
      a <- as.character(x[master_row])
      b <- as.character(y[using_row])
      empty <- function(v) is.na(v) | v == ""
      both <- code >= 3L
      filled <- both & empty(a) & !empty(b)
      differ <- both & !empty(a) & !empty(b) & a != b
      from_using <- from_using | filled | (replace & differ)
      # a conflict outranks an update
      code[filled & code == 3L] <<- 4L
      code[differ] <<- 5L
    }
    pick(x, y, from_using)
  })
  names(columns) <- names(data)
  for (name in setdiff(using_names, names(data))) {
    columns[[name]] <- take(using[[name]], using_row)
  }

  counts <- tabulate(code, nbins = 5L)
  if (!is.null(assert)) {
    bad <- sum(!code %in% result_codes(assert, "assert"))
    if (bad) {
      stop("assert failed: ", bad, " rows have other merge results",
           call. = FALSE)
    }
  }
  if (report) {
    shown <- which(counts > 0 | seq_along(counts) <= 3L)
    words <- c("not matched, from data", "not matched, from using",
               "matched", "missing updated", "nonmissing conflict")
    message(paste0(formatC(words[shown], width = -26),
                   formatC(counts[shown], width = 8), collapse = "\n"))
  }
  if (!nogenerate) {
    columns[[generate]] <- structure(code, labels = merge_codes)
  }
  result <- keep_class(new_frame(columns, length(code)), data)
  if (!is.null(keep)) {
    wanted <- which(code %in% result_codes(keep, "keep"))
    result <- keep_class(take_rows(result, wanted), data)
  }
  result
}
