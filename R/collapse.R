# collapse_data: modelled on Stata's `collapse`.

collapse_data <- function(data, ..., by = NULL, cw = FALSE) {
  check_data(data)
  check_flags(list(cw = cw))
  expressions <- rlang::enquos(...)
  if (!length(expressions)) {
    stop("give at least one statistic, as in `m = mean(x)`", call. = FALSE)
  }
  names <- names(expressions)
  for (n in which(!nzchar(names))) {
    # a bare variable means its mean, under the same name, as in Stata
    if (!rlang::quo_is_symbol(expressions[[n]])) {
      stop("name each computed statistic, as in `m = mean(x)`", call. = FALSE)
    }
    names[n] <- rlang::as_name(expressions[[n]])
    expressions[[n]] <- rlang::new_quosure(
      rlang::call2("mean", rlang::quo_get_expr(expressions[[n]])),
      rlang::quo_get_env(expressions[[n]]))
  }
  by_columns <- by_positions(data, rlang::enquo(by))
  taken <- c(names[duplicated(names)], intersect(names, names(data)[by_columns]))
  if (length(taken)) {
    stop("variable '", taken[1], "' would appear twice", call. = FALSE)
  }
  if (cw) {
    used <- intersect(unlist(lapply(expressions, function(q) {
      all.vars(rlang::quo_get_expr(q))
    })), names(data))
    complete <- rep(TRUE, nrow(data))
    for (name in used) complete <- complete & !is.na(data[[name]])
    data <- data[complete, , drop = FALSE]
  }
  sets <- if (length(by_columns)) {
    row_sets(data, by_columns)
  } else list(seq_len(nrow(data)))

  values <- lapply(seq_along(expressions), function(n) {
    pieces <- lapply(sets, function(rows) {
      quo <- expressions[[n]]
      quo <- rlang::quo_set_env(
        quo, collapse_functions(rlang::quo_get_env(quo), data))
      value <- rlang::eval_tidy(quo, data = take_rows(data, rows))
      if (length(value) != 1L) {
        stop("`", names[n], "` must give one value per group", call. = FALSE)
      }
      value
    })
    if (length(pieces)) do.call(c, pieces) else numeric()
  })
  names(values) <- names
  first <- vapply(sets, function(rows) rows[1], integer(1))
  keys <- lapply(by_columns, function(i) take(data[[i]], first))
  names(keys) <- base::names(data)[by_columns]
  result <- new_frame(c(keys, values), length(sets))
  keep_class(result, data)
}

# Stata's collapse statistics, which take precedence over base R inside
# collapse_data().
collapse_functions <- function(parent, full) {
  present <- function(x) x[!is.na(x)]
  of <- function(f, at_least = 1L) {
    force(f)
    force(at_least)
    function(x) {
      x <- present(x)
      if (length(x) >= at_least) f(x) else NA_real_
    }
  }
  functions <- list(
    mean = of(base::mean),
    median = of(function(x) percentile(x, 50)),
    sd = of(stats::sd, 2L),
    semean = of(function(x) stats::sd(x) / sqrt(length(x)), 2L),
    sebinomial = of(function(x) {
      p <- base::mean(x)
      if (any(x < 0 | x > 1)) NA_real_ else sqrt(p * (1 - p) / length(x))
    }),
    sepoisson = of(function(x) {
      if (any(x < 0)) NA_real_ else sqrt(base::mean(x) / length(x))
    }),
    sum = function(x) base::sum(present(x)),
    rawsum = function(x) base::sum(present(x)),
    count = function(x) length(present(x)),
    percent = function(x) {
      expression <- substitute(x)
      whole <- eval(expression, full, parent)
      100 * length(present(x)) / length(present(whole))
    },
    max = of(base::max),
    min = of(base::min),
    iqr = of(function(x) percentile(x, 75) - percentile(x, 25)),
    first = function(x) x[1],
    last = function(x) x[length(x)],
    firstnm = function(x) present(x)[1],
    lastnm = function(x) rev(present(x))[1]
  )
  percentile_at <- function(p) {
    force(p)
    of(function(x) percentile(x, p))
  }
  for (p in 1:99) functions[[paste0("p", p)]] <- percentile_at(p)
  list2env(functions, parent = parent)
}
