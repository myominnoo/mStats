# stset and stsplit: declaring and splitting survival-time data, as in Stata.
# The declared data carry the columns `_t0`, `_t`, `_d`, `_st`, `_origin` and,
# with an id, `_id`; the other settings are kept as an attribute.

# a variable, a constant or an expression of variables, one value per row
row_values <- function(data, quo, name, default) {
  if (rlang::quo_is_null(quo)) return(rep(default, nrow(data)))
  frame <- plain_frame(data, names(data))
  value <- rlang::eval_tidy(quo, frame)
  if (!length(value) %in% c(1L, nrow(data))) {
    stop("'", name, "' must give one value or one per row", call. = FALSE)
  }
  rep_len(as.numeric(unclass(value)), nrow(data))
}

stset <- function(data, time, failure = NULL, failure_values = NULL,
                  id = NULL, enter = NULL, origin = NULL, scale = 1,
                  exit = NULL, time0 = NULL) {
  check_data(data)
  if (!is.numeric(scale) || length(scale) != 1L || !isTRUE(scale > 0)) {
    stop("'scale' must be a positive number", call. = FALSE)
  }
  time_at <- epi_column(data, rlang::enquo(time), "time")
  time <- as.numeric(unclass(data[[time_at]]))
  failure_at <- some_columns(data, rlang::enquo(failure))
  id_at <- some_columns(data, rlang::enquo(id))
  if (length(failure_at) > 1L || length(id_at) > 1L) {
    stop("'failure' and 'id' name one variable each", call. = FALSE)
  }
  if (length(id_at) && !length(failure_at)) {
    stop("'id' needs 'failure'", call. = FALSE)
  }
  if (length(failure_at)) {
    code <- plain_column(data[[failure_at]])
    event <- if (!is.null(failure_values)) {
      code %in% failure_values
    } else !is.na(code) & code != 0
  } else {
    if (!is.null(failure_values)) {
      stop("'failure_values' needs 'failure'", call. = FALSE)
    }
    event <- rep(TRUE, nrow(data))
  }
  start <- row_values(data, rlang::enquo(origin), "origin", 0)
  entry <- row_values(data, rlang::enquo(enter), "enter", NA_real_)
  last <- row_values(data, rlang::enquo(exit), "exit", Inf)
  has_enter <- !rlang::quo_is_null(rlang::enquo(enter))
  subject <- if (length(id_at)) plain_column(data[[id_at]])
  has_time0 <- !rlang::quo_is_null(rlang::enquo(time0))
  start_of_record <- row_values(data, rlang::enquo(time0), "time0", NA_real_)

  t <- (pmin(time, last) - start) / scale
  # follow-up begins at the origin, or at entry if that is later
  begin <- rep(0, nrow(data))
  if (has_enter) begin <- pmax(0, (entry - start) / scale)
  if (has_time0) {
    begin <- pmax(begin, (start_of_record - start) / scale)
  }
  used <- !is.na(t) & !is.na(begin)
  event <- event & !(time > last) %in% TRUE
  if (!is.null(subject)) {
    used <- used & !is.na(subject) & !(is.character(subject) & subject %in% "")
    rows <- which(used)
    rows <- rows[order(subject[rows], t[rows], method = "radix")]
    if (any(duplicated(data.frame(subject[rows], t[rows])))) {
      stop("an id has two records ending at the same time", call. = FALSE)
    }
    same <- c(FALSE, subject[rows][-1] == subject[rows][-length(rows)])
    previous <- c(0, t[rows][-length(rows)])
    # without `time0`, a record starts where the subject's last one ended
    if (!has_time0) {
      begin[rows] <- ifelse(same, pmax(begin[rows], previous), begin[rows])
    }
    # by default nothing after a subject's first failure counts; giving
    # `exit` replaces that rule, as in Stata
    ahead <- event[rows] & t[rows] > begin[rows]
    earlier <- stats::ave(as.numeric(ahead), match(subject[rows],
                                                   subject[rows]),
                          FUN = function(v) cumsum(v) - v)
    if (rlang::quo_is_null(rlang::enquo(exit))) {
      used[rows[earlier > 0]] <- FALSE
    }
  }
  used <- used & t > begin
  data[["_st"]] <- as.integer(used)
  data[["_d"]] <- ifelse(used, as.integer(event), NA_integer_)
  data[["_t"]] <- ifelse(used, t, NA_real_)
  data[["_t0"]] <- ifelse(used, begin, NA_real_)
  data[["_origin"]] <- start
  if (!is.null(subject)) data[["_id"]] <- subject
  attr(data, "stset") <- list(
    time = names(data)[time_at],
    failure = if (length(failure_at)) names(data)[failure_at],
    id = if (length(id_at)) names(data)[id_at], scale = scale)
  data
}

# the survival columns of declared data, restricted to rows in use
st_data <- function(data) {
  check_data(data)
  needed <- c("_t0", "_t", "_d", "_st")
  if (!all(needed %in% names(data))) {
    stop("the data are not declared as survival data; use stset() first",
         call. = FALSE)
  }
  list(t0 = data[["_t0"]], t = data[["_t"]], d = data[["_d"]],
       use = data[["_st"]] %in% 1 & !is.na(data[["_t"]]),
       id = data[["_id"]])
}

stsplit <- function(data, newvar, at = NULL, every = NULL, after = NULL,
                    trim = FALSE) {
  st <- st_data(data)
  check_flags(list(trim = trim))
  info <- attr(data, "stset")
  if (is.null(info) || is.null(st$id)) {
    stop("stsplit() needs data declared by stset() with an id", call. = FALSE)
  }
  name <- as.character(rlang::ensym(newvar))
  if (name %in% names(data)) {
    stop("variable '", name, "' already exists", call. = FALSE)
  }
  if (is.null(at) == is.null(every)) {
    stop("give 'at' or 'every'", call. = FALSE)
  }
  if (!is.null(every)) {
    check_numbers(every)
    if (every <= 0) stop("'every' must be positive", call. = FALSE)
  } else if (!is.numeric(at) || !length(at) || anyNA(at)) {
    stop("'at' must be numbers", call. = FALSE)
  }
  origin <- data[["_origin"]]
  # the split time scale is analysis time unless `after` gives another zero
  quo <- rlang::enquo(after)
  shift <- if (rlang::quo_is_null(quo)) {
    rep(0, nrow(data))
  } else {
    (origin - row_values(data, quo, "after", 0)) / info$scale
  }
  from <- st$t0 + shift
  to <- st$t + shift
  cuts <- if (!is.null(every)) {
    highest <- max(c(0, to[st$use]), na.rm = TRUE)
    seq(every, max(every, highest + every), by = every)
  } else sort(unique(at))
  split <- st$use & !is.na(shift)
  pieces <- lapply(seq_len(nrow(data)), function(i) {
    if (!split[i]) return(c(0, 0))
    inside <- cuts[cuts > from[i] & cuts < to[i]]
    edges <- c(from[i], inside, to[i])
    cbind(edges[-length(edges)], edges[-1])
  })
  count <- vapply(pieces, function(p) if (is.matrix(p)) nrow(p) else 1L, 1L)
  rows <- rep(seq_len(nrow(data)), count)
  result <- take_rows(data, rows)
  bounds <- do.call(rbind, lapply(pieces, function(p) matrix(p, ncol = 2)))
  last <- c(rows[-1] != rows[-length(rows)], TRUE)
  active <- split[rows]
  result[["_t0"]][active] <- (bounds[, 1] - shift[rows])[active]
  result[["_t"]][active] <- (bounds[, 2] - shift[rows])[active]
  earlier <- active & !last
  result[["_d"]][earlier] <- 0L
  result[[info$time]][earlier] <-
    (result[["_t"]] * info$scale + origin[rows])[earlier]
  if (!is.null(info$failure)) result[[info$failure]][earlier] <- NA
  # each record is labelled with the largest cut at or below its start
  lower <- c(0, cuts)[findInterval(bounds[, 1] + 1e-10, cuts) + 1L]
  lower[!active] <- NA
  result[[name]] <- lower
  if (trim && !is.null(at)) {
    outside <- active & (bounds[, 2] <= min(cuts) + 1e-10 |
                           bounds[, 1] >= max(cuts) - 1e-10)
    result[["_st"]][outside] <- 0L
    for (column in c("_t0", "_t", "_d", name)) {
      result[[column]][outside] <- NA
    }
  }
  attr(result, "stset") <- info
  result
}
