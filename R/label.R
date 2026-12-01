# Labels, encode and decode: modelled on Stata's `label`, `encode` and
# `decode`. Labels are stored as the "label" and "labels" attributes that
# `haven` and `labelled` use.

label_data <- function(data, label) {
  check_data(data)
  attr(data, "label") <- check_label(label)
  data
}

label_variable <- function(data, ...) {
  check_data(data)
  labels <- list(...)
  if (length(labels) && (is.null(names(labels)) ||
                         any(!nzchar(names(labels))))) {
    stop("write labels as `variable = \"text\"`", call. = FALSE)
  }
  unknown <- setdiff(names(labels), names(data))
  if (length(unknown)) {
    stop("variable '", unknown[1], "' not found", call. = FALSE)
  }
  for (name in names(labels)) {
    attr(data[[name]], "label") <- check_label(labels[[name]])
  }
  data
}

# NULL or "" removes a label
check_label <- function(label) {
  if (is.null(label) || identical(label, "")) return(NULL)
  if (!is.character(label) || length(label) != 1L || is.na(label)) {
    stop("a label must be a single piece of text", call. = FALSE)
  }
  label
}

label_define <- function(...) {
  values <- c(...)
  if (!length(values) || is.null(names(values)) ||
      any(!nzchar(names(values)))) {
    stop("name every value, as in `label_define(male = 1, female = 2)`",
         call. = FALSE)
  }
  if (!is.numeric(values) || anyNA(values) || any(values != round(values))) {
    stop("labelled values must be whole numbers", call. = FALSE)
  }
  if (anyDuplicated(values)) {
    stop("each value can be labelled only once", call. = FALSE)
  }
  values[order(values)]
}

label_values <- function(data, ..., labels) {
  check_data(data)
  positions <- select_columns(data, ...)
  if (!length(positions)) stop("name the variables to label", call. = FALSE)
  if (!is.null(labels)) labels <- label_define(labels)
  for (i in positions) {
    if (!is.null(labels) &&
        !column_class(data[[i]]) %in% c("numeric", "logical")) {
      stop("variable '", names(data)[i], "' is not numeric", call. = FALSE)
    }
    column <- data[[i]]
    # a haven column without labels would be an inconsistent object
    if (is.null(labels) && inherits(column, "haven_labelled")) {
      class(column) <- NULL
    }
    attr(column, "labels") <- labels
    data[[i]] <- column
  }
  data
}

encode <- function(data, var, generate, labels = NULL, noextend = FALSE) {
  check_data(data)
  check_flags(list(noextend = noextend))
  position <- one_column(data, rlang::enquo(var))
  x <- data[[position]]
  if (column_class(x) != "string") {
    stop("`encode` needs a string variable", call. = FALSE)
  }
  check_generate(generate, data)
  text <- valid_text(as.character(unclass(x)))
  text[text %in% ""] <- NA
  known <- if (is.null(labels)) numeric() else label_define(labels)
  new <- sort(setdiff(unique(text[!is.na(text)]), names(known)),
              method = "radix")
  if (length(new) && !noextend) {
    start <- max(c(0, known))
    known <- c(known, stats::setNames(start + seq_along(new), new))
  }
  storage.mode(known) <- "integer"
  result <- unname(known[match(text, names(known))])
  attr(result, "label") <- attr(x, "label", exact = TRUE)
  attr(result, "labels") <- known
  data[[generate]] <- result
  data
}

decode <- function(data, var, generate) {
  check_data(data)
  position <- one_column(data, rlang::enquo(var))
  x <- data[[position]]
  check_generate(generate, data)
  result <- if (is.factor(x)) {
    as.character(x)
  } else {
    labels <- attr(x, "labels", exact = TRUE)
    if (is.null(labels) || column_class(x) == "string") {
      stop("`decode` needs a numeric variable with value labels",
           call. = FALSE)
    }
    text <- label_of(as.vector(unclass(x)), labels)
    # a value without a label, or a missing value, has no text
    text[!nzchar(text)] <- NA
    text
  }
  attr(result, "label") <- attr(x, "label", exact = TRUE)
  data[[generate]] <- result
  data
}

one_column <- function(data, quo) {
  position <- unname(tidyselect::eval_select(quo, data))
  if (length(position) != 1L) stop("name one variable", call. = FALSE)
  position
}

check_generate <- function(generate, data) {
  if (!is.character(generate) || length(generate) != 1L || is.na(generate) ||
      !nzchar(generate)) {
    stop("`generate` must give the new variable's name", call. = FALSE)
  }
  check_new_names(generate, names(data), 1L)
}
