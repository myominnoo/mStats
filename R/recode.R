# recode_vars: modelled on Stata's `recode`.

recode_vars <- function(data, ..., rules, generate = NULL, prefix = NULL) {
  check_data(data)
  positions <- select_columns(data, ...)
  if (!length(positions)) stop("name the variables to recode", call. = FALSE)
  if (!is.character(rules) || !length(rules)) {
    stop("`rules` must be text such as \"1/5 = 1\"", call. = FALSE)
  }
  parsed <- lapply(rules, parse_rule)

  if (!is.null(generate) && !is.null(prefix)) {
    stop("use `generate` or `prefix`, not both", call. = FALSE)
  }
  old <- names(data)[positions]
  new <- if (!is.null(generate)) generate else if (!is.null(prefix)) {
    paste0(prefix, old)
  }
  if (!is.null(new)) {
    if (length(new) != length(old)) {
      stop("`generate` needs one new name per variable", call. = FALSE)
    }
    check_new_names(new, names(data), length(new))
  } else new <- old

  results <- lapply(seq_along(positions), function(n) {
    apply_rules(data[[positions[n]]], old[n], parsed)
  })
  for (n in seq_along(new)) data[[new[n]]] <- results[[n]]
  data
}

# "old values = new value 'label'"
parse_rule <- function(rule) {
  fail <- function(why) {
    stop("cannot read rule \"", rule, "\": ", why, call. = FALSE)
  }
  parts <- regmatches(rule, regexec(
    "^\\s*\\(?\\s*([^=]+?)\\s*=\\s*([^ '\"()]+)\\s*(['\"](.*)['\"])?\\s*\\)?\\s*$",
    rule, perl = TRUE))[[1]]
  if (!length(parts)) fail("write it as \"old = new\"")
  number <- function(text) {
    value <- suppressWarnings(as.numeric(text))
    if (is.na(value)) fail(paste0("'", text, "' is not a number"))
    value
  }
  to <- if (parts[3] == ".") NA_real_ else number(parts[3])
  matches <- lapply(strsplit(parts[2], "\\s+")[[1]], function(token) {
    if (token %in% c("else", "*")) {
      return(function(x) rep(TRUE, length(x)))
    }
    if (token %in% c(".", "missing")) return(function(x) is.na(x))
    if (token == "nonmissing") return(function(x) !is.na(x))
    ends <- strsplit(token, "/", fixed = TRUE)[[1]]
    if (length(ends) > 2L) fail(paste0("'", token, "' is not a range"))
    bound <- function(text, x) {
      if (text == "min") return(suppressWarnings(min(x, na.rm = TRUE)))
      if (text == "max") return(suppressWarnings(max(x, na.rm = TRUE)))
      number(text)
    }
    # check the spelling now rather than when the rule is first applied
    for (end in ends) if (!end %in% c("min", "max")) number(end)
    function(x) {
      low <- bound(ends[1], x)
      high <- bound(ends[length(ends)], x)
      !is.na(x) & x >= low & x <= high
    }
  })
  list(matches = matches, to = to, label = parts[5])
}

apply_rules <- function(x, name, rules) {
  if (is.null(numeric_values(x))) {
    stop("variable '", name, "' is not numeric", call. = FALSE)
  }
  values <- as.numeric(unclass(x))
  result <- values
  done <- rep(FALSE, length(values))
  labels <- numeric()
  for (rule in rules) {
    hit <- rep(FALSE, length(values))
    for (match in rule$matches) hit <- hit | match(values)
    hit <- hit & !done
    result[hit] <- rule$to
    done <- done | hit
    if (nzchar(rule$label) && !is.na(rule$to)) {
      labels[rule$label] <- rule$to
    }
  }
  attr(result, "label") <- attr(x, "label", exact = TRUE)
  # old value labels no longer describe recoded values
  if (length(labels)) attr(result, "labels") <- labels
  result
}
