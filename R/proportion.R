# Category proportions, modelled on Stata's `proportion`.

proportion_categories <- function(x) {
  observed <- unique(as.character(x[!is.na(x)]))
  if (is.factor(x)) {
    return(levels(x)[levels(x) %in% observed])
  }
  if (is.numeric(x)) {
    return(as.character(sort(unique(x[!is.na(x)]))))
  }
  sort(observed)
}

proportion_value_label <- function(x, value) {
  labels <- attr(x, "labels", exact = TRUE)
  if (!is.null(labels) && length(labels) && !is.null(names(labels))) {
    label <- names(labels)[match(as.character(value),
                                 as.character(unname(labels)))]
    if (length(label) && !is.na(label) && nzchar(label)) return(label)
  }
  as.character(value)
}

proportion_logit_interval <- function(p, se, df, level) {
  if (df < 1L || p <= 0 || p >= 1 || !is.finite(se)) {
    return(c(lower = NA_real_, upper = NA_real_))
  }
  critical <- stats::qt(1 - (1 - level / 100) / 2, df = df)
  half <- critical * se / (p * (1 - p))
  c(lower = stats::plogis(stats::qlogis(p) - half),
    upper = stats::plogis(stats::qlogis(p) + half))
}

proportion_ci <- function(k, n, p, se, citype, level, df) {
  if (n == 0L) {
    return(c(lower = NA_real_, upper = NA_real_))
  }
  if (citype == "logit") {
    return(proportion_logit_interval(p, se, df, level))
  }
  method <- if (citype == "normal") "wald" else citype
  interval <- proportion_interval("", k, n, method, level)
  c(lower = interval$lower, upper = interval$upper)
}

proportion <- function(data, ..., by = NULL, missing = FALSE,
                       citype = c("logit", "agresti", "exact", "jeffreys",
                                  "normal", "wald", "wilson"), level = 95) {
  check_data(data)
  check_flags(list(missing = missing))
  z_value(level)
  citype <- match.arg(citype)
  if (citype == "wald") citype <- "normal"

  groups <- group_rows(data)
  by_at <- some_columns(data, rlang::enquo(by))
  by_at <- setdiff(by_at, match(names(groups$keys), names(data)))
  selected <- select_columns(data, ...)
  selected <- report_columns(data, selected, groups)
  selected <- setdiff(selected, by_at)
  if (!length(selected)) {
    stop("select at least one categorical variable", call. = FALSE)
  }
  for (i in c(selected, by_at)) {
    x <- data[[i]]
    integer_categories <- if (is.numeric(x)) {
      valid <- is.na(x) | (is.finite(x) & x >= 0 & x == floor(x))
      all(valid)
    } else FALSE
    discrete <- is.factor(x) || is.character(x) || is.logical(x) ||
      integer_categories
    if (!discrete) {
      stop("'", names(data)[i], "' must be a categorical variable with ",
           "nonnegative integer values", call. = FALSE)
    }
  }

  result <- by_group(data, function(rows) {
    over_groups <- list(rows)
    over_labels <- ""
    if (length(by_at)) {
      keys <- data[rows, by_at, drop = FALSE]
      complete <- stats::complete.cases(keys)
      rows <- rows[complete]
      keys <- keys[complete, , drop = FALSE]
      if (length(rows)) {
        id <- interaction(keys, drop = TRUE, lex.order = TRUE, sep = "\034")
        over_groups <- split(rows, id, drop = TRUE)
        over_labels <- vapply(over_groups, function(group_rows) {
          first <- group_rows[1]
          paste(paste0(names(data)[by_at], " = ",
                       vapply(by_at, function(j) {
                         proportion_value_label(data[[j]],
                                                data[[j]][first])
                       }, character(1))), collapse = ", ")
        }, character(1))
      } else {
        over_groups <- list()
        over_labels <- character()
      }
    }

    pieces <- lapply(selected, function(i) {
      values <- data[[i]][rows]
      reference_n <- if (missing) length(rows) else sum(!is.na(values))
      reference_df <- max(0L, reference_n - 1L)
      categories <- proportion_categories(values)
      missing_label <- NULL
      if (missing && anyNA(values)) {
        missing_label <- "(Missing)"
        while (missing_label %in% categories) {
          missing_label <- paste0(missing_label, "*")
        }
        categories <- c(categories, missing_label)
      }
      display_categories <- vapply(categories, function(category) {
        if (!is.null(missing_label) && category == missing_label) {
          category
        } else {
          proportion_value_label(values, category)
        }
      }, character(1))
      do.call(rbind, lapply(seq_along(over_groups), function(g) {
        members <- over_groups[[g]]
        x <- data[[i]][members]
        denominator <- if (missing) length(x) else sum(!is.na(x))
        vapply_category <- function(category, display_category) {
          if (!is.null(missing_label) && category == missing_label) {
            count <- sum(is.na(x))
          } else {
            count <- sum(!is.na(x) & as.character(x) == category)
          }
          p <- if (denominator) count / denominator else NA_real_
          se <- if (denominator) sqrt(p * (1 - p) / denominator) else NA_real_
          ci <- proportion_ci(count, denominator, p, se, citype, level,
                              reference_df)
          data.frame(variable = names(data)[i], category = display_category,
                     over = over_labels[g], obs = denominator,
                     proportion = p, se = se, lower = ci["lower"],
                     upper = ci["upper"], stringsAsFactors = FALSE)
        }
        do.call(rbind, Map(vapply_category, categories, display_categories))
      }))
    })
    empty <- data.frame(variable = character(), category = character(),
                        over = character(), obs = integer(),
                        proportion = numeric(), se = numeric(),
                        lower = numeric(), upper = numeric())
    list(table = if (length(pieces) && any(vapply(
      pieces, function(x) if (is.null(x)) 0L else nrow(x), integer(1)
    ))) {
      do.call(rbind, pieces)
    } else empty,
    stats = data.frame(observations = length(rows),
                       missing = sum(vapply(selected, function(i) {
                         sum(is.na(data[[i]][rows]))
                       }, integer(1)))))
  })
  new_report("mstats_proportion",
             list(table = result$table, stats = do.call(rbind,
                  lapply(result$reports, `[[`, "stats")),
                  level = level, citype = citype), result$reports)
}

print.mstats_proportion <- function(x, ...) {
  print_report(x, function(report, width) {
    t <- report$table
    columns <- list(c("Variable", t$variable), c("Category", t$category))
    if (any(nzchar(t$over))) columns <- c(columns, list(c("Over", t$over)))
    columns <- c(columns, list(c("Obs", format_values(t$obs)),
                               c("Proportion", format_values(t$proportion)),
                               c("Std. err.", format_values(t$se)),
                               c(paste0("[", x$level, "% CI lower"),
                                 format_values(t$lower)),
                               c(paste0("[", x$level, "% CI upper"),
                                 format_values(t$upper))))
    table_lines(columns, width)
  })
}
