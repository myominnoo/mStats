# tabstat: modelled on Stata's `tabstat`.

stat_functions <- list(
  mean = function(x) or_na(x, mean(x)),
  n = function(x) length(x),
  count = function(x) length(x),
  sum = function(x) sum(x),
  max = function(x) or_na(x, max(x)),
  min = function(x) or_na(x, min(x)),
  range = function(x) or_na(x, max(x) - min(x)),
  sd = function(x) sd_of(x),
  variance = function(x) sd_of(x)^2,
  cv = function(x) sd_of(x) / mean(x),
  semean = function(x) sd_of(x) / sqrt(length(x)),
  skewness = skewness_of,
  kurtosis = kurtosis_of,
  p1 = function(x) percentile(x, 1),
  p5 = function(x) percentile(x, 5),
  p10 = function(x) percentile(x, 10),
  p25 = function(x) percentile(x, 25),
  p50 = function(x) percentile(x, 50),
  median = function(x) percentile(x, 50),
  p75 = function(x) percentile(x, 75),
  p90 = function(x) percentile(x, 90),
  p95 = function(x) percentile(x, 95),
  p99 = function(x) percentile(x, 99),
  iqr = function(x) percentile(x, 75) - percentile(x, 25)
)

tabstat <- function(data, ..., statistics = "mean",
                    columns = c("variables", "statistics"), total = TRUE,
                    missing = FALSE, casewise = FALSE) {
  check_data(data)
  columns <- match.arg(columns)
  check_flags(list(total = total, missing = missing, casewise = casewise))
  statistics <- unlist(lapply(statistics, function(s) {
    if (identical(s, "q")) c("p25", "p50", "p75") else s
  }))
  unknown <- setdiff(statistics, names(stat_functions))
  if (!is.character(statistics) || !length(statistics) || length(unknown)) {
    stop("unknown statistic: ", paste(unknown, collapse = ", "), call. = FALSE)
  }

  # as with Stata's by() option, a grouping variable gives one table with a
  # section per group and a total
  by_position <- NULL
  if (inherits(data, "grouped_df")) {
    by_name <- dplyr::group_vars(data)
    if (length(by_name) > 1L) {
      stop("group by one variable for `tabstat`", call. = FALSE)
    }
    data <- dplyr::ungroup(data)
    by_position <- match(by_name, names(data))
  }
  groups <- group_rows(data)
  selected <- select_columns(data, ...)
  if (is.null(selected)) {
    selected <- which(vapply(data, function(x) !is.null(numeric_values(x)),
                             logical(1)))
    selected <- unname(setdiff(selected, by_position))
  }
  selected <- report_columns(data, selected, groups)
  for (i in selected) {
    if (is.null(numeric_values(data[[i]]))) {
      stop("variable '", names(data)[i], "' is not numeric", call. = FALSE)
    }
  }
  values <- lapply(selected, function(i) as.numeric(unclass(data[[i]])))
  names(values) <- names(data)[selected]
  complete <- rep(TRUE, nrow(data))
  if (casewise) for (v in values) complete <- complete & !is.na(v)

  compute <- function(rows) {
    rows <- rows[complete[rows]]
    pieces <- lapply(names(values), function(name) {
      x <- values[[name]][rows]
      x <- x[!is.na(x)]
      data.frame(
        variable = name, statistic = statistics,
        value = vapply(statistics, function(s) {
          as.numeric(stat_functions[[s]](x))
        }, numeric(1), USE.NAMES = FALSE))
    })
    empty <- data.frame(variable = character(), statistic = character(),
                        value = numeric())
    do.call(rbind, c(list(empty), pieces))
  }

  if (is.null(by_position)) {
    result <- by_group(data, function(rows) list(table = compute(rows)))
  } else {
    by_name <- names(data)[by_position]
    category <- categorise(data[[by_position]], by_name, FALSE)
    codes <- present_codes(category, seq_len(nrow(data)), missing)
    sets <- lapply(codes, function(code) which(category$code == code))
    titles <- category_names(category$value[codes], category$label[codes])
    if (total) {
      sets <- c(sets, list(which(category$code %in% codes)))
      titles <- c(titles, "Total")
    }
    pieces <- Map(function(rows, title) {
      part <- compute(rows)
      key <- data.frame(rep(title, nrow(part)))
      names(key) <- by_name
      with_keys(key, part)
    }, sets, titles)
    table <- do.call(rbind, pieces)
    rownames(table) <- NULL
    result <- list(table = table,
                   reports = list(list(title = "", table = table)))
  }
  new_report("mstats_tabstat",
             list(table = result$table, columns = columns,
                  by = if (length(by_position)) names(data)[by_position]),
             result$reports)
}

print.mstats_tabstat <- function(x, ...) {
  print_report(x, function(report, width) {
    table <- report$table
    if (!nrow(table)) return("no observations")
    by <- if (is.null(x$by)) rep("", nrow(table)) else table[[1]]
    across <- if (x$columns == "variables") "variable" else "statistic"
    down <- if (x$columns == "variables") "statistic" else "variable"
    heads <- unique(table[[across]])
    sides <- unique(table[[down]])
    sections <- unique(by)
    key <- paste(by, table[[down]], table[[across]], sep = "\r")
    stub <- unlist(lapply(sections, function(section) {
      if (is.null(x$by)) return(sides)
      c(section, paste0("  ", sides))
    }))
    cells <- lapply(heads, function(head) {
      c(head, unlist(lapply(sections, function(section) {
        found <- match(paste(section, sides, head, sep = "\r"), key)
        c(if (!is.null(x$by)) "", format_values(table$value[found]))
      })))
    })
    first <- c(if (is.null(x$by)) "Stats" else x$by, stub)
    size <- length(sides) + !is.null(x$by)
    rules <- if (is.null(x$by)) integer() else seq_along(sections) * size
    table_lines(c(list(first), cells), width, left = 1L, rules = rules)
  })
}
