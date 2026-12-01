# inspect: modelled on Stata's `inspect`.

inspect <- function(data, ...) {
  check_data(data)
  positions <- report_columns(data, select_columns(data, ...), group_rows(data))
  result <- by_group(data, function(rows) {
    items <- lapply(positions, function(i) {
      inspect_column(data[[i]], names(data)[i], rows)
    })
    empty <- inspect_column(numeric(), "", integer())$row[0, ]
    list(table = do.call(rbind, c(list(empty), lapply(items, `[[`, "row"))),
         items = items)
  })
  new_report("mstats_inspect", list(table = result$table), result$reports)
}

inspect_column <- function(x, name, rows) {
  numbers <- !is.null(numeric_values(x))
  values <- if (numbers) as.numeric(unclass(x))[rows] else numeric()
  present <- values[!is.na(values)]
  whole <- is.finite(present) & present == round(present)
  distinct <- length(unique(present))
  row <- data.frame(
    variable = name, n = length(rows),
    negative = sum(present < 0), zero = sum(present == 0),
    positive = sum(present > 0),
    negative_integer = sum(present < 0 & whole),
    positive_integer = sum(present > 0 & whole),
    integer = sum(whole), noninteger = sum(!whole),
    total = length(present),
    # a string has no numeric values, so Stata counts every row as missing
    missing = length(rows) - length(present),
    unique = if (distinct > 99L) NA_integer_ else distinct
  )
  list(row = row, label = text_label(x),
       histogram = histogram_lines(present[is.finite(present)]))
}

# Five equal-width bins, drawn sideways.
histogram_lines <- function(x, bins = 5L) {
  if (!length(x)) return(character())
  low <- min(x)
  high <- max(x)
  bin <- if (high > low) {
    pmin(bins, floor((x - low) / (high - low) * bins) + 1L)
  } else rep(1L, length(x))
  count <- tabulate(bin, nbins = if (high > low) bins else 1L)
  start <- low + (seq_along(count) - 1L) * (high - low) / bins
  bar <- strrep("#", ceiling(20 * count / max(count)))
  paste(pad(format_values(signif(start, 4)), "left"), bar)
}

print.mstats_inspect <- function(x, ...) {
  print_report(x, function(report, width) {
    unlist(lapply(seq_along(report$items), function(i) {
      inspect_lines(report$items[[i]], width)
    }))
  })
}

inspect_lines <- function(item, width) {
  r <- item$row
  count <- function(...) format_values(c(...))
  columns <- list(
    c("", "Negative", "Zero", "Positive", "Total", "Missing", "All"),
    c("Total", count(r$negative, r$zero, r$positive, r$total, r$missing, r$n)),
    c("Integers", count(r$negative_integer, r$zero, r$positive_integer,
                        r$integer), "", ""),
    c("Nonintegers",
      count(r$negative - r$negative_integer, 0L,
            r$positive - r$positive_integer, r$noninteger), "", "")
  )
  unique_text <- if (is.na(r$unique)) {
    "More than 99 unique values"
  } else paste(r$unique, "unique values")
  title <- paste0(r$variable, if (nzchar(item$label)) paste0(": ", item$label))
  c("", wrap_text(title, width),
    table_lines(columns, width, left = 1L),
    shorten_hard(item$histogram, width),
    wrap_text(paste0("(", unique_text, ")"), width))
}
