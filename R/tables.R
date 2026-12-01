# Shared by the reporting commands: groups, report objects and text tables.

# Row numbers for each dplyr group, or one set holding every row.
group_rows <- function(data) {
  if (!inherits(data, "grouped_df")) {
    return(list(keys = NULL, rows = list(seq_len(nrow(data)))))
  }
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("grouped data needs the dplyr package", call. = FALSE)
  }
  groups <- as.data.frame(dplyr::group_data(data))
  list(keys = groups[names(groups) != ".rows"], rows = groups$.rows)
}

group_title <- function(keys, g) {
  if (is.null(keys)) return("")
  values <- vapply(keys, function(key) format(key[g]), character(1))
  paste(names(keys), values, sep = " = ", collapse = ", ")
}

# Chosen columns, or every column, leaving out the grouping columns.
report_columns <- function(data, selected, groups) {
  positions <- if (is.null(selected)) seq_along(data) else selected
  positions[!names(data)[positions] %in% names(groups$keys)]
}

with_keys <- function(keys, rows) {
  # keep a grouping column distinct from a result column of the same name
  clash <- names(keys) %in% names(rows)
  names(keys)[clash] <- paste0("group_", names(keys)[clash])
  rownames(keys) <- NULL
  cbind(keys, rows)
}

# Stacks one data frame per group, led by the grouping columns.
bind_groups <- function(pieces, keys) {
  if (!is.null(keys)) {
    pieces <- lapply(seq_along(pieces), function(g) {
      rows <- pieces[[g]]
      with_keys(keys[rep(g, nrow(rows)), , drop = FALSE], rows)
    })
  }
  result <- do.call(rbind, pieces)
  rownames(result) <- NULL
  result
}

# A report: result data frames plus what print() needs, group by group.
new_report <- function(class, fields, reports) {
  structure(c(fields, list(reports = reports)),
            class = c(class, "mstats_report"))
}

# Runs `summarise(rows)` for every group. It returns list(table = , ...).
by_group <- function(data, summarise) {
  groups <- group_rows(data)
  reports <- lapply(seq_along(groups$rows), function(g) {
    c(list(title = group_title(groups$keys, g)),
      summarise(groups$rows[[g]]))
  })
  if (!length(reports)) {
    # no groups at all: keep the shape of an empty result
    empty <- summarise(integer())
    return(list(table = empty$table[0, , drop = FALSE], reports = list()))
  }
  list(table = bind_groups(lapply(reports, `[[`, "table"), groups$keys),
       reports = reports)
}

print_report <- function(x, lines) {
  width <- getOption("width")
  if (!length(x$reports)) cat("no observations\n")
  for (report in x$reports) {
    if (nzchar(report$title)) {
      cat("", wrap_text(paste("->", report$title), width), sep = "\n")
    }
    cat(lines(report, width), sep = "\n")
  }
  invisible(x)
}

as.data.frame.mstats_report <- function(x, row.names = NULL,
                                        optional = FALSE, ...) {
  x$table
}

# text tables ------------------------------------------------------------------

# Cuts text to a display width, ending in ".." as Stata does.
shorten <- function(x, width) {
  long <- text_width(x) > width
  x[long] <- vapply(x[long], function(value) {
    paste0(cut_to_width(value, max(1L, width - 2L))[1], "..")
  }, character(1), USE.NAMES = FALSE)
  shorten_hard(x, width)
}

shorten_hard <- function(x, width) {
  long <- text_width(x) > width
  x[long] <- vapply(x[long], function(value) {
    cut_to_width(value, width)[1]
  }, character(1), USE.NAMES = FALSE)
  x
}

# `columns` is a list of character vectors that all start with the headings
# (`headings` lines each). The first `stub` columns repeat in every block when
# the table is too wide, and `rules` lists body rows followed by a rule.
table_lines <- function(columns, width, stub = 1L, headings = 1L,
                        left = seq_len(stub), rules = integer()) {
  columns <- lapply(columns, function(x) one_line(as.character(x)))
  stubs <- seq_len(stub)
  stub_limit <- max(4L, (width %/% 2L) %/% max(1L, stub) - 3L)
  columns[stubs] <- lapply(columns[stubs], shorten, width = stub_limit)
  stub_width <- sum(vapply(columns[stubs], function(x) max(text_width(x)),
                           integer(1))) + 2L * max(0L, stub - 1L) + 3L
  room <- max(3L, width - stub_width)
  rest <- setdiff(seq_along(columns), stubs)
  columns[rest] <- lapply(columns[rest], shorten, width = room)
  columns <- lapply(seq_along(columns), function(i) {
    pad(columns[[i]], if (i %in% left) "right" else "left")
  })

  blocks <- list()
  used <- room + 1L
  for (i in rest) {
    size <- text_width(columns[[i]][1])
    if (used + size + 2L > room) {
      blocks <- c(blocks, list(integer()))
      used <- 0L
    } else {
      used <- used + 2L
    }
    used <- used + size
    blocks[[length(blocks)]] <- c(blocks[[length(blocks)]], i)
  }
  if (!length(blocks)) blocks <- list(integer())

  unlist(lapply(blocks, function(block) {
    join <- function(ids) {
      do.call(paste, c(columns[ids], sep = "  "))
    }
    lines <- join(stubs)
    if (length(block)) lines <- paste0(lines, " | ", join(block))
    lines <- shorten_hard(lines, width)
    full <- strrep("-", min(width, max(text_width(lines))))
    head <- seq_len(headings)
    body <- lines[-head]
    ruled <- unlist(lapply(seq_along(body), function(i) {
      c(body[i], if (i %in% rules && i < length(body)) full)
    }))
    c(full, lines[head], full, ruled, if (length(body)) full)
  }), use.names = FALSE)
}

one_line <- function(x) gsub("[\r\n\t]+", " ", x)

# numbers ----------------------------------------------------------------------

format_values <- function(x) {
  if (is.character(x)) return(x)
  vapply(x, function(value) {
    if (is.na(value)) return(".")
    # no thousands separator: it would be ambiguous in ranges and wrong in IDs
    format(value, digits = 7, trim = TRUE)
  }, character(1))
}

format_fixed <- function(x, digits) {
  ifelse(is.na(x), ".", formatC(x, format = "f", digits = digits))
}

# statistics -------------------------------------------------------------------

# Numbers that can be summarised, with missing values removed; NULL otherwise.
numeric_values <- function(x) {
  if (!column_class(x) %in% c("numeric", "logical")) return(NULL)
  values <- as.numeric(unclass(x))
  values[!is.na(values)]
}

# type 2 is the percentile definition Stata uses by default
percentile <- function(x, p) {
  if (!length(x)) return(rep(NA_real_, length(p)))
  quantile(x, p / 100, type = 2, names = FALSE)
}

central_moment <- function(x, order) mean((x - mean(x))^order)

skewness_of <- function(x) {
  if (length(x) < 2L) return(NA_real_)
  central_moment(x, 3) / central_moment(x, 2)^1.5
}

kurtosis_of <- function(x) {
  if (length(x) < 2L) return(NA_real_)
  central_moment(x, 4) / central_moment(x, 2)^2
}

or_na <- function(x, value) if (length(x)) value else NA_real_

# Subsets a column, keeping the labels that `[` would drop.
take <- function(x, index) {
  result <- if (length(dim(x)) == 2L) x[index, , drop = FALSE] else x[index]
  for (name in c("label", "labels")) {
    attr(result, name) <- attr(x, name, exact = TRUE)
  }
  result
}

# Chosen rows and columns as a plain data frame, labels intact.
take_rows <- function(data, rows, columns = seq_along(data)) {
  result <- lapply(columns, function(i) take(data[[i]], rows))
  names(result) <- names(data)[columns]
  structure(result, class = "data.frame",
            row.names = .set_row_names(length(rows)))
}
