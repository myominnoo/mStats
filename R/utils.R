# Helpers shared by the commands: arguments, variable metadata and text layout.

# arguments --------------------------------------------------------------------

check_data <- function(data) {
  if (!is.data.frame(data)) stop("`data` must be a data frame", call. = FALSE)
}

check_flags <- function(flags) {
  for (name in names(flags)) {
    if (!isTRUE(flags[[name]]) && !isFALSE(flags[[name]])) {
      stop("'", name, "' must be TRUE or FALSE", call. = FALSE)
    }
  }
}

# Column positions chosen with tidyselect syntax; NULL when nothing was given.
select_columns <- function(data, ...) {
  expressions <- rlang::enquos(...)
  if (!length(expressions)) return(NULL)
  # tidyselect would read a named argument as a rename, hiding a misspelling
  named <- names(expressions)[nzchar(names(expressions))]
  if (length(named)) {
    stop("unknown argument '", named[1], "'", call. = FALSE)
  }
  unname(tidyselect::eval_select(rlang::expr(c(!!!expressions)), data))
}

# metadata ---------------------------------------------------------------------

storage_type <- function(x) {
  if (inherits(x, "AsIs")) class(x) <- setdiff(class(x), "AsIs")
  if (is.factor(x)) return("factor")
  if (inherits(x, "Date")) return("date")
  if (inherits(x, "POSIXt")) return("datetime")
  if (!is.null(dim(x))) return("matrix")
  labelled <- inherits(x, c("haven_labelled", "labelled"))
  if (is.object(x) && !labelled) return(class(x)[1])
  if (is.character(x)) {
    bytes <- nchar(enc2utf8(x[!is.na(x)]), type = "bytes")
    return(paste0("str", max(1L, bytes)))
  }
  if (is.integer(x)) return("int")
  typeof(x)
}

# `exact = TRUE` matters: attr(x, "label") would otherwise match "labels".
text_label <- function(x) {
  label <- attr(x, "label", exact = TRUE)
  if (is.character(label) && length(label) == 1L && !is.na(label)) label else ""
}

value_label_text <- function(x, value) {
  labels <- attr(x, "labels", exact = TRUE)
  if (!is.null(labels) && length(labels) && !is.null(names(labels))) {
    label <- names(labels)[match(as.character(value),
                                 as.character(unname(labels)))]
    if (length(label) && !is.na(label) && nzchar(label)) return(label)
  }
  as.character(value)
}

# text layout ------------------------------------------------------------------

# Stata's abbreviation: keep the start and the last character around a "~".
abbreviate_name <- function(x, n) {
  long <- nchar(x) > n
  x[long] <- paste0(substr(x[long], 1L, n - 2L), "~",
                    substring(x[long], nchar(x[long])))
  x
}

text_width <- function(x) nchar(x, type = "width")

pad <- function(x, side = c("right", "left")) {
  side <- match.arg(side)
  space <- strrep(" ", max(text_width(x)) - text_width(x))
  if (side == "right") paste0(x, space) else paste0(space, x)
}

# strwrap() leaves words longer than the line intact, so cut those as well.
wrap_text <- function(x, width) {
  unlist(lapply(strwrap(x, width = width + 1L), cut_to_width, width = width))
}

# Leaves text that already fits untouched, keeping its spacing.
fit_text <- function(x, width) {
  if (text_width(x) <= width) x else wrap_text(x, width)
}

# Cuts by display width, since one character may fill two console columns.
cut_to_width <- function(line, width) {
  characters <- strsplit(line, "")[[1]]
  pieces <- character()
  current <- ""
  for (character in characters) {
    longer <- paste0(current, character)
    if (nzchar(current) && text_width(longer) > width) {
      pieces <- c(pieces, current)
      current <- character
    } else {
      current <- longer
    }
  }
  c(pieces, current)
}

# Puts `text` beside `left`, continuing underneath at the same indent.
beside <- function(left, text, width) {
  if (!nzchar(text)) return(trimws(left, "right"))
  space <- width - text_width(left)
  if (space >= 14L) {
    lines <- wrap_text(text, space)
    indent <- strrep(" ", text_width(left))
    paste0(c(left, rep(indent, length(lines) - 1L)), lines)
  } else {
    # too little room beside the columns: put the text underneath
    c(trimws(left, "right"), paste0("    ", wrap_text(text, width - 4L)))
  }
}

# x * log(y), taken as 0 where x is 0 (as in the limit)
xlogy <- function(x, y) {
  out <- x * log(y)
  out[x == 0] <- 0
  out
}
