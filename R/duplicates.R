# duplicates: modelled on Stata's `duplicates`.

duplicates <- function(data, ...,
                       action = c("report", "examples", "list", "tag", "drop"),
                       generate = NULL, force = FALSE) {
  check_data(data)
  action <- match.arg(action)
  check_flags(list(force = force))
  selected <- select_columns(data, ...)
  positions <- if (is.null(selected)) seq_along(data) else selected
  if (!length(positions)) stop("no variables to compare", call. = FALSE)
  id <- group_id(lapply(positions, function(i) data[[i]]))
  copies <- tabulate(id)[id]

  if (action == "tag") {
    check_generate(generate, data)
    data[[generate]] <- copies - 1L
    return(data)
  }
  if (action == "drop") {
    if (!is.null(selected) && !force) {
      stop("dropping on some variables may lose information; ",
           "use `force = TRUE`", call. = FALSE)
    }
    keep <- which(!duplicated(id))
    message("(", nrow(data) - length(keep), " observations deleted)")
    return(data[keep, , drop = FALSE])
  }

  if (action == "report") {
    count <- sort(unique(copies))
    observations <- tabulate(match(copies, count), nbins = length(count))
    table <- data.frame(copies = count, observations = observations,
                        surplus = observations - observations %/% count)
  } else {
    repeated <- which(copies > 1L)
    # number the groups in order of first appearance
    group <- match(id[repeated], unique(id[repeated]))
    if (action == "examples") {
      first <- !duplicated(group)
      repeated <- repeated[first]
      table <- data.frame(group = group[first], copies = copies[repeated],
                          observation = repeated)
    } else {
      in_order <- order(group, repeated)
      repeated <- repeated[in_order]
      table <- data.frame(group = group[in_order], observation = repeated)
    }
    values <- take_rows(data, repeated, positions)
    names(values) <- make.unique(c(names(table), names(values)))[
      -seq_along(table)]
    if (length(values)) table <- cbind(table, values)
  }
  new_report("mstats_duplicates",
             list(table = table, action = action,
                  variables = if (is.null(selected)) "all variables" else
                    paste(names(data)[positions], collapse = " ")),
             list(list(title = "", table = table)))
}

print.mstats_duplicates <- function(x, ...) {
  print_report(x, function(report, width) {
    title <- if (x$action == "report") "Duplicates" else
      "Observations with duplicates"
    lines <- wrap_text(paste(title, "in terms of", x$variables), width)
    if (!nrow(report$table)) return(c(lines, "none"))
    columns <- lapply(seq_along(report$table), function(i) {
      c(names(report$table)[i],
        display_values(report$table[[i]], nolabel = FALSE))
    })
    c(lines, table_lines(columns, width, left = integer()))
  })
}
