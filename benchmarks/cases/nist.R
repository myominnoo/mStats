# NIST Statistical Reference Datasets: certified values to many digits.
# https://www.itl.nist.gov/div898/strd/

# numbers on a line
fields <- function(line) {
  scan(text = line, what = "", quiet = TRUE)
}

# the data block of a NIST file: the lines named in its header
nist_block <- function(lines, label) {
  header <- grep(paste0("^\\s*", label, "\\s*:?\\s*\\(?lines"), lines,
                 value = TRUE)[1]
  range <- as.integer(regmatches(header, gregexpr("[0-9]+", header))[[1]])
  lines[range[1]:range[2]]
}

certified_value <- function(lines, pattern, field = 1) {
  line <- grep(pattern, lines, value = TRUE)[1]
  text <- sub(paste0("^.*?", pattern), "", line, perl = TRUE)
  as.numeric(fields(gsub("[():]", " ", text)))[field]
}

univariate <- c("PiDigits", "Lottery", "Lew", "Mavro", "Michelso", "NumAcc1",
                "NumAcc2", "NumAcc3", "NumAcc4")
for (name in univariate) {
  block(paste0("nist-", name), "summ", "NIST StRD univariate", {
    lines <- nist_lines(name)
    y <- as.numeric(trimws(nist_block(lines, "Data")))
    x <- summ(data.frame(y = y), y)$table
    certified("mean", certified_value(lines, "Sample Mean[^:]*:"), x$mean, 12)
    # the nearly constant NumAcc sets lose digits in double precision
    digits <- switch(name, NumAcc3 = 8, NumAcc4 = 7, 9)
    certified("standard deviation", certified_value(
      lines, "Sample Standard Deviation \\(denom. = n-1\\)[^:]*:"), x$sd,
      digits)
  })
}

# linear least squares: required digits reflect each problem's conditioning
linear <- list(Norris = list(y ~ x, 9), Pontius = list(y ~ x + I(x^2), 8),
               NoInt1 = list(y ~ x - 1, 9), NoInt2 = list(y ~ x - 1, 9),
               Longley = list(y ~ x1 + x2 + x3 + x4 + x5 + x6, 9),
               Filip = list(NULL, 6),
               Wampler1 = list(NULL, 6), Wampler2 = list(NULL, 8),
               Wampler3 = list(NULL, 6), Wampler4 = list(NULL, 6),
               Wampler5 = list(NULL, 5))
for (name in names(linear)) {
  block(paste0("nist-", name), "regress", "NIST StRD linear regression", {
    lines <- nist_lines(name)
    values <- do.call(rbind, lapply(nist_block(lines, "Data"), function(l) {
      as.numeric(fields(l))
    }))
    d <- as.data.frame(values)
    names(d) <- c("y", if (ncol(d) == 2L) "x" else {
      paste0("x", seq_len(ncol(d) - 1L))
    })
    formula <- linear[[name]][[1]]
    if (is.null(formula)) {
      degree <- if (name == "Filip") 10 else 5
      formula <- stats::reformulate(
        c("x", paste0("I(x^", 2:degree, ")")), "y")
    }
    fit <- regress(d, formula,
                   noconstant = name %in% c("NoInt1", "NoInt2"))
    rows <- grep("^\\s*B[0-9]+\\s", lines, value = TRUE)
    estimates <- vapply(rows, function(l) as.numeric(fields(l)[2:3]),
                        numeric(2))
    digits <- linear[[name]][[2]]
    certified("coefficients", unname(estimates[1, ]),
              unname(fit$coefficients), digits)
    if (!name %in% c("Wampler1", "Wampler2")) {
      certified("standard errors", unname(estimates[2, ]),
                unname(sqrt(diag(fit$vcov))), digits)
      certified("residual standard deviation", certified_value(
        lines[grep("Residual\\s*$", lines)[1]:length(lines)],
        "Standard Deviation"), fit$stats$root_mse, digits)
    }
  })
}

# one-way analysis of variance
anova_sets <- c("SiRstv", "AtmWtAg", sprintf("SmLs%02d", 1:9))
for (name in anova_sets) {
  block(paste0("nist-", name), "oneway", "NIST StRD analysis of variance", {
    lines <- nist_lines(name)
    values <- do.call(rbind, lapply(nist_block(lines, "Data"), function(l) {
      as.numeric(fields(l))
    }))
    d <- data.frame(group = values[, 1], y = values[, 2])
    x <- oneway(d, y, group)$table
    between <- as.numeric(fields(sub("^.*?(?=[0-9])", "", grep(
      "^Between", lines, value = TRUE)[1], perl = TRUE)))
    within <- as.numeric(fields(sub("^.*?(?=[0-9])", "", grep(
      "^Within", lines, value = TRUE)[1], perl = TRUE)))
    # SmLs sets 4-9 have many constant leading digits by design: double
    # precision keeps about 9 and 3 correct digits respectively
    number <- if (grepl("SmLs", name)) {
      as.integer(sub("SmLs", "", name))
    } else 0L
    digits <- if (number >= 7) 3 else if (number >= 4) 8 else 9
    if (name == "SiRstv") digits <- 9
    certified("sums of squares", c(between[2], within[2]), x$ss[1:2], digits)
    certified("F", between[4], x$F[1], digits)
  })
}
