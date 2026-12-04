# Study-level data preparation for Stata-style meta-analysis commands.

meta_column <- function(data, quo, name, required = TRUE) {
  absent <- rlang::quo_is_missing(quo) ||
    identical(rlang::quo_get_expr(quo), NULL)
  if (absent) {
    if (required) stop("name a column for `", name, "`", call. = FALSE)
    return(NULL)
  }
  position <- tidyselect::eval_select(quo, data)
  if (length(position) != 1L) {
    stop("`", name, "` must select exactly one column", call. = FALSE)
  }
  value <- data[[position]]
  if (!is.numeric(value) && !is.logical(value)) {
    stop("`", name, "` must be numeric", call. = FALSE)
  }
  as.numeric(unclass(value))
}

meta_study <- function(data, quo) {
  if (rlang::quo_is_missing(quo) || identical(rlang::quo_get_expr(quo), NULL)) {
    return(paste("Study", seq_len(nrow(data))))
  }
  position <- tidyselect::eval_select(quo, data)
  if (length(position) != 1L) {
    stop("`study` must select exactly one column", call. = FALSE)
  }
  as.character(data[[position]])
}

meta_new_data <- function(data, study, yi, sei, measure, scale, effect_label,
                          level, call) {
  complete <- !is.na(study) & !is.na(yi) & !is.na(sei)
  if (any(complete & (!is.finite(yi) | !is.finite(sei)))) {
    stop("study effects and standard errors must be finite", call. = FALSE)
  }
  if (any(complete & sei <= 0)) {
    stop("study standard errors must be greater than zero", call. = FALSE)
  }
  if (!any(complete)) stop("no complete study effects remain", call. = FALSE)
  analysis <- data[complete, , drop = FALSE]
  table <- data.frame(study = study[complete], yi = yi[complete],
                      sei = sei[complete], stringsAsFactors = FALSE)
  stats <- data.frame(studies = sum(complete), excluded = sum(!complete),
                      measure = measure, scale = scale,
                      stringsAsFactors = FALSE)
  structure(list(table = table, stats = stats, data = analysis,
                 measure = measure, scale = scale,
                 effect_label = effect_label, level = level, call = call),
            class = c("mstats_meta_data", "mstats_report"))
}

meta_set <- function(data, yi, sei, study = NULL, measure = "GEN",
                     scale = NULL, effect_label = NULL, level = 95) {
  check_data(data)
  z_value(level)
  if (!is.character(measure) || length(measure) != 1L || is.na(measure) ||
      !nzchar(measure)) {
    stop("`measure` must be one non-empty label", call. = FALSE)
  }
  measure <- toupper(measure)
  if (is.null(scale)) {
    scale <- if (measure %in% c("RR", "OR", "IRR", "HR")) "log" else "identity"
  }
  scale <- match.arg(scale, c("identity", "log"))
  if (is.null(effect_label)) effect_label <- measure
  if (!is.character(effect_label) || length(effect_label) != 1L ||
      is.na(effect_label) || !nzchar(effect_label)) {
    stop("`effect_label` must be one non-empty label", call. = FALSE)
  }
  y <- meta_column(data, rlang::enquo(yi), "yi")
  s <- meta_column(data, rlang::enquo(sei), "sei")
  id <- meta_study(data, rlang::enquo(study))
  meta_new_data(data, id, y, s, measure, scale, effect_label, level,
                match.call())
}

meta_esize <- function(data, measure = c("RR", "OR", "RD", "MD", "SMD"),
                       study = NULL, event1 = NULL, n1 = NULL,
                       event0 = NULL, n0 = NULL, mean1 = NULL, sd1 = NULL,
                       mean0 = NULL, sd0 = NULL, correction = 0.5,
                       level = 95) {
  check_data(data)
  measure <- match.arg(measure)
  z_value(level)
  if (!is.numeric(correction) || length(correction) != 1L ||
      is.na(correction) || !is.finite(correction) || correction < 0) {
    stop("`correction` must be one non-negative number", call. = FALSE)
  }
  id <- meta_study(data, rlang::enquo(study))
  n <- nrow(data)
  yi <- sei <- rep(NA_real_, n)

  if (measure %in% c("RR", "OR", "RD")) {
    e1 <- meta_column(data, rlang::enquo(event1), "event1")
    n_t <- meta_column(data, rlang::enquo(n1), "n1")
    e0 <- meta_column(data, rlang::enquo(event0), "event0")
    n_c <- meta_column(data, rlang::enquo(n0), "n0")
    complete <- stats::complete.cases(e1, n_t, e0, n_c)
    invalid <- complete & (e1 < 0 | e0 < 0 | n_t <= 0 | n_c <= 0 |
                           e1 > n_t | e0 > n_c |
                           e1 != floor(e1) | e0 != floor(e0) |
                           n_t != floor(n_t) | n_c != floor(n_c))
    if (any(invalid)) {
      stop("event counts must be whole numbers between zero and their sample sizes",
           call. = FALSE)
    }
    p1 <- e1 / n_t
    p0 <- e0 / n_c
    if (measure == "RD") {
      yi <- p1 - p0
      sei <- sqrt(p1 * (1 - p1) / n_t + p0 * (1 - p0) / n_c)
      sei[sei == 0] <- NA_real_
    } else {
      b <- n_t - e1
      d <- n_c - e0
      double_zero <- (e1 == 0 & e0 == 0) | (b == 0 & d == 0)
      zero <- e1 == 0 | b == 0 | e0 == 0 | d == 0
      if (correction == 0 && any(zero & !double_zero, na.rm = TRUE)) {
        stop("zero cells require a positive `correction` for RR or OR",
             call. = FALSE)
      }
      a2 <- e1 + ifelse(zero, correction, 0)
      b2 <- b + ifelse(zero, correction, 0)
      c2 <- e0 + ifelse(zero, correction, 0)
      d2 <- d + ifelse(zero, correction, 0)
      if (measure == "RR") {
        yi <- log((a2 / (a2 + b2)) / (c2 / (c2 + d2)))
        variance <- 1 / a2 - 1 / (a2 + b2) +
          1 / c2 - 1 / (c2 + d2)
      } else {
        yi <- log((a2 * d2) / (b2 * c2))
        variance <- 1 / a2 + 1 / b2 + 1 / c2 + 1 / d2
      }
      yi[double_zero] <- NA_real_
      variance[double_zero] <- NA_real_
      sei <- sqrt(variance)
    }
    scale <- if (measure %in% c("RR", "OR")) "log" else "identity"
  } else {
    m1 <- meta_column(data, rlang::enquo(mean1), "mean1")
    sd_t <- meta_column(data, rlang::enquo(sd1), "sd1")
    n_t <- meta_column(data, rlang::enquo(n1), "n1")
    m0 <- meta_column(data, rlang::enquo(mean0), "mean0")
    sd_c <- meta_column(data, rlang::enquo(sd0), "sd0")
    n_c <- meta_column(data, rlang::enquo(n0), "n0")
    complete <- stats::complete.cases(m1, sd_t, n_t, m0, sd_c, n_c)
    invalid <- complete & (sd_t < 0 | sd_c < 0 | n_t <= 1 | n_c <= 1 |
                           n_t != floor(n_t) | n_c != floor(n_c))
    if (any(invalid)) {
      stop("sample sizes must be whole numbers greater than one and SDs non-negative",
           call. = FALSE)
    }
    if (measure == "MD") {
      yi <- m1 - m0
      sei <- sqrt(sd_t^2 / n_t + sd_c^2 / n_c)
    } else {
      df <- n_t + n_c - 2
      pooled_sd <- sqrt(((n_t - 1) * sd_t^2 + (n_c - 1) * sd_c^2) / df)
      if (any(complete & pooled_sd == 0)) {
        stop("SMD is undefined when both groups have zero pooled variation",
             call. = FALSE)
      }
      d <- (m1 - m0) / pooled_sd
      correction_j <- 1 - 3 / (4 * df - 1)
      yi <- correction_j * d
      variance <- correction_j^2 * ((n_t + n_c) / (n_t * n_c) +
                                      d^2 / (2 * df))
      sei <- sqrt(variance)
    }
    sei[sei == 0] <- NA_real_
    scale <- "identity"
  }

  label <- switch(measure, RR = "Risk ratio", OR = "Odds ratio",
                  RD = "Risk difference", MD = "Mean difference",
                  SMD = "Hedges' g")
  meta_new_data(data, id, yi, sei, measure, scale, label, level,
                match.call())
}

print.mstats_meta_data <- function(x, ...) {
  cat("Meta-analysis settings\n")
  cat("Number of studies = ", nrow(x$table), "\n", sep = "")
  cat("Effect size: ", x$effect_label, " (", x$scale, " scale)\n", sep = "")
  t <- x$table
  cat(table_lines(list(c("Study", t$study),
                       c("Effect size", format_values(t$yi)),
                       c("Std. err.", format_values(t$sei))),
                  getOption("width")), sep = "\n")
  invisible(x)
}
