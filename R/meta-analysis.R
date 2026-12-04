# Study-level data preparation for Stata-style meta-analysis commands.

utils::globalVariables(c("study", "lower", "upper", "weight", "yi", "sei",
                         "contour", "side"))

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

meta_value <- function(value, default) {
  if (is.null(value)) default else value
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
                 effect_label = effect_label, level = level,
                 model = "random", method = "REML", call = call),
            class = c("mstats_meta_data", "mstats_report"))
}

meta_update <- function(x, model = NULL, method = NULL, level = NULL,
                       effect_label = NULL) {
  if (!inherits(x, "mstats_meta_data")) {
    stop("`x` must be created by `meta_set()` or `meta_esize()`",
         call. = FALSE)
  }
  if (!is.null(model)) x$model <- match.arg(model,
                                             c("random", "common", "fixed"))
  if (!is.null(method)) x$method <- match.arg(method, c("REML", "DL"))
  if (!is.null(level)) {
    z_value(level)
    x$level <- level
  }
  if (!is.null(effect_label)) {
    if (!is.character(effect_label) || length(effect_label) != 1L ||
        is.na(effect_label) || !nzchar(effect_label)) {
      stop("`effect_label` must be one non-empty label", call. = FALSE)
    }
    x$effect_label <- effect_label
  }
  x$update_call <- match.call()
  x
}

meta_query <- function(x) {
  if (!inherits(x, "mstats_meta_data")) {
    stop("`x` must be created by `meta_set()` or `meta_esize()`",
         call. = FALSE)
  }
  settings <- data.frame(
    setting = c("studies", "excluded", "measure", "scale", "effect_label",
                "model", "method", "confidence_level"),
    value = c(as.character(x$stats$studies), as.character(x$stats$excluded),
              x$measure, x$scale, x$effect_label,
              meta_value(x$model, "random"), meta_value(x$method, "REML"),
              as.character(x$level)),
    stringsAsFactors = FALSE
  )
  structure(settings, class = c("mstats_meta_settings", "data.frame"))
}

print.mstats_meta_settings <- function(x, ...) {
  cat("Meta-analysis settings\n")
  cat(table_lines(list(c("Setting", x$setting), c("Value", x$value)),
                  getOption("width")), sep = "\n")
  invisible(x)
}

meta_subgroup <- function(x, subgroup, model = NULL, method = NULL,
                          level = NULL) {
  if (!inherits(x, "mstats_meta_data")) {
    stop("`x` must be created by `meta_set()` or `meta_esize()`",
         call. = FALSE)
  }
  if (is.null(model)) model <- meta_value(x$model, "random")
  model <- match.arg(model, c("random", "common", "fixed"))
  method_was_set <- !is.null(method)
  if (is.null(method)) method <- meta_value(x$method, "REML")
  method <- match.arg(method, c("REML", "DL"))
  if (model != "random" && method_was_set && method != "REML") {
    stop("`method` applies only to the random-effects model", call. = FALSE)
  }
  if (is.null(level)) level <- x$level
  z_value(level)
  group_position <- tidyselect::eval_select(rlang::enquo(subgroup), x$data)
  if (length(group_position) != 1L) {
    stop("`subgroup` must select exactly one column", call. = FALSE)
  }
  group_raw <- x$data[[group_position]]
  group <- as.character(group_raw)
  keep <- !is.na(group)
  groups <- if (is.factor(group_raw)) {
    levels(droplevels(group_raw))
  } else unique(group[keep])
  groups <- groups[groups %in% group[keep]]
  if (length(groups) < 2L) {
    stop("subgroup analysis requires at least two non-missing groups",
         call. = FALSE)
  }
  if (any(vapply(groups, function(value) sum(keep & group == value),
                 integer(1)) < 2L)) {
    stop("each subgroup must contain at least two studies", call. = FALSE)
  }

  results <- lapply(groups, function(value) {
    idx <- which(keep & group == value)
    subset <- meta_new_data(
      x$data[idx, , drop = FALSE], x$table$study[idx], x$table$yi[idx],
      x$table$sei[idx], x$measure, x$scale, x$effect_label, level,
      match.call()
    )
    subset$model <- model
    subset$method <- method
    summary <- meta_summarize(subset, model = model, method = method,
                              level = level)
    data.frame(group = value, studies = length(idx),
               summary$table[, c("estimate", "se", "lower", "upper")],
               tau2 = summary$stats$tau2, Q = summary$stats$Q,
               I2 = summary$stats$I2, stringsAsFactors = FALSE)
  })
  table <- do.call(rbind, results)
  table$studies <- as.integer(table$studies)
  for (nm in c("estimate", "se", "lower", "upper", "tau2", "Q", "I2")) {
    table[[nm]] <- as.numeric(table[[nm]])
  }
  included <- which(keep)
  w <- 1 / x$table$sei[included]^2
  yi <- x$table$yi[included]
  overall <- sum(w * yi) / sum(w)
  q_total <- sum(w * (yi - overall)^2)
  q_within <- sum(vapply(groups, function(value) {
    idx <- which(keep & group == value)
    wg <- 1 / x$table$sei[idx]^2
    mean_g <- sum(wg * x$table$yi[idx]) / sum(wg)
    sum(wg * (x$table$yi[idx] - mean_g)^2)
  }, numeric(1)))
  df_between <- length(groups) - 1L
  q_between <- max(0, q_total - q_within)
  stats <- data.frame(
    groups = length(groups), studies = sum(table$studies),
    excluded = sum(!keep), model = model,
    method = if (model == "random") method else "inverse-variance",
    Q_between = q_between, Q_between_df = df_between,
    Q_between_p = stats::pchisq(q_between, df_between, lower.tail = FALSE),
    stringsAsFactors = FALSE
  )
  structure(list(table = table, stats = stats, studies = x$table,
                 data = x$data[keep, , drop = FALSE], measure = x$measure,
                 scale = x$scale, effect_label = x$effect_label,
                 level = level, model = model, method = method,
                 subgroup = rlang::as_name(rlang::ensym(subgroup)),
                 call = match.call()),
            class = c("mstats_meta_subgroup", "mstats_report"))
}

print.mstats_meta_subgroup <- function(x, ...) {
  s <- x$stats
  cat("Meta-analysis by subgroup: ", x$subgroup, "\n", sep = "")
  cat("Model: ", s$model, " (", s$method, ")\n", sep = "")
  cat("Between-subgroup test: Q(", s$Q_between_df, ") = ",
      format_values(s$Q_between), "; p = ",
      format_values(s$Q_between_p), "\n", sep = "")
  t <- x$table
  cat(table_lines(list(c("Group", t$group), c("Studies", t$studies),
                       c("Estimate", format_values(t$estimate)),
                       c("Std. err.", format_values(t$se)),
                       c("[conf. interval]", paste0("[",
                         format_values(t$lower), ", ",
                         format_values(t$upper), "]"))),
                  getOption("width")), sep = "\n")
  invisible(x)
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
                                      d^2 / (2 * (n_t + n_c)))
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
  cat("Default model: ", x$model, " (", x$method, ")\n", sep = "")
  t <- x$table
  cat(table_lines(list(c("Study", t$study),
                       c("Effect size", format_values(t$yi)),
                       c("Std. err.", format_values(t$sei))),
                  getOption("width")), sep = "\n")
  invisible(x)
}

meta_reml_tau2 <- function(yi, vi) {
  reml <- function(tau2) {
    w <- 1 / (vi + tau2)
    mu <- sum(w * yi) / sum(w)
    sum(log(vi + tau2)) + log(sum(w)) + sum(w * (yi - mu)^2)
  }
  upper <- max(1, stats::var(yi, na.rm = TRUE) * 10,
               max(yi^2, na.rm = TRUE) * 10)
  fit <- stats::optimize(reml, c(0, upper), tol = 1e-12)
  candidates <- c(0, fit$minimum, upper)
  candidates[which.min(vapply(candidates, reml, numeric(1)))]
}

meta_summarize <- function(x, model = NULL,
                           method = NULL, level = NULL,
                           prediction = FALSE) {
  if (!inherits(x, "mstats_meta_data")) {
    stop("`x` must be created by `meta_set()` or `meta_esize()`",
         call. = FALSE)
  }
  if (is.null(model)) model <- meta_value(x$model, "random")
  model <- match.arg(model, c("random", "common", "fixed"))
  method_was_set <- !is.null(method)
  if (is.null(method)) method <- meta_value(x$method, "REML")
  method <- match.arg(method, c("REML", "DL"))
  if (model != "random" && method_was_set && method != "REML") {
    stop("`method` applies only to the random-effects model", call. = FALSE)
  }
  if (is.null(level)) level <- x$level
  z <- z_value(level)
  if (!is.logical(prediction) || length(prediction) != 1L ||
      is.na(prediction)) {
    stop("`prediction` must be TRUE or FALSE", call. = FALSE)
  }

  studies <- x$table
  yi <- studies$yi
  vi <- studies$sei^2
  k <- length(yi)
  if (k < 2L) stop("at least two studies are required", call. = FALSE)
  common_w <- 1 / vi
  common_mean <- sum(common_w * yi) / sum(common_w)
  q <- sum(common_w * (yi - common_mean)^2)
  q_df <- k - 1L
  c_value <- sum(common_w) - sum(common_w^2) / sum(common_w)
  dl <- max(0, (q - q_df) / c_value)
  tau2 <- if (model == "random") {
    if (method == "DL") dl else meta_reml_tau2(yi, vi)
  } else 0
  w <- 1 / (vi + tau2)
  estimate <- sum(w * yi) / sum(w)
  se <- sqrt(1 / sum(w))
  statistic <- estimate / se
  p <- 2 * stats::pnorm(abs(statistic), lower.tail = FALSE)
  lower <- estimate - z * se
  upper <- estimate + z * se
  i2 <- if (q > 0) 100 * max(0, (q - q_df) / q) else 0
  h2 <- if (q_df > 0) max(1, q / q_df) else NA_real_
  pi_lower <- pi_upper <- NA_real_
  if (prediction && model == "random" && k > 2L) {
    critical <- stats::qt(1 - (1 - level / 100) / 2, df = k - 2L)
    spread <- critical * sqrt(se^2 + tau2)
    pi_lower <- estimate - spread
    pi_upper <- estimate + spread
  }
  table <- data.frame(
    measure = x$effect_label, estimate = estimate, se = se,
    statistic = statistic, p = p, lower = lower, upper = upper,
    prediction_lower = pi_lower, prediction_upper = pi_upper,
    stringsAsFactors = FALSE
  )
  stats <- data.frame(
    studies = k, model = model,
    method = if (model == "random") method else "inverse-variance",
    tau2 = tau2, I2 = i2, H2 = h2, Q = q, Q_df = q_df,
    Q_p = stats::pchisq(q, q_df, lower.tail = FALSE), level = level,
    stringsAsFactors = FALSE
  )
  study_table <- studies
  study_table$weight <- w / sum(w)
  study_table$lower <- yi - z * studies$sei
  study_table$upper <- yi + z * studies$sei
  structure(list(table = table, stats = stats, studies = study_table,
                 data = x$data, measure = x$measure, scale = x$scale,
                 effect_label = x$effect_label, level = level,
                 model = model, method = method, call = match.call()),
            class = c("mstats_meta_summary", "mstats_report"))
}

print.mstats_meta_summary <- function(x, ...) {
  s <- x$stats
  cat("Meta-analysis summary\n")
  cat("Model: ", s$model, " (", s$method, ")\n", sep = "")
  cat("Number of studies = ", s$studies, "\n", sep = "")
  cat("Heterogeneity: tau-squared = ", format_values(s$tau2),
      "; I-squared = ", format_values(s$I2), "%\n", sep = "")
  if (is.finite(x$table$prediction_lower)) {
    cat("Prediction interval: [", format_values(x$table$prediction_lower),
        ", ", format_values(x$table$prediction_upper), "]\n", sep = "")
  }
  t <- x$table
  cat(table_lines(list(c("Effect", t$measure),
                       c("Estimate", format_values(t$estimate)),
                       c("Std. err.", format_values(t$se)),
                       c("[conf. interval]", paste0("[",
                         format_values(t$lower), ", ",
                         format_values(t$upper), "]")),
                       c("P>|z|", format_values(t$p))),
                  getOption("width")), sep = "\n")
  cat("Test of homogeneity: Q(", s$Q_df, ") = ", format_values(s$Q),
      "; p = ", format_values(s$Q_p), "\n", sep = "")
  invisible(x)
}

meta_require_ggplot2 <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("install the optional 'ggplot2' package to create meta-analysis plots",
         call. = FALSE)
  }
}

meta_forestplot <- function(x, model = NULL,
                            method = NULL, level = NULL,
                            prediction = FALSE, exponentiate = FALSE,
                            show_overall = TRUE) {
  meta_require_ggplot2()
  if (inherits(x, "mstats_meta_data")) {
    summary <- meta_summarize(x, model = match.arg(model),
                              method = match.arg(method), level = level,
                              prediction = prediction)
  } else if (inherits(x, "mstats_meta_summary")) {
    summary <- x
  } else {
    stop("`x` must be created by `meta_set()`, `meta_esize()`, or `meta_summarize()`",
         call. = FALSE)
  }
  if (!is.logical(exponentiate) || length(exponentiate) != 1L ||
      is.na(exponentiate) || !is.logical(show_overall) ||
      length(show_overall) != 1L || is.na(show_overall)) {
    stop("`exponentiate` and `show_overall` must be TRUE or FALSE",
         call. = FALSE)
  }
  d <- summary$studies
  plot_data <- data.frame(
    study = d$study, estimate = d$yi, lower = d$lower, upper = d$upper,
    weight = d$weight, pooled = FALSE, stringsAsFactors = FALSE
  )
  if (show_overall) {
    pooled <- summary$table
    label <- "Overall"
    if (label %in% plot_data$study) label <- "Overall (pooled)"
    plot_data <- rbind(plot_data, data.frame(
      study = label, estimate = pooled$estimate, lower = pooled$lower,
      upper = pooled$upper, weight = max(d$weight), pooled = TRUE,
      stringsAsFactors = FALSE
    ))
  }
  null <- if (isTRUE(exponentiate) && summary$scale == "log") 1 else 0
  if (isTRUE(exponentiate) && summary$scale == "log") {
    plot_data[c("estimate", "lower", "upper")] <-
      lapply(plot_data[c("estimate", "lower", "upper")], exp)
  }
  plot_data$study <- factor(plot_data$study, levels = rev(plot_data$study))
  p <- ggplot2::ggplot(plot_data,
                       ggplot2::aes(x = estimate, y = study)) +
    ggplot2::geom_vline(xintercept = null, linetype = "dashed",
                        colour = "grey45") +
    ggplot2::geom_segment(ggplot2::aes(x = lower, xend = upper,
                                      yend = study,
                                      linewidth = pooled,
                                      colour = pooled)) +
    ggplot2::geom_point(ggplot2::aes(shape = pooled, size = weight),
                        na.rm = TRUE) +
    ggplot2::scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 18),
                                guide = "none") +
    ggplot2::scale_size_continuous(range = c(2, 4), guide = "none") +
    ggplot2::scale_colour_manual(values = c(`FALSE` = "#203864",
                                             `TRUE` = "#B54A3A"),
                                 guide = "none") +
    ggplot2::scale_linewidth_manual(values = c(`FALSE` = 0.5,
                                                `TRUE` = 1),
                                    guide = "none") +
    ggplot2::labs(x = if (exponentiate && summary$scale == "log") {
      paste0(summary$effect_label, " (ratio scale)")
    } else summary$effect_label, y = NULL,
    title = paste("Meta-analysis forest plot:", summary$model, "effects")) +
    ggplot2::theme_minimal()
  p
}

meta_funnelplot <- function(x, contours = FALSE) {
  meta_require_ggplot2()
  if (!inherits(x, c("mstats_meta_data", "mstats_meta_summary"))) {
    stop("`x` must be created by `meta_set()`, `meta_esize()`, or `meta_summarize()`",
         call. = FALSE)
  }
  if (!is.logical(contours) || length(contours) != 1L || is.na(contours)) {
    stop("`contours` must be TRUE or FALSE", call. = FALSE)
  }
  studies <- if (inherits(x, "mstats_meta_summary")) x$studies else x$table
  center <- if (inherits(x, "mstats_meta_summary")) x$table$estimate else 0
  p <- ggplot2::ggplot(studies,
                       ggplot2::aes(x = yi, y = sei)) +
    ggplot2::geom_vline(xintercept = center, linetype = "dashed",
                        colour = "grey45") +
    ggplot2::geom_point(colour = "#203864", size = 2.5) +
    ggplot2::scale_y_reverse() +
    ggplot2::labs(x = x$effect_label, y = "Standard error",
                  title = "Meta-analysis funnel plot") +
    ggplot2::theme_minimal()
  if (contours) {
    se_range <- range(studies$sei)
    se_values <- seq(se_range[1], se_range[2], length.out = 100)
    contour_data <- do.call(rbind, lapply(c(.10, .05, .01), function(alpha) {
      critical <- stats::qnorm(1 - alpha / 2)
      data.frame(sei = rep(se_values, 2),
                 yi = c(center - critical * se_values,
                        center + critical * se_values),
                 side = rep(c("lower", "upper"), each = length(se_values)),
                 contour = factor(alpha))
    }))
    p <- p + ggplot2::geom_line(
      data = contour_data,
      ggplot2::aes(x = yi, y = sei, group = interaction(contour, side)),
      inherit.aes = FALSE, colour = "grey65", linetype = "dotted"
    )
  }
  p
}

meta_regress <- function(x, formula, model = NULL,
                         method = NULL, level = NULL) {
  if (!inherits(x, "mstats_meta_data")) {
    stop("`x` must be created by `meta_set()` or `meta_esize()`",
         call. = FALSE)
  }
  if (!inherits(formula, "formula") || length(formula) != 2L) {
    stop("`formula` must be one-sided, for example `~ age + region`",
         call. = FALSE)
  }
  if (is.null(model)) model <- meta_value(x$model, "random")
  model <- match.arg(model, c("random", "common", "fixed"))
  method_was_set <- !is.null(method)
  if (is.null(method)) method <- meta_value(x$method, "REML")
  method <- match.arg(method, c("REML", "DL"))
  if (model != "random" && method_was_set && method != "REML") {
    stop("`method` applies only to the random-effects model", call. = FALSE)
  }
  if (is.null(level)) level <- x$level
  z <- z_value(level)
  y <- x$table$yi
  vi <- x$table$sei^2
  X <- stats::model.matrix(formula, data = x$data)
  k <- length(y)
  p <- ncol(X)
  if (nrow(X) != k || anyNA(X) || any(!is.finite(X))) {
    stop("moderators must be complete and finite for every included study",
         call. = FALSE)
  }
  if (k <= p) stop("more studies than moderator coefficients are required",
                   call. = FALSE)
  if (qr(X)$rank < p) stop("moderator design matrix is rank deficient",
                           call. = FALSE)

  fit_at <- function(tau2) {
    w <- 1 / (vi + tau2)
    xtwx <- crossprod(X, X * w)
    beta <- solve(xtwx, crossprod(X, w * y))
    residual <- y - drop(X %*% beta)
    list(beta = drop(beta), residual = residual, w = w, xtwx = xtwx,
         q = sum(w * residual^2))
  }
  tau2 <- 0
  if (model == "random") {
    if (method == "DL") {
      fixed <- fit_at(0)
      w <- fixed$w
      p_matrix <- diag(w) - (X * w) %*% solve(fixed$xtwx,
                                               t(X) * rep(w, each = p))
      c_value <- sum(diag(p_matrix))
      tau2 <- max(0, (fixed$q - (k - p)) / c_value)
    } else {
      reml <- function(value) {
        fit <- fit_at(value)
        determinant <- determinant(fit$xtwx, logarithm = TRUE)
        sum(log(vi + value)) + as.numeric(determinant$modulus) + fit$q
      }
      upper <- max(1, stats::var(y, na.rm = TRUE) * 10,
                   max(y^2, na.rm = TRUE) * 10)
      opt <- stats::optimize(reml, c(0, upper), tol = 1e-12)
      candidates <- c(0, opt$minimum, upper)
      tau2 <- candidates[which.min(vapply(candidates, reml, numeric(1)))]
    }
  }
  fit <- fit_at(tau2)
  covariance <- solve(fit$xtwx)
  se <- sqrt(diag(covariance))
  statistic <- fit$beta / se
  p_value <- 2 * stats::pnorm(abs(statistic), lower.tail = FALSE)
  q_df <- k - p
  q_common <- fit_at(0)$q
  table <- data.frame(
    term = colnames(X), estimate = fit$beta, se = se,
    statistic = statistic, p = p_value,
    lower = fit$beta - z * se, upper = fit$beta + z * se,
    stringsAsFactors = FALSE
  )
  stats <- data.frame(
    studies = k, model = model,
    method = if (model == "random") method else "inverse-variance",
    tau2 = tau2, residual_Q = fit$q, residual_Q_df = q_df,
    residual_Q_p = stats::pchisq(fit$q, q_df, lower.tail = FALSE),
    level = level, stringsAsFactors = FALSE
  )
  structure(list(table = table, stats = stats, data = x$data,
                 studies = x$table, formula = formula,
                 measure = x$measure, scale = x$scale,
                 effect_label = x$effect_label, level = level,
                 model = model, method = method, call = match.call()),
            class = c("mstats_meta_regression", "mstats_report"))
}

print.mstats_meta_regression <- function(x, ...) {
  s <- x$stats
  cat("Meta-regression\n")
  cat("Model: ", s$model, " (", s$method, ")\n", sep = "")
  cat("Number of studies = ", s$studies, "\n", sep = "")
  cat("Residual heterogeneity: tau-squared = ", format_values(s$tau2),
      "; Q(", s$residual_Q_df, ") = ",
      format_values(s$residual_Q), "; p = ",
      format_values(s$residual_Q_p), "\n", sep = "")
  t <- x$table
  cat(table_lines(list(c("Term", t$term),
                       c("Estimate", format_values(t$estimate)),
                       c("Std. err.", format_values(t$se)),
                       c("z", format_values(t$statistic)),
                       c("P>|z|", format_values(t$p)),
                       c("[conf. interval]", paste0("[",
                         format_values(t$lower), ", ",
                         format_values(t$upper), "]"))),
                  getOption("width")), sep = "\n")
  invisible(x)
}

meta_bias <- function(x, test = c("egger", "begg"),
                      model = NULL, tau_method = NULL) {
  if (!inherits(x, "mstats_meta_data")) {
    stop("`x` must be created by `meta_set()` or `meta_esize()`",
         call. = FALSE)
  }
  test <- match.arg(test)
  if (is.null(model)) model <- meta_value(x$model, "random")
  model <- match.arg(model, c("random", "common", "fixed"))
  if (is.null(tau_method)) tau_method <- meta_value(x$method, "REML")
  tau_method <- match.arg(tau_method, c("REML", "DL"))
  yi <- x$table$yi
  vi <- x$table$sei^2
  k <- length(yi)
  if (k < 3L) stop("at least three studies are required", call. = FALSE)

  if (test == "egger") {
    tau2 <- if (model == "random") {
      meta_summarize(x, model = "random", method = tau_method)$stats$tau2
    } else 0
    design <- cbind(`(Intercept)` = 1, sei = x$table$sei)
    w <- 1 / (vi + tau2)
    xtwx <- crossprod(design, design * w)
    if (qr(xtwx)$rank < ncol(design)) {
      stop("Egger regression requires variation in standard errors",
           call. = FALSE)
    }
    beta <- drop(solve(xtwx, crossprod(design, w * yi)))
    residual <- yi - drop(design %*% beta)
    se <- sqrt(diag(solve(xtwx)))
    statistic <- beta[2] / se[2]
    p_value <- 2 * stats::pnorm(abs(statistic), lower.tail = FALSE)
    z <- stats::qnorm(.975)
    table <- data.frame(
      term = c("(Intercept)", "sei"), estimate = beta, se = se,
      statistic = beta / se,
      p = 2 * stats::pnorm(abs(beta / se), lower.tail = FALSE),
      lower = beta - z * se, upper = beta + z * se,
      stringsAsFactors = FALSE
    )
    stats <- data.frame(
      test = "Egger", model = model,
      method = if (model == "random") tau_method else "inverse-variance",
      studies = k, tau2 = tau2, estimate = beta[2], se = se[2],
      statistic = statistic, p = p_value, stringsAsFactors = FALSE
    )
  } else {
    pooled <- sum(yi / vi) / sum(1 / vi)
    variance <- vi - 1 / sum(1 / vi)
    if (any(variance <= 0)) {
      stop("Begg's test requires at least three studies with positive variances",
           call. = FALSE)
    }
    standardized <- (yi - pooled) / sqrt(variance)
    rank_test <- stats::cor.test(standardized, vi, method = "kendall",
                                 exact = FALSE, continuity = TRUE)
    tau <- unname(rank_test$estimate)
    z <- stats::qnorm(1 - rank_test$p.value / 2) * sign(tau)
    table <- data.frame(test = "Begg", estimate = tau, statistic = z,
                        p = rank_test$p.value, stringsAsFactors = FALSE)
    stats <- data.frame(test = "Begg", model = "rank-correlation",
                        method = "Kendall", studies = k, tau2 = NA_real_,
                        estimate = tau, se = NA_real_, statistic = z,
                        p = rank_test$p.value, stringsAsFactors = FALSE)
  }
  structure(list(table = table, stats = stats, data = x$data,
                 studies = x$table, measure = x$measure, scale = x$scale,
                 effect_label = x$effect_label, call = match.call()),
            class = c("mstats_meta_bias", "mstats_report"))
}

print.mstats_meta_bias <- function(x, ...) {
  s <- x$stats
  cat("Test for small-study effects: ", s$test, "\n", sep = "")
  cat("Number of studies = ", s$studies, "\n", sep = "")
  if (s$test == "Egger") {
    cat("Model: ", s$model, " (", s$method, ")\n", sep = "")
    cat("Slope = ", format_values(s$estimate),
        "; SE = ", format_values(s$se),
        "; z = ", format_values(s$statistic),
        "; p = ", format_values(s$p), "\n", sep = "")
  } else {
    cat("Kendall's tau = ", format_values(s$estimate),
        "; z = ", format_values(s$statistic),
        "; p = ", format_values(s$p), "\n", sep = "")
  }
  cat("Interpret cautiously: asymmetry can have causes other than publication bias, and these tests have low power.\n")
  invisible(x)
}

meta_trimfill <- function(x, model = NULL,
                          estimator = c("L0", "R0", "Q0"), side = NULL,
                          maxiter = 100L) {
  if (!inherits(x, "mstats_meta_data")) {
    stop("`x` must be created by `meta_set()` or `meta_esize()`",
         call. = FALSE)
  }
  if (!requireNamespace("metafor", quietly = TRUE)) {
    stop("install the optional 'metafor' package to run trim-and-fill",
         call. = FALSE)
  }
  if (is.null(model)) model <- meta_value(x$model, "random")
  model <- match.arg(model, c("random", "common", "fixed"))
  estimator <- match.arg(estimator)
  if (!is.null(side)) side <- match.arg(side, c("left", "right"))
  if (!is.numeric(maxiter) || length(maxiter) != 1L || is.na(maxiter) ||
      !is.finite(maxiter) || maxiter < 1 || maxiter != floor(maxiter)) {
    stop("`maxiter` must be one positive whole number", call. = FALSE)
  }
  if (nrow(x$table) < 3L) {
    stop("trim-and-fill requires at least three studies", call. = FALSE)
  }
  method <- if (model == "random") meta_value(x$method, "REML") else "FE"
  fit <- metafor::rma.uni(yi = x$table$yi, vi = x$table$sei^2,
                          method = method)
  args <- list(x = fit, estimator = estimator, maxiter = as.integer(maxiter),
               verbose = FALSE)
  if (!is.null(side)) args$side <- side
  adjusted <- do.call(metafor::trimfill, args)
  yi <- as.numeric(adjusted$yi)
  vi <- as.numeric(adjusted$vi)
  imputed <- as.logical(adjusted$fill)
  if (length(yi) != length(vi) || length(yi) != length(imputed)) {
    stop("metafor returned inconsistent trim-and-fill results",
         call. = FALSE)
  }
  study <- c(x$table$study,
             paste0("Imputed ", seq_len(sum(imputed))))
  study <- study[seq_along(yi)]
  augmented <- data.frame(study = study, yi = yi, sei = sqrt(vi),
                          imputed = imputed, stringsAsFactors = FALSE)
  table <- data.frame(
    measure = x$effect_label, estimate = as.numeric(adjusted$b[1]),
    se = as.numeric(adjusted$se[1]),
    statistic = as.numeric(adjusted$zval[1]),
    p = as.numeric(adjusted$pval[1]),
    lower = as.numeric(adjusted$ci.lb[1]),
    upper = as.numeric(adjusted$ci.ub[1]),
    prediction_lower = NA_real_, prediction_upper = NA_real_,
    stringsAsFactors = FALSE
  )
  stats <- data.frame(
    studies_observed = nrow(x$table), studies_imputed = sum(imputed),
    side = adjusted$side, estimator = estimator, model = model,
    method = method, tau2 = as.numeric(adjusted$tau2),
    stringsAsFactors = FALSE
  )
  structure(list(table = table, stats = stats, studies = augmented,
                 data = x$data, fit = adjusted, measure = x$measure,
                 scale = x$scale, effect_label = x$effect_label,
                 call = match.call()),
            class = c("mstats_meta_trimfill", "mstats_report"))
}

print.mstats_meta_trimfill <- function(x, ...) {
  s <- x$stats
  cat("Trim-and-fill sensitivity analysis\n")
  cat("Model: ", s$model, " (", s$method, ")\n", sep = "")
  cat("Estimator: ", s$estimator, "; side: ", s$side, "\n", sep = "")
  cat("Observed studies = ", s$studies_observed,
      "; imputed studies = ", s$studies_imputed, "\n", sep = "")
  cat("Adjusted estimate = ", format_values(x$table$estimate),
      " (SE = ", format_values(x$table$se), "; 95% CI [",
      format_values(x$table$lower), ", ",
      format_values(x$table$upper), "])\n", sep = "")
  cat("This is a sensitivity analysis; imputed studies are model-based, not observed evidence.\n")
  invisible(x)
}
