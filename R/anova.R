# anova_model: analysis of variance and covariance, modelled on Stata's `anova`.

residual_ss <- function(x, y) {
  sum(stats::lm.fit(x, y)$residuals^2)
}

# `formula` such as y ~ a * b. As in Stata, variables are categorical unless
# listed in `continuous`.
anova_report <- function(frame, formula, continuous, sequential) {
  for (name in setdiff(all.vars(formula[[3]]), continuous)) {
    p <- categorise(frame[[name]], name, FALSE)
    frame[[name]] <- factor(p$code)
  }
  contrasts <- lapply(Filter(is.factor, frame), function(f) "contr.sum")
  x <- stats::model.matrix(formula, frame,
                           contrasts.arg = if (length(contrasts)) contrasts)
  y <- stats::model.response(stats::model.frame(formula, frame))
  term <- attr(x, "assign")
  labels <- attr(stats::terms(formula), "term.labels")
  full <- stats::lm.fit(x, y)
  rss <- sum(full$residuals^2)
  total <- sum((y - mean(y))^2)
  model_df <- full$rank - 1
  residual_df <- length(y) - full$rank
  rank_of <- function(columns) qr(x[, columns, drop = FALSE])$rank
  effect <- do.call(rbind, lapply(seq_along(labels), function(i) {
    if (sequential) {
      before <- term < i
      after <- term <= i
      ss <- residual_ss(x[, before, drop = FALSE], y) -
        residual_ss(x[, after, drop = FALSE], y)
      df <- rank_of(after) - rank_of(before)
    } else {
      without <- term != i
      ss <- residual_ss(x[, without, drop = FALSE], y) - rss
      df <- full$rank - rank_of(without)
    }
    data.frame(source = gsub(":", "#", labels[i]), ss = ss, df = df)
  }))
  if (!sequential && full$rank < ncol(x)) {
    warning("some cells are empty or terms are collinear: partial sums of ",
            "squares depend on the coding and may differ from Stata's",
            call. = FALSE)
  }
  rows <- rbind(data.frame(source = "Model", ss = total - rss, df = model_df),
                effect,
                data.frame(source = "Residual", ss = rss, df = residual_df),
                data.frame(source = "Total", ss = total, df = length(y) - 1))
  rows$ms <- rows$ss / rows$df
  rows$F <- rows$ms / (rss / residual_df)
  rows$F[rows$source %in% c("Residual", "Total")] <- NA
  rows$p <- stats::pf(rows$F, rows$df, residual_df, lower.tail = FALSE)
  r2 <- 1 - rss / total
  list(table = rows,
       stats = data.frame(
         n = length(y), r2 = r2,
         r2_adjusted = 1 - (1 - r2) * (length(y) - 1) / residual_df,
         root_mse = sqrt(rss / residual_df)))
}

anova_model <- function(data, formula, continuous = NULL, sequential = FALSE) {
  check_data(data)
  check_flags(list(sequential = sequential))
  if (!inherits(formula, "formula") || length(formula) != 3L) {
    stop("`formula` must look like y ~ a * b", call. = FALSE)
  }
  used <- all.vars(formula)
  if (!all(used %in% names(data))) {
    stop("variable '", setdiff(used, names(data))[1], "' is not in the data",
         call. = FALSE)
  }
  if (!all(continuous %in% used)) {
    stop("'continuous' must name variables of the formula", call. = FALSE)
  }
  response <- all.vars(formula[[2]])
  result <- by_group(data, function(rows) {
    frame <- data.frame(lapply(data[used], function(v) take(v, rows)),
                        check.names = FALSE)
    for (name in c(response, continuous)) {
      frame[[name]] <- as.numeric(unclass(frame[[name]]))
    }
    complete <- rowSums(is.na(frame)) == 0
    frame <- data.frame(lapply(frame, function(v) take(v, complete)),
                        check.names = FALSE)
    if (nrow(frame) < 2L) stop("not enough observations", call. = FALSE)
    anova_report(frame, formula, continuous, sequential)
  })
  new_report("mstats_anova",
             list(table = result$table,
                  stats = collect_stats(result$reports),
                  sequential = sequential), result$reports)
}

print.mstats_anova <- function(x, ...) {
  print_report(x, function(report, width) {
    a <- report$table
    s <- report$stats
    blank <- function(v, text) ifelse(is.na(v), "", text)
    c(fit_text(paste0("Number of obs = ", s$n, "   R-squared = ",
                      format_fixed(s$r2, 4)), width),
      fit_text(paste0("Root MSE = ", format_values(s$root_mse),
                      "   Adj R-squared = ",
                      format_fixed(s$r2_adjusted, 4)), width),
      table_lines(list(
        c("Source", a$source),
        c(if (x$sequential) "Seq. SS" else "Partial SS", format_values(a$ss)),
        c("df", format_values(a$df)), c("MS", format_values(a$ms)),
        c("F", blank(a$F, format_fixed(a$F, 2))),
        c("Prob>F", blank(a$p, format_fixed(a$p, 4)))), width,
        left = integer()))
  })
}
