# Pairwise comparisons of factor-level margins after an mStats model.

pwcompare <- function(fit, ..., mcompare = "noadjust", level = 95,
                      control = NULL, display = "cieffects", sort = FALSE,
                      at = NULL, over = NULL, asbalanced = TRUE,
                      eform = FALSE, adjustall = FALSE) {
  check_fit(fit)
  z_value(level)
  methods <- c("noadjust", "bonferroni", "sidak", "tukey", "scheffe",
               "snk", "duncan", "dunnett")
  if (!is.character(mcompare) || length(mcompare) != 1L || is.na(mcompare) ||
      !mcompare %in% methods) {
    stop("'mcompare' must be one of: ", paste(methods, collapse = ", "),
         call. = FALSE)
  }
  displays <- c("cieffects", "pveffects", "effects", "cimargins", "groups")
  if (!is.character(display) || length(display) != 1L || is.na(display) ||
      !display %in% displays) {
    stop("'display' must be one of: ", paste(displays, collapse = ", "),
         call. = FALSE)
  }
  check_flags(list(sort = sort, asbalanced = asbalanced, eform = eform,
                   adjustall = adjustall))
  if (adjustall && !mcompare %in% c("bonferroni", "sidak")) {
    stop("'adjustall' requires mcompare = 'bonferroni' or 'sidak'",
         call. = FALSE)
  }
  if (display == "groups" && mcompare == "dunnett") {
    stop("'groups' requires comparisons among every pair of margins",
         call. = FALSE)
  }
  if (!is.null(control) && (length(control) != 1L || is.na(control))) {
    stop("'control' must be one non-missing margin label", call. = FALSE)
  }
  if (!is.null(control) && mcompare != "dunnett") {
    stop("'control' is only used with mcompare = 'dunnett'", call. = FALSE)
  }
  if (mcompare == "dunnett" && !requireNamespace("mvtnorm", quietly = TRUE)) {
    stop("mcompare = 'dunnett' requires the optional 'mvtnorm' package",
         call. = FALSE)
  }

  expressions <- rlang::exprs(...)
  specifications <- lapply(expressions, function(e) {
    if (rlang::is_call(e, ":")) all.vars(e) else {
      value <- all.vars(e)
      if (length(value) == 1L) value else character()
    }
  })
  if (!length(specifications) || any(lengths(specifications) == 0L)) {
    stop("name at least one factor predictor to compare", call. = FALSE)
  }
  m <- fit$model
  predictors <- all.vars(stats::delete.response(m$terms))
  variables <- unique(unlist(specifications, use.names = FALSE))
  if (length(setdiff(variables, predictors))) {
    stop("'", setdiff(variables, predictors)[1], "' is not a model predictor",
         call. = FALSE)
  }
  labels <- attr(m$terms, "term.labels")
  for (name in variables) {
    column <- m$data[[name]]
    is_factor_term <- is.factor(column) || is.character(column) ||
      is.logical(column) || any(grepl(paste0("factor(", name, ")"), labels,
                                      fixed = TRUE))
    if (!is_factor_term) {
      stop("'", name, "' must be a factor predictor; use factor() in the model",
           call. = FALSE)
    }
    if (name %in% base::names(at) || name %in% over) {
      stop("the comparison factor cannot also be fixed with 'at' or 'over'",
           call. = FALSE)
    }
  }
  if (mcompare %in% c("tukey", "snk", "duncan", "dunnett") &&
      !fit$command %in% c("regress", "anova")) {
    stop("this adjustment requires a linear or ANOVA model", call. = FALSE)
  }
  if (mcompare %in% c("tukey", "snk", "duncan", "dunnett") &&
      any(grepl("robust|cluster", fit$notes, ignore.case = TRUE))) {
    stop("this adjustment does not support robust or clustered standard errors",
         call. = FALSE)
  }

  value_label <- function(name, value) {
    original <- m$data[[name]]
    value_labels <- attr(original, "labels", exact = TRUE)
    if (is.null(value_labels)) return(as.character(value))
    at <- match(as.character(value), as.character(value_labels))
    shown <- as.character(value)
    found <- !is.na(at)
    shown[found] <- base::names(value_labels)[at[found]]
    shown
  }

  factor_levels <- function(name) {
    value <- m$data[[name]]
    if (is.factor(value)) levels(droplevels(value)) else {
      sort(unique(value[!is.na(value)]))
    }
  }

  one_term <- function(specification) {
    name <- specification[1]
    at_spec <- at
    if (length(specification) > 1L) {
      for (other in specification[-1]) {
        if (other %in% base::names(at_spec)) {
          stop("joint comparisons set their factor levels automatically; remove '",
               other, "' from 'at'", call. = FALSE)
        }
        at_spec[[other]] <- factor_levels(other)
      }
    }
    margin <- do.call(margins, c(list(fit), list(as.name(name)),
                                list(at = at_spec, over = over, level = level,
                                     asbalanced = asbalanced)))
    row_parts <- lapply(margin$table$term, function(label) {
      strsplit(label, ", ", fixed = TRUE)[[1]]
    })
    row_values <- lapply(row_parts, function(parts) {
      vapply(specification, function(variable) {
        selected <- parts[startsWith(parts, paste0(variable, "="))]
        if (!length(selected)) NA_character_ else {
          sub(paste0("^", variable, "="), "", selected[1])
        }
      }, "")
    })
    context <- vapply(row_parts, function(parts) {
      keep <- !vapply(parts, function(part) any(vapply(
        specification, function(variable) startsWith(part,
                                                       paste0(variable, "=")),
        logical(1))), logical(1))
      paste(parts[keep], collapse = ", ")
    }, "")
    group_indices <- split(seq_along(margin$estimates),
                           factor(context, levels = unique(context)))
    lapply(seq_along(group_indices), function(group_number) {
      key <- names(group_indices)[group_number]
      index <- group_indices[[group_number]]
      k <- length(index)
      if (k < 2L) stop("each comparison set needs at least two margins",
                       call. = FALSE)
      values <- unname(margin$estimates[index])
      rows <- margin$table[index, , drop = FALSE]
      raw_levels <- do.call(rbind, row_values[index])
      if (is.null(dim(raw_levels))) raw_levels <- matrix(raw_levels, ncol = 1L)
      shown_levels <- lapply(seq_along(specification), function(j) {
        value_label(specification[j], raw_levels[, j])
      })
      shown <- if (length(specification) == 1L) shown_levels[[1]] else {
        vapply(seq_len(k), function(j) paste(vapply(seq_along(specification),
          function(i) paste0(specification[i], "=", shown_levels[[i]][j]),
          ""), collapse = "#"), "")
      }
      raw_label <- if (length(specification) == 1L) raw_levels[, 1] else {
        apply(raw_levels, 1, paste, collapse = "#")
      }
      if (mcompare == "dunnett") {
        control_index <- if (is.null(control)) 1L else {
          which(shown == as.character(control) |
                  raw_label == as.character(control))
        }
        if (length(control_index) != 1L) {
          stop("'control' must match exactly one displayed margin", call. = FALSE)
        }
        first <- rep(control_index, k - 1L)
        second <- setdiff(seq_len(k), control_index)
      } else {
        pairs <- utils::combn(seq_len(k), 2L)
        first <- pairs[1, ]
        second <- pairs[2, ]
      }
      # Pair rows are differences in the same level order as Stata: second - first.
      contrast <- matrix(0, nrow = length(first), ncol = k)
      contrast[cbind(seq_along(first), first)] <- -1
      contrast[cbind(seq_along(second), second)] <- 1
      estimate <- drop(contrast %*% values)
      margin_gradient <- margin$gradients[index, , drop = FALSE]
      gradient <- contrast %*% margin_gradient
      vc <- gradient %*% fit$vcov %*% t(gradient)
      se <- sqrt(pmax(diag(vc), 0))
      statistic <- estimate / se
      df <- fit$df
      raw_p <- 2 * stats::pt(-abs(statistic), df = df)
      comparisons <- length(estimate)
      alpha <- 1 - level / 100
      order_means <- rank(values, ties.method = "first")
      span <- abs(order_means[second] - order_means[first]) + 1L
      p <- switch(mcompare,
        noadjust = raw_p,
        bonferroni = pmin(1, raw_p * comparisons),
        sidak = 1 - (1 - raw_p)^comparisons,
        tukey = stats::ptukey(abs(statistic) * sqrt(2), nmeans = k, df = df,
                              lower.tail = FALSE),
        scheffe = stats::pf(statistic^2 / (k - 1), k - 1, df,
                            lower.tail = FALSE),
        snk = stats::ptukey(abs(statistic) * sqrt(2), nmeans = span, df = df,
                            lower.tail = FALSE),
        duncan = 1 - (1 - stats::ptukey(abs(statistic) * sqrt(2),
                                        nmeans = span, df = df,
                                        lower.tail = FALSE))^(1 / (span - 1)),
        dunnett = dunnett_p_cov(statistic, vc, df)
      )
      critical <- switch(mcompare,
        noadjust = stats::qt(1 - alpha / 2, df),
        bonferroni = stats::qt(1 - alpha / (2 * comparisons), df),
        sidak = stats::qt((1 + (1 - alpha)^(1 / comparisons)) / 2, df),
        tukey = stats::qtukey(1 - alpha, nmeans = k, df = df) / sqrt(2),
        scheffe = sqrt((k - 1) * stats::qf(1 - alpha, k - 1, df)),
        snk = stats::qtukey(1 - alpha, nmeans = span, df = df) / sqrt(2),
        duncan = stats::qtukey(1 - (1 - alpha)^(span - 1),
                                nmeans = span, df = df) / sqrt(2),
        dunnett = dunnett_critical_cov(vc, df, alpha)
      )
      reported_estimate <- if (eform) exp(estimate) else estimate
      reported_se <- if (eform) exp(estimate) * se else se
      lower <- estimate - critical * se
      upper <- estimate + critical * se
      if (eform) {
        lower <- exp(lower)
        upper <- exp(upper)
      }
      context_label <- if (nzchar(key)) paste0(", ", key) else ""
      heading <- paste0(paste(specification, collapse = "#"), context_label)
      tab <- data.frame(
        term = heading,
        contrast = paste(shown[second], "vs", shown[first]),
        mean1 = values[first], mean2 = values[second],
        estimate = reported_estimate, se = reported_se, df = df,
        statistic = statistic, p = p, lower = lower, upper = upper,
        mcompare = mcompare, stringsAsFactors = FALSE
      )
      means <- data.frame(term = heading, level = shown, estimate = values,
                          se = sqrt(pmax(diag(margin$margins_vcov)[index], 0)),
                          lower = rows$lower, upper = rows$upper,
                          stringsAsFactors = FALSE)
      if (display == "groups") {
        means$groups <- compact_letters(k, first, second, p, alpha, values)
      }
      if (isTRUE(sort)) {
        if (display %in% c("cimargins", "groups")) {
          means <- means[order(means$estimate), , drop = FALSE]
        } else {
          tab <- tab[order(tab$estimate), , drop = FALSE]
        }
      }
      list(table = tab, means = means,
           raw = list(estimate = estimate, se = se, p = raw_p, df = df),
           stats = data.frame(term = heading, levels = k,
                              comparisons = comparisons, df = df))
    })
  }
  result <- unlist(lapply(specifications, one_term), recursive = FALSE)
  if (adjustall) {
    total <- sum(vapply(result, function(x) length(x$raw$estimate), integer(1)))
    alpha <- 1 - level / 100
    for (i in seq_along(result)) {
      x <- result[[i]]
      p <- if (mcompare == "bonferroni") pmin(1, x$raw$p * total) else {
        1 - (1 - x$raw$p)^total
      }
      critical <- if (mcompare == "bonferroni") {
        stats::qt(1 - alpha / (2 * total), df = x$raw$df)
      } else stats::qt((1 + (1 - alpha)^(1 / total)) / 2,
                       df = x$raw$df)
      lower <- x$raw$estimate - critical * x$raw$se
      upper <- x$raw$estimate + critical * x$raw$se
      if (eform) {
        lower <- exp(lower)
        upper <- exp(upper)
      }
      result[[i]]$table$p <- p
      result[[i]]$table$lower <- lower
      result[[i]]$table$upper <- upper
    }
  }
  table <- do.call(rbind, lapply(result, `[[`, "table"))
  means <- do.call(rbind, lapply(result, `[[`, "means"))
  stats <- do.call(rbind, lapply(result, `[[`, "stats"))
  new_report("mstats_pwcompare",
             list(table = table, means = means, stats = stats,
                  mcompare = mcompare, level = level, display = display,
                  sort = sort, at = at, over = over,
                  asbalanced = asbalanced, eform = eform,
                  adjustall = adjustall),
             lapply(result, function(x) list(title = x$stats$term,
                                             table = x$table,
                                             means = x$means)))
}

print.mstats_pwcompare <- function(x, ...) {
  print_report(x, function(report, width) {
    tab <- report$table
    if (x$display %in% c("cimargins", "groups")) {
      means <- report$means
      fields <- list(c("Level", means$level),
                     c("Margin", format_values(means$estimate)),
                     c("Std. err.", format_values(means$se)))
      if (x$display == "groups") {
        fields <- c(fields, list(c("Groups", means$groups)))
      } else {
        fields <- c(fields, list(c("Lower", format_values(means$lower)),
                                 c("Upper", format_values(means$upper))))
      }
    } else {
      fields <- list(c("Contrast", tab$contrast),
                     c("Difference", format_values(tab$estimate)),
                     c("Std. err.", format_values(tab$se)))
      if (x$display != "cieffects") {
        fields <- c(fields, list(c("t", format_values(tab$statistic)),
                                 c("p", format_values(tab$p))))
      }
      if (x$display != "pveffects") {
        fields <- c(fields, list(c("Lower", format_values(tab$lower)),
                                 c("Upper", format_values(tab$upper))))
      }
    }
    c(paste0(report$title, " [", x$mcompare, "]"),
      table_lines(fields, width))
  })
  invisible(x)
}
