# roctab and roccomp: modelled on Stata's nonparametric ROC commands.
# Areas are Mann-Whitney statistics; standard errors and the comparison of
# correlated areas follow DeLong, DeLong and Clarke-Pearson (1988).

roc_reference <- function(x, name) {
  if (!(is.numeric(x) || is.logical(x))) {
    stop("'", name, "' must be numeric: 0 for normal, anything else for abnormal",
         call. = FALSE)
  }
  as.numeric(unclass(x)) != 0
}

# DeLong's placement values for one classifier, with frequency weights
delong_parts <- function(score, abnormal, w) {
  pos <- score[abnormal]
  neg <- score[!abnormal]
  wp <- w[abnormal]
  wn <- w[!abnormal]
  n1 <- sum(wp)
  n0 <- sum(wn)
  # for each abnormal value: share of normals below it (ties count half)
  below <- function(v, ref, wr) {
    vapply(v, function(s) sum(wr * ((ref < s) + 0.5 * (ref == s))), numeric(1))
  }
  v10 <- below(pos, neg, wn) / n0
  v01 <- (n1 - below(neg, pos, wp)) / n1
  list(area = sum(wp * v10) / n1, v10 = v10, v01 = v01, wp = wp, wn = wn,
       n1 = n1, n0 = n0)
}

delong_covariance <- function(parts) {
  k <- length(parts)
  n1 <- parts[[1]]$n1
  n0 <- parts[[1]]$n0
  wp <- parts[[1]]$wp
  wn <- parts[[1]]$wn
  area <- vapply(parts, `[[`, numeric(1), "area")
  s10 <- s01 <- matrix(0, k, k)
  for (i in seq_len(k)) for (j in seq_len(k)) {
    s10[i, j] <- sum(wp * (parts[[i]]$v10 - area[i]) * (parts[[j]]$v10 - area[j])) /
      (n1 - 1)
    s01[i, j] <- sum(wn * (parts[[i]]$v01 - area[i]) * (parts[[j]]$v01 - area[j])) /
      (n0 - 1)
  }
  s10 / n1 + s01 / n0
}

roc_curve <- function(score, abnormal, w) {
  cuts <- sort(unique(score))
  sens <- vapply(cuts, function(c) sum(w[abnormal & score >= c]), numeric(1)) /
    sum(w[abnormal])
  spec <- vapply(cuts, function(c) sum(w[!abnormal & score < c]), numeric(1)) /
    sum(w[!abnormal])
  n <- sum(w)
  correct <- (sens * sum(w[abnormal]) + spec * sum(w[!abnormal])) / n
  data.frame(cutpoint = c(paste("( >=", format_values(cuts), ")"),
                          paste("( >", format_values(max(cuts)), ")")),
             value = c(cuts, max(cuts)),
             sensitivity = c(sens, 0), specificity = c(spec, 1),
             correct = c(correct, sum(w[!abnormal]) / n),
             lr_positive = c(sens, 0) / (1 - c(spec, 1)),
             lr_negative = (1 - c(sens, 0)) / c(spec, 1),
             stringsAsFactors = FALSE)
}

roc_rows <- function(data, ref, scores, w) {
  keep <- !is.na(ref) & w > 0
  for (s in scores) keep <- keep & !is.na(s)
  keep
}

roctab <- function(data, reference, classifier, detail = FALSE,
                   graph = FALSE, weight = NULL, level = 95) {
  check_data(data)
  check_flags(list(detail = detail, graph = graph))
  z <- z_value(level)
  r <- some_columns(data, rlang::enquo(reference))
  k <- some_columns(data, rlang::enquo(classifier))
  if (length(r) != 1L || length(k) != 1L) {
    stop("`roctab` needs a reference and a classification variable",
         call. = FALSE)
  }
  w <- weight_values(data, rlang::enquo(weight))
  ref <- data[[r]]
  score <- as.numeric(unclass(data[[k]]))
  keep <- roc_rows(data, ref, list(score), w)
  abnormal <- roc_reference(ref[keep], names(data)[r])
  score <- score[keep]
  w <- w[keep]
  if (all(abnormal) || !any(abnormal)) {
    stop("the reference variable needs both normal and abnormal subjects",
         call. = FALSE)
  }
  parts <- delong_parts(score, abnormal, w)
  se <- sqrt(delong_covariance(list(parts))[1, 1])
  stats <- data.frame(n = sum(w), area = parts$area, se = se,
                      lower = parts$area - z * se, upper = parts$area + z * se)
  curve <- roc_curve(score, abnormal, w)
  if (graph) roc_plot(list(curve), names(data)[k], parts$area)
  new_report("mstats_roctab",
             list(stats = stats, table = curve, detail = detail,
                  variables = names(data)[c(r, k)], level = level),
             list())
}

roc_plot <- function(curves, labels, areas) {
  graphics::plot(c(0, 1), c(0, 1), type = "n", xlab = "1 - specificity",
                 ylab = "Sensitivity", xlim = c(0, 1), ylim = c(0, 1))
  graphics::abline(0, 1, col = "grey")
  for (i in seq_along(curves)) {
    graphics::lines(1 - curves[[i]]$specificity, curves[[i]]$sensitivity,
                    type = "o", pch = 20, cex = 0.6, col = i, lty = i)
  }
  graphics::legend("bottomright", bty = "n", col = seq_along(curves),
                   lty = seq_along(curves),
                   legend = paste0(labels, " ROC area: ", format_fixed(areas, 4)))
}

roccomp <- function(data, reference, ..., contrast = NULL, graph = FALSE,
                    weight = NULL, level = 95) {
  check_data(data)
  check_flags(list(graph = graph))
  z <- z_value(level)
  r <- some_columns(data, rlang::enquo(reference))
  if (length(r) != 1L) stop("name one reference variable", call. = FALSE)
  k <- select_columns(data, ...)
  if (length(k) < 2L) {
    stop("`roccomp` needs at least two classification variables",
         call. = FALSE)
  }
  w <- weight_values(data, rlang::enquo(weight))
  ref <- data[[r]]
  scores <- lapply(k, function(i) as.numeric(unclass(data[[i]])))
  keep <- roc_rows(data, ref, scores, w)
  abnormal <- roc_reference(ref[keep], names(data)[r])
  w <- w[keep]
  scores <- lapply(scores, `[`, keep)
  parts <- lapply(scores, delong_parts, abnormal = abnormal, w = w)
  v <- delong_covariance(parts)
  area <- vapply(parts, `[[`, numeric(1), "area")
  m <- length(k)
  default_contrast <- is.null(contrast)
  if (default_contrast) {
    contrast <- cbind(diag(m - 1), 0) - cbind(0, diag(m - 1))
  } else {
    contrast <- rbind(contrast)
    if (ncol(contrast) != m || any(abs(rowSums(contrast)) > 1e-12)) {
      stop("each row of 'contrast' needs ", m, " values that add to zero",
           call. = FALSE)
    }
  }
  diff <- contrast %*% area
  middle <- contrast %*% v %*% t(contrast)
  df <- qr(middle)$rank
  chi2 <- drop(t(diff) %*% general_inverse(middle) %*% diff)
  se <- sqrt(diag(v))
  table <- data.frame(variable = names(data)[k], n = sum(w), area = area,
                      se = se, lower = area - z * se, upper = area + z * se,
                      stringsAsFactors = FALSE)
  if (graph) {
    roc_plot(lapply(scores, roc_curve, abnormal = abnormal, w = w),
             names(data)[k], area)
  }
  new_report("mstats_roccomp",
             list(table = table, vcov = v,
                  stats = data.frame(chi2 = chi2, df = df,
                                     p = stats::pchisq(chi2, df, lower.tail = FALSE)),
                  contrast = contrast, level = level,
                  default_contrast = default_contrast),
             list())
}

# generalized inverse by eigen decomposition, so no MASS import is needed
general_inverse <- function(x) {
  e <- eigen(x, symmetric = TRUE)
  keep <- e$values > max(e$values) * 1e-10
  e$vectors[, keep, drop = FALSE] %*% (t(e$vectors[, keep, drop = FALSE]) /
                                         e$values[keep])
}

roc_area_lines <- function(stub, n, area, se, lower, upper, level, width) {
  columns <- list(c("", stub), c("Obs", format_values(n)),
                  c("ROC area", format_fixed(area, 4)),
                  c("Std. err.", format_fixed(se, 4)),
                  c(paste0("[", level, "% conf."), format_fixed(lower, 5)),
                  c("interval]", format_fixed(upper, 5)))
  table_lines(columns, width)
}

print.mstats_roctab <- function(x, ...) {
  width <- getOption("width")
  if (x$detail) {
    t <- x$table
    pct <- function(v) paste0(formatC(100 * v, format = "f", digits = 2), "%")
    ratio <- function(v) ifelse(is.finite(v), formatC(v, format = "f", digits = 4), "")
    cat("Detailed report of sensitivity and specificity\n")
    cat(table_lines(list(c("Cutpoint", t$cutpoint),
                         c("Sensitivity", pct(t$sensitivity)),
                         c("Specificity", pct(t$specificity)),
                         c("Correctly classified", pct(t$correct)),
                         c("LR+", ratio(t$lr_positive)),
                         c("LR-", ratio(t$lr_negative))), width),
        sep = "\n")
    cat("\n")
  }
  s <- x$stats
  cat(roc_area_lines("", s$n, s$area, s$se, s$lower, s$upper, x$level, width),
      sep = "\n")
  invisible(x)
}

print.mstats_roccomp <- function(x, ...) {
  width <- getOption("width")
  t <- x$table
  cat(roc_area_lines(t$variable, t$n, t$area, t$se, t$lower, t$upper, x$level,
                     width), sep = "\n")
  s <- x$stats
  h0 <- if (x$default_contrast) {
    paste0("H0: ", paste0("area(", t$variable, ")", collapse = " = "))
  } else "H0: Comparison as defined by the contrast matrix"
  cat(h0, "\n", sprintf("chi2(%d) = %s   Prob>chi2 = %s", as.integer(s$df),
                        formatC(s$chi2, format = "f", digits = 2),
                        formatC(s$p, format = "f", digits = 4)), "\n", sep = "")
  invisible(x)
}
