# Predicted survival curves after stcox or streg.

stcurve_profiles <- function(fit, at) {
  variables <- all.vars(stats::delete.response(fit$model$terms))
  source <- fit$model$data[variables]
  if (!length(variables)) {
    profile <- data.frame(.profile = 1L)[, FALSE, drop = FALSE]
    profile$.profile <- 1L
    return(profile)
  }
  default <- source[1, , drop = FALSE]
  for (name in variables) {
    value <- source[[name]]
    available <- value[!is.na(value)]
    if (is.numeric(value) && !is.factor(value)) {
      default[[name]] <- mean(available)
    } else {
      levels <- unique(available)
      counts <- tabulate(match(available, levels))
      default[[name]] <- levels[which.max(counts)]
    }
  }
  if (!is.null(at)) {
    if (is.data.frame(at)) {
      settings <- at
    } else if (is.list(at) && !is.null(names(at)) && all(nzchar(names(at)))) {
      settings <- expand.grid(at, KEEP.OUT.ATTRS = FALSE,
                             stringsAsFactors = FALSE)
    } else {
      stop("'at' must be a named list or data frame of covariate values",
           call. = FALSE)
    }
    unknown <- setdiff(names(settings), variables)
    if (length(unknown)) {
      stop("'at' contains a variable not used by the model: ", unknown[1],
           call. = FALSE)
    }
    if (!nrow(settings)) stop("'at' must contain at least one profile",
                              call. = FALSE)
    profile <- default[rep(1L, nrow(settings)), , drop = FALSE]
    for (name in names(settings)) {
      value <- settings[[name]]
      if (is.factor(source[[name]])) {
        profile[[name]] <- factor(value, levels = levels(source[[name]]))
      } else if (is.factor(settings[[name]])) {
        profile[[name]] <- as.character(value)
      } else {
        profile[[name]] <- value
      }
    }
  } else {
    profile <- default
  }
  if (anyNA(profile)) stop("covariate profiles contain missing values",
                           call. = FALSE)
  profile$.profile <- paste0("Profile ", seq_len(nrow(profile)))
  if (!is.null(fit$model$extra$strata)) {
    labels <- levels(factor(fit$model$extra$strata))
    original_profiles <- profile$.profile
    profile <- profile[rep(seq_len(nrow(profile)), times = length(labels)), ,
                       drop = FALSE]
    profile$.stratum <- rep(seq_along(labels), each = length(original_profiles))
    profile$.profile <- paste0("Stratum ",
                               rep(labels, each = length(original_profiles)),
                               " - ", rep(original_profiles, times = length(labels)))
  }
  rownames(profile) <- NULL
  profile
}

streg_curve <- function(fit, profile, times, type) {
  x <- design_matrix(fit, profile)
  p <- ncol(x)
  b <- fit$coefficients
  eta <- drop(x %*% b[seq_len(p)])
  dist <- fit$distribution
  a <- if (length(dist$ancillary)) b[[p + 1L]] else 0
  t <- pmax(times, .Machine$double.xmin)
  if (dist$name %in% c("exponential", "weibull")) {
    shape <- if (dist$name == "weibull") exp(a) else 1
    log_h <- if (dist$aft) shape * (log(t) - eta) else eta + shape * log(t)
    cumhaz <- exp(pmin(log_h, 700))
    hazard <- shape * cumhaz / t
    survival <- exp(-cumhaz)
  } else if (dist$name == "gompertz") {
    gamma <- a
    base <- if (abs(gamma) < 1e-10) t else expm1(gamma * t) / gamma
    cumhaz <- exp(eta) * base
    hazard <- exp(eta + gamma * t)
    survival <- exp(-cumhaz)
  } else {
    scale <- exp(a)
    z <- (log(t) - eta) / scale
    if (dist$name == "lognormal") {
      survival <- stats::pnorm(z, lower.tail = FALSE)
      hazard <- exp(stats::dnorm(z, log = TRUE) -
                      stats::pnorm(z, lower.tail = FALSE, log.p = TRUE)) /
        (scale * t)
    } else {
      survival <- stats::plogis(-z)
      hazard <- stats::plogis(z) / (scale * t)
    }
    cumhaz <- -log(survival)
  }
  estimate <- switch(type, survival = survival, failure = 1 - survival,
                     cumhaz = cumhaz, hazard = hazard)
  data.frame(time = times, estimate = estimate)
}

stcox_baseline <- function(fit, stratum = NULL) {
  frame <- fit$cox_frame
  if (!is.null(stratum)) {
    keep <- frame$s == stratum
    frame <- lapply(frame, function(x) {
      if (is.matrix(x)) x[keep, , drop = FALSE] else x[keep]
    })
  }
  times <- sort(unique(frame$t[frame$d == 1]))
  lp <- drop(frame$x %*% fit$coefficients)
  risk_weight <- exp(pmin(lp, 700))
  increment <- vapply(times, function(time) {
    risk <- frame$t0 < time & frame$t >= time
    event <- frame$t == time & frame$d == 1
    d <- sum(event)
    risk_sum <- sum(risk_weight[risk])
    if (fit$ties == "efron" && d > 1) {
      event_sum <- sum(risk_weight[event])
      sum(1 / (risk_sum - (seq.int(0, d - 1) / d) * event_sum))
    } else d / risk_sum
  }, numeric(1))
  data.frame(time = times, hazard = cumsum(increment))
}

cox_hazard_kernel <- function(u, kernel) {
  switch(kernel,
    gaussian = stats::dnorm(u),
    epanechnikov = .75 * pmax(1 - u^2, 0) * (abs(u) <= 1),
    rectangular = .5 * (abs(u) <= 1),
    triangular = pmax(1 - abs(u), 0),
    biweight = 15 / 16 * pmax(1 - u^2, 0)^2 * (abs(u) <= 1),
    cosine = pi / 4 * cos(pi * u / 2) * (abs(u) <= 1),
    optcosine = 1 / (2 * sqrt(2)) * cos(pi * u / (2 * sqrt(2))) *
      (abs(u) <= sqrt(2)))
}

stcox_smoothed_hazard <- function(fit, profile, times, bandwidth, kernel,
                                  boundary) {
  x <- design_matrix(fit, profile)
  multiplier <- exp(sum(drop(x) * fit$coefficients))
  stratum <- if (".stratum" %in% names(profile)) profile$.stratum else NULL
  baseline <- stcox_baseline(fit, stratum)
  increment <- diff(c(0, baseline$hazard))
  u <- outer(times, baseline$time, "-") / bandwidth
  values <- drop(cox_hazard_kernel(u, kernel) %*%
                   (increment * multiplier)) / bandwidth
  if (boundary) {
    reflected <- outer(times, -baseline$time, "+") / bandwidth
    values <- values + drop(cox_hazard_kernel(reflected, kernel) %*%
                              (increment * multiplier)) / bandwidth
  }
  values
}

#' Plot survival curves after Cox or parametric survival regression
#'
#' @param fit A fit from [stcox()] or [streg()].
#' @param type Curve to draw: survival, failure, cumulative hazard, or hazard.
#' @param at Optional named list or data frame of covariate values. Unspecified
#'   covariates are set to their means (numeric) or modes (categorical).
#' @param times Optional nonnegative analysis times. By default the observed
#'   failure times are used.
#' @param bandwidth Positive bandwidth for the smoothed Cox hazard. The
#'   default is selected using base R's normal-reference rule.
#' @param kernel Kernel for smoothing Cox hazard contributions.
#' @param boundary Reflect hazard contributions around time zero for boundary
#'   correction.
#' @param ... Plot settings passed to [graphics::plot()].
#'
#' @return The plotted values, invisibly, as a data frame with profile, time,
#'   and estimate columns.
#' @export
stcurve <- function(fit, type = c("survival", "failure", "cumhaz", "hazard"),
                    at = NULL, times = NULL, bandwidth = NULL,
                    kernel = c("epanechnikov", "gaussian", "rectangular",
                               "triangular", "biweight", "cosine",
                               "optcosine"), boundary = TRUE, ...) {
  if (!inherits(fit, "mstats_fit") ||
      !fit$command %in% c("stcox", "streg")) {
    stop("'fit' must be an stcox() or streg() result", call. = FALSE)
  }
  type <- match.arg(type)
  check_flags(list(boundary = boundary))
  kernel <- match.arg(kernel)
  if (!is.null(bandwidth) &&
      (!is.numeric(bandwidth) || length(bandwidth) != 1L ||
       !is.finite(bandwidth) || bandwidth <= 0)) {
    stop("'bandwidth' must be NULL or one positive finite number",
         call. = FALSE)
  }
  if (fit$command != "stcox" && type == "hazard" &&
      (!is.null(bandwidth) || !missing(kernel) || !boundary)) {
    stop("kernel smoothing options apply only to Cox hazard curves",
         call. = FALSE)
  }
  if (fit$command == "stcox" && fit$ties == "exactp") {
    stop("curves after exact partial-likelihood fits are not supported",
         call. = FALSE)
  }
  profile <- stcurve_profiles(fit, at)
  observed_times <- fit$model$data[["_t"]][fit$model$rows]
  if (is.null(times)) {
    times <- sort(unique(observed_times[!is.na(observed_times)]))
  }
  if (!is.numeric(times) || !length(times) || anyNA(times) ||
      any(!is.finite(times)) || any(times < 0)) {
    stop("'times' must be finite nonnegative analysis times", call. = FALSE)
  }
  times <- sort(unique(times))
  if (fit$command == "stcox" && type == "hazard") {
    event_times <- fit$cox_frame$t[fit$cox_frame$d == 1]
    if (is.null(bandwidth)) {
      bandwidth <- if (length(unique(event_times)) > 1L) {
        stats::bw.nrd0(event_times)
      } else max(event_times, 1) / 4
    }
    if (!is.finite(bandwidth) || bandwidth <= 0) {
      bandwidth <- max(diff(range(event_times)), 1) / 4
    }
  } else {
    bandwidth <- NULL
  }
  curves <- lapply(seq_len(nrow(profile)), function(i) {
    one <- profile[i, , drop = FALSE]
    if (fit$command == "stcox") {
      if (type == "hazard") {
        return(data.frame(time = times, estimate = stcox_smoothed_hazard(
          fit, one, times, bandwidth, kernel, boundary)))
      }
      x <- design_matrix(fit, one)
      lp <- sum(drop(x) * fit$coefficients)
      stratum <- if (".stratum" %in% names(one)) one$.stratum else NULL
      baseline <- stcox_baseline(fit, stratum)
      at_time <- findInterval(times, baseline$time)
      base_hazard <- ifelse(at_time == 0, 0,
                            baseline$hazard[pmax(at_time, 1L)])
      estimate <- exp(-base_hazard * exp(lp))
      if (type == "failure") estimate <- 1 - estimate
      if (type == "cumhaz") estimate <- -log(estimate)
      return(data.frame(time = times, estimate = estimate))
    } else {
      streg_curve(fit, one, times, type)
    }
  })
  values <- do.call(rbind, lapply(seq_along(curves), function(i) {
    data.frame(profile = profile$.profile[i], curves[[i]])
  }))
  rownames(values) <- NULL
  labels <- unique(values$profile)
  ylim <- if (type == "survival") c(0, 1) else {
    range(c(0, values$estimate), finite = TRUE)
  }
  settings <- utils::modifyList(
    list(x = range(times), y = ylim, type = "n", xlab = "Analysis time",
         ylab = switch(type, survival = "Survival probability",
                       failure = "Failure probability",
                       cumhaz = "Cumulative hazard", hazard = "Hazard"),
         main = paste(tools::toTitleCase(type), "curve")), list(...))
  do.call(graphics::plot.default, settings)
  for (i in seq_along(labels)) {
    curve <- values[values$profile == labels[i], , drop = FALSE]
    graphics::lines(curve$time, curve$estimate,
                    type = if (fit$command == "stcox" && type != "hazard") {
                      "s"
                    } else "l",
                    col = i, lwd = 2)
  }
  if (length(labels) > 1L) {
    graphics::legend("topright", legend = labels,
                     col = seq_along(labels), lwd = 2, bty = "n")
  }
  invisible(values)
}
