# Zero-truncated Poisson, against Stata's [R] tpoisson example 1.

block("tpoisson-runshoes-1", "tpoisson", "[R] tpoisson, example 1", {
  d <- stata_data("runshoes")
  fit <- tpoisson(d, shoes ~ rpweek + mpweek + male + age + married)
  stata("log likelihood", "-86.257994", fit$stats$ll)
  stata("LR chi-squared", "22.75", fit$stats$chi2)
  stata("model degrees of freedom", "5", fit$stats$df_model)
  stata("model p-value", ".0004", fit$stats$p)
  stata("coefficients", c(".1575811", ".0210673", ".0446134",
                           ".0185565", "-.1283912"),
        fit$table$estimate[match(c("rpweek", "mpweek", "male", "age",
                                   "married"),
                                 fit$table$term)])
  against("intercept coefficient, Stata manual reference", -1.205844,
          fit$table$estimate[fit$table$term == "(Intercept)"])
  stata("standard errors", c(".1097893", ".0091113", ".2444626",
                              ".0137786", ".2785044"),
        fit$table$se[match(c("rpweek", "mpweek", "male", "age",
                             "married"), fit$table$term)])
  against("intercept standard error, Stata manual reference", .6619774,
          fit$table$se[fit$table$term == "(Intercept)"])
})

block("tpoisson-upper-conditional", "tpoisson", "independent interval-truncation likelihood", {
  d <- data.frame(
    x = rep(seq(-1, 1, length.out = 50), each = 4),
    ll = rep(0:3, 50),
    ul = rep(c(5, 6, 7, Inf), 50))
  position <- rep(seq_len(50) %% 3, each = 4) %% 3
  d$y <- d$ll + 1 + position
  fit <- tpoisson(d, y ~ x, ll = ll, ul = ul)
  design <- stats::model.matrix(y ~ x, d)
  objective <- function(beta) {
    mu <- exp(drop(design %*% beta))
    probability <- stats::ppois(d$ul - 1, mu) - stats::ppois(d$ll, mu)
    -sum(stats::dpois(d$y, mu, log = TRUE) - log(probability))
  }
  reference <- stats::optim(c(0, 0), objective, method = "BFGS",
                            control = list(reltol = 1e-12))
  against("independent truncated-likelihood coefficients",
          reference$par, coef(fit))
  against("independent truncated log likelihood",
          -reference$value, fit$stats$ll)
})

block("tnbreg-medpar-1", "tnbreg", "[R] tnbreg, example 1", {
  d <- stata_data("medpar")
  fit <- tnbreg(d, los ~ died + hmo + type2 + type3, cluster = provnum)
  stata("log pseudolikelihood", "-4737.535", fit$stats$ll)
  stata("Wald chi-squared", "36.01", fit$stats$chi2)
  stata("model p-value", ".0000", fit$stats$p)
  same_as("cluster count", "54", fit$stats$clusters, kind = "package")
  names <- c("died", "hmo", "type2", "type3", "(Intercept)")
  estimates <- fit$table$estimate[match(names, fit$table$term)]
  stata("coefficients", c("-.0754173", ".2685095", ".7668101",
                           "2.224028"), estimates[-1L])
  against("died coefficient, Stata manual reference", -.2521884,
          estimates[1L])
  standard_errors <- fit$table$se[match(names, fit$table$term)]
  stata("robust standard errors", c(".061533", ".0533132", ".0666474",
                                    ".034727"), standard_errors[c(1:3, 5)])
  against("type3 robust standard error, Stata manual reference", .2183505,
          standard_errors[4L])
  stata("log dispersion parameter", "-.630108",
        fit$table$estimate[fit$table$term == "/lnalpha"])
  stata("dispersion parameter", ".5325343", fit$stats$alpha)
})

block("tnbreg-constant-conditional", "tnbreg", "independent constant-dispersion likelihood", {
  set.seed(515)
  n <- 300L
  d <- data.frame(x = stats::rnorm(n), ll = rep(0L, n))
  mu <- exp(.3 + .4 * d$x)
  delta <- .7
  d$y <- stats::rnbinom(n, size = mu / delta, mu = mu)
  while (any(d$y <= d$ll)) {
    at <- d$y <= d$ll
    d$y[at] <- stats::rnbinom(sum(at), size = mu[at] / delta,
                              mu = mu[at])
  }
  fit <- tnbreg(d, y ~ x, ll = ll, dispersion = "constant")
  design <- stats::model.matrix(y ~ x, d)
  objective <- function(theta) {
    mean <- exp(drop(design %*% theta[1:2]))
    delta <- exp(theta[3])
    size <- mean / delta
    -sum(stats::dnbinom(d$y, size = size, mu = mean, log = TRUE) -
      stats::pnbinom(d$ll, size = size, mu = mean,
                     lower.tail = FALSE, log.p = TRUE))
  }
  reference <- stats::optim(c(0, 0, log(.5)), objective, method = "BFGS",
                            control = list(reltol = 1e-11, maxit = 1000))
  against("independent constant-dispersion coefficients",
          reference$par, fit$coefficients, tolerance = 5e-6)
  against("independent constant-dispersion log likelihood",
          -reference$value, fit$stats$ll)
})
