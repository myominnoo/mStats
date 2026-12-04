\name{stintreg}
\alias{stintreg}
\title{Parametric Regression for Interval-Censored Event Times}
\usage{
stintreg(data, lower, upper, ..., distribution = "weibull", time = FALSE,
  nohr = FALSE, tratio = FALSE, vce = "default", cluster = NULL,
  weight = NULL, noconstant = FALSE, level = 95)
}
\arguments{
  \item{data}{A data frame containing the endpoints and model variables.}
  \item{lower, upper}{Numeric lower and upper event-time endpoints. Equal
  endpoints represent exact times; zero or missing lower endpoints represent
  left censoring; a missing upper endpoint represents right censoring. Rows
  with both endpoints missing, or zero lower and missing upper endpoints, are
  omitted.}
  \item{...}{Bare predictor names or predictor expressions, such as
  \code{factor(treatment)}.}
  \item{distribution}{One of \code{"exponential"}, \code{"weibull"},
  \code{"lognormal"}, or \code{"loglogistic"}.}
  \item{time}{Fit exponential or Weibull model in the accelerated failure-time
  metric.}
  \item{nohr}{Report coefficients instead of hazard ratios for exponential
  and Weibull PH models.}
  \item{tratio}{Exponentiate coefficients and report time ratios. For
  exponential and Weibull models, also set \code{time = TRUE}.}
  \item{vce}{Use model-based or robust standard errors.}
  \item{cluster}{Optional cluster identifier for robust standard errors.}
  \item{weight}{Optional frequency-weight variable.}
  \item{noconstant}{Omit the intercept.}
  \item{level}{Confidence level for intervals.}
}
\description{
Fits parametric models to exact, left-censored, right-censored, and
interval-censored event times. No \code{stset()} call is needed. The fit
supports exponential, Weibull, lognormal, and loglogistic distributions.
Gompertz, generalized gamma, strata, offsets, ancillary covariates, and survey
weights are not supported.
}
\value{
An \code{mstats_fit} object. The default prediction is median event time;
\code{type = "xb"} returns the fitted log-time location.
}
\examples{
\dontrun{
fit <- stintreg(d, lower, upper, treatment, distribution = "weibull")
coef(fit)
predict(fit, type = "time")
}
}
\seealso{\code{streg()}, \code{stcox()}, \code{survival::survreg()}}
