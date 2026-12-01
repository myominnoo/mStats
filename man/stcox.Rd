\name{stcox}
\alias{stcox}
\alias{streg}
\title{Survival regression}
\description{Modelled on Stata's \code{stcox} and \code{streg}.}
\usage{
stcox(data, ..., ties = "breslow", nohr = FALSE, strata = NULL,
      vce = "default", cluster = NULL, level = 95)
streg(data, ..., distribution = "weibull", time = FALSE, nohr = FALSE,
      vce = "default", cluster = NULL, noconstant = FALSE, level = 95)
}
\arguments{
  \item{data}{Data declared with \code{\link{stset}}.}
  \item{...}{Predictors, or a one-sided formula.}
  \item{ties}{\code{"breslow"} (Stata's default), \code{"efron"} or
    \code{"exactp"}.}
  \item{nohr}{Report coefficients instead of hazard ratios.}
  \item{strata}{Stratifying variable.}
  \item{vce, cluster}{Robust or clustered errors. With an id, robust errors
    cluster on it.}
  \item{distribution}{\code{"exponential"}, \code{"weibull"},
    \code{"gompertz"}, \code{"lognormal"} or \code{"loglogistic"}.}
  \item{time}{Accelerated failure-time form.}
  \item{noconstant}{Leave out the constant.}
  \item{level}{Confidence level in percent.}
}
\details{
Time-varying covariates by option, frailty, ancillary-parameter models,
generalized gamma and weights are not supported.
}
\value{A fit that works with \code{\link{predict.mstats_fit}},
\code{test_parm} and \code{lincom}.}
\examples{
lung <- survival::lung
lung$dead <- lung$status - 1
s <- stset(lung, time, failure = dead)
stcox(s, age, sex)
streg(s, age, sex, distribution = "weibull")
}
