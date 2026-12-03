\name{stcox}
\alias{stcox}
\alias{streg}
\alias{stcrreg}
\title{Survival regression}
\description{Modelled on Stata's \code{stcox}, \code{streg} and \code{stcrreg}.}
\usage{
stcox(data, ..., ties = "breslow", nohr = FALSE, strata = NULL,
      vce = "default", cluster = NULL, level = 95)
streg(data, ..., distribution = "weibull", time = FALSE, nohr = FALSE,
      vce = "default", cluster = NULL, noconstant = FALSE, level = 95)
stcrreg(data, ..., compete, noshr = FALSE, level = 95)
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
  \item{compete}{An expression marking competing events, such as
    \code{compete = type == 2}. Competing events must be censored in
    \code{stset}.}
  \item{noshr}{Report coefficients instead of subhazard ratios.}
  \item{level}{Confidence level in percent.}
}
\details{
Time-varying covariates by option, frailty, ancillary-parameter models,
generalized gamma and weights are not supported.

\code{stcrreg} fits Fine and Gray's proportional subhazards model with
\code{survival::finegray()} and robust standard errors. It does not support
delayed entry; its standard errors can differ from Stata's in the fourth
significant digit.
}
\value{A fit that works with \code{\link{predict.mstats_fit}},
\code{test_parm} and \code{lincom}.}
\examples{
lung <- survival::lung
lung$dead <- lung$status - 1
s <- stset(lung, time, failure = dead)
stcox(s, age, sex)
streg(s, age, sex, distribution = "weibull")
mgus <- survival::mgus2
mgus$etime <- with(mgus, ifelse(pstat == 1, ptime, futime))
mgus$event <- with(mgus, ifelse(pstat == 1, 1, 2 * death))
s2 <- stset(mgus, etime, failure = event, failure_values = 1)
stcrreg(s2, age, sex, compete = event == 2)
}
