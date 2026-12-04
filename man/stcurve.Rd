\name{stcurve}
\alias{stcurve}
\title{Plot survival curves after survival regression}
\description{Plot predicted survival-related curves after Cox or parametric
survival regression, modelled on Stata's \code{stcurve}.}
\usage{
stcurve(fit, type = c("survival", "failure", "cumhaz", "hazard"),
        at = NULL, times = NULL, ...)
}
\arguments{
  \item{fit}{A fit from \code{stcox()} or \code{streg()}.}
  \item{type}{Survival, failure, cumulative-hazard, or hazard curve.}
  \item{at}{Optional named list or data frame of covariate values. Unspecified
  covariates are set to their means (numeric) or modes (categorical).}
  \item{times}{Optional nonnegative analysis times. By default the observed
  failure times are used.}
  \item{...}{Plot settings passed to \code{graphics::plot()}.}
}
\details{Cox hazard smoothing is not supported. For stratified Cox fits,
curves are returned for each stratum and requested covariate profile.}
\value{The plotted values are returned invisibly as a data frame with profile,
time, and estimate columns.}
\examples{
lung <- transform(survival::lung, dead = status - 1)
s <- stset(lung, time, failure = dead)
fit <- stcox(s, age, sex)
stcurve(fit, at = list(sex = c(1, 2)))
}
