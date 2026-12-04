\name{stcurve}
\alias{stcurve}
\title{Plot survival curves after survival regression}
\description{Plot predicted survival-related curves after Cox or parametric
survival regression, modelled on Stata's \code{stcurve}.}
\usage{
stcurve(fit, type = c("survival", "failure", "cumhaz", "hazard"),
        at = NULL, times = NULL, bandwidth = NULL,
        kernel = c("epanechnikov", "gaussian", "rectangular", "triangular",
                   "biweight", "cosine", "optcosine"), boundary = TRUE, ...)
}
\arguments{
  \item{fit}{A fit from \code{stcox()} or \code{streg()}.}
  \item{type}{Survival, failure, cumulative-hazard, or hazard curve.}
  \item{at}{Optional named list or data frame of covariate values. Unspecified
  covariates are set to their means (numeric) or modes (categorical).}
  \item{times}{Optional nonnegative analysis times. By default the observed
  failure times are used.}
  \item{bandwidth}{Positive bandwidth for the smoothed Cox hazard. The default
    uses a normal-reference rule of thumb.}
  \item{kernel}{Kernel used to smooth the Cox hazard contributions.}
  \item{boundary}{Apply reflection correction at time zero.}
  \item{...}{Plot settings passed to \code{graphics::plot()}.}
}
\details{After a Cox fit, the hazard is estimated by kernel smoothing the
covariate-adjusted Breslow/Efron baseline hazard contributions. The default
bandwidth is selected with base R's normal-reference rule; Stata's default
bandwidth selector and boundary kernels may therefore produce slightly
different curves. The default boundary correction reflects the contributions
around time zero. For stratified Cox fits, curves are returned for each
stratum and requested covariate profile.}
\value{The plotted values are returned invisibly as a data frame with profile,
time, and estimate columns.}
\examples{
lung <- transform(survival::lung, dead = status - 1)
s <- stset(lung, time, failure = dead)
fit <- stcox(s, age, sex)
stcurve(fit, at = list(sex = c(1, 2)))
}
