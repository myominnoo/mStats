\name{stintcox}
\alias{stintcox}
\title{Semiparametric Cox Regression for Interval-Censored Data}
\usage{
stintcox(data, lower, upper, ..., bs_samples = 100L, weight = NULL,
  nohr = FALSE, level = 95)
}
\arguments{
  \item{data}{A data frame containing the interval endpoints and predictors.}
  \item{lower, upper}{Numeric lower and upper event-time endpoints. Zero or
  missing lower endpoints indicate left censoring; a missing upper endpoint
  indicates right censoring. Rows with both endpoints missing (or zero lower
  and missing upper endpoint) are omitted.}
  \item{...}{Bare predictor names or predictor expressions.}
  \item{bs_samples}{Number of bootstrap samples for the covariance estimate.
  Set to zero to skip standard errors.}
  \item{weight}{Optional frequency-weight variable.}
  \item{nohr}{Report log hazard-ratio coefficients rather than hazard ratios.}
  \item{level}{Confidence level for intervals.}
}
\description{
Fits a semiparametric Cox proportional-hazards model to single-record
interval-censored data using the optional \pkg{icenReg} package. The baseline
hazard is nonparametric. This implementation uses bootstrap standard errors;
its estimates and inference may differ from Stata's EM, OPG, and OIM methods.
}
\value{
An \code{mstats_fit} object. Predictions support \code{"hr"} for hazard
ratios and \code{"xb"} for log hazard ratios.
}
\examples{
\dontrun{
fit <- stintcox(d, lower, upper, age, treatment)
predict(fit)
}
}
\seealso{\code{stintreg()}, \code{stcox()}, \code{icenReg::ic_sp()}}
