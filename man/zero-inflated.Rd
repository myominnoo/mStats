\name{zero-inflated}
\alias{zip}
\alias{zinb}
\title{Zero-inflated count regression}
\description{Fits zero-inflated Poisson or negative-binomial count models,
modelled on Stata's \code{zip} and \code{zinb}.}
\usage{
zip(data, ..., irr = FALSE, exposure = NULL, offset = NULL,
    vce = "default", cluster = NULL, weight = NULL, noconstant = FALSE,
    level = 95)
zinb(data, ..., irr = FALSE, exposure = NULL, offset = NULL,
     vce = "default", cluster = NULL, weight = NULL, noconstant = FALSE,
     level = 95)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{An outcome then predictors, or an outcome formula.}
  \item{irr}{Exponentiate count-equation coefficients as incidence-rate ratios.}
  \item{exposure, offset}{Positive exposure or an additive log-scale offset.}
  \item{vce}{\code{"default"} or \code{"robust"}.}
  \item{cluster}{A variable defining clusters for robust standard errors.}
  \item{weight}{Frequency weights.}
  \item{noconstant}{Omit the count-equation intercept.}
  \item{level}{Confidence level in percent.}
}
\details{These models combine a structural-zero probability with a count
distribution. The current inflation equation has an intercept only; use it
when a common structural-zero process is appropriate. Missing observations are
excluded consistently from both components.}
\value{An \code{mstats_fit} object. Its \code{table} includes count,
dispersion (for \code{zinb()}) and inflation parameters.}
\examples{
zip(warpbreaks, breaks, wool, irr = TRUE)
zinb(MASS::quine, Days, Sex, Age)
}
