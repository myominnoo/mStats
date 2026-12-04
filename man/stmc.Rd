\name{stmc}
\alias{stmc}
\alias{print.mstats_stmc}
\title{Mantel-Cox Rate Ratios}
\description{Estimate a rate ratio stratified finely by analysis time using
the Mantel-Cox score method, modelled on Stata's \code{stmc}.}
\usage{
stmc(data, exposure, ..., compare = NULL, by = NULL, missing = FALSE,
     level = 95)
}
\arguments{
  \item{data}{Data declared with \code{stset()}.}
  \item{exposure}{Binary exposure, or numeric exposure for a trend test.}
  \item{...}{Optional categorical control variables defining strata.}
  \item{compare}{Optional numerator and denominator exposure levels.}
  \item{by}{Optional grouping variable(s) for separate rate ratios.}
  \item{missing}{Whether missing values form extra categories. Currently only
  \code{FALSE} is supported.}
  \item{level}{Confidence level as a percentage.}
}
\value{An \code{mstats_stmc} report with group-specific rate ratios and score
test results.}
\details{For binary exposures, the reported log rate ratio is the Mantel-Cox
one-step estimate, the score divided by its information. Numeric exposures
with more than two distinct values use the corresponding one-step linear trend
estimate. Missing-value categories and several Stata display options are not
implemented.}
\examples{
d <- data.frame(time = 1:8, event = rep(c(1, 0), 4),
                exposed = rep(c(0, 1), 4))
s <- stset(d, time, failure = event)
stmc(s, exposed)
}
