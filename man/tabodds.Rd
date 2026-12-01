\name{tabodds}
\alias{tabodds}
\alias{mhodds}
\title{Odds by exposure level}
\description{Modelled on Stata's \code{tabodds} and \code{mhodds}.}
\usage{
tabodds(data, case, exposure, weight = NULL, or = FALSE, adjust = NULL,
        base = 1, level = 95)
mhodds(data, case, exposure, ..., by = NULL, weight = NULL, compare = NULL,
       level = 95)
}
\arguments{
  \item{data}{A data frame.}
  \item{case}{Case indicator: 0 or not 0.}
  \item{exposure}{Exposure variable.}
  \item{...}{Variables to control for.}
  \item{weight}{A frequency-weight variable.}
  \item{or}{Report odds ratios against the \code{base} level.}
  \item{adjust}{Variables for Mantel-Haenszel adjustment.}
  \item{base}{Number of the reference level.}
  \item{by}{Variables whose strata are reported separately.}
  \item{compare}{Two exposure values to compare, the first against the
    second.}
  \item{level}{Confidence level in percent.}
}
\details{
With more than two exposure levels and no \code{compare}, \code{mhodds} gives
the approximate odds ratio for a one-unit increase.
}
\value{A report with \code{table} and \code{stats}.}
\examples{
d <- data.frame(case = c(1, 0, 1, 0, 1, 0), dose = c(1, 1, 2, 2, 3, 3),
                n = c(5, 40, 10, 30, 12, 14))
tabodds(d, case, dose, weight = n)
mhodds(d, case, dose, weight = n)
}
