\name{ci}
\alias{ci_means}
\alias{ci_proportions}
\alias{ci_variances}
\alias{cii_means}
\alias{cii_proportions}
\alias{cii_variances}
\title{Confidence intervals}
\description{Modelled on Stata's \code{ci} and \code{cii}.}
\usage{
ci_means(data, ..., poisson = FALSE, exposure = NULL, level = 95)
ci_proportions(data, ..., exact = FALSE, wald = FALSE, wilson = FALSE,
               agresti = FALSE, jeffreys = FALSE, level = 95)
ci_variances(data, ..., sd = FALSE, bonett = FALSE, level = 95)
cii_means(n, mean, sd, poisson = FALSE, level = 95)
cii_proportions(n, k, exact = FALSE, wald = FALSE, wilson = FALSE,
                agresti = FALSE, jeffreys = FALSE, level = 95)
cii_variances(n, variance, kurtosis = NULL, sd = FALSE, bonett = FALSE,
              level = 95)
}
\arguments{
  \item{data}{A data frame; may be grouped.}
  \item{...}{Variables.}
  \item{poisson, exposure}{Exact Poisson intervals for counts. For
    \code{cii_means} with \code{poisson}, give exposure and events.}
  \item{exact, wald, wilson, agresti, jeffreys}{Kind of binomial interval;
    exact by default.}
  \item{sd, bonett}{Report standard deviations; use Bonett's interval.}
  \item{n, mean, k, variance, kurtosis}{Summary numbers. With \code{sd},
    \code{variance} is a standard deviation.}
  \item{level}{Confidence level in percent.}
}
\value{A report with estimates and limits in \code{table}.}
\examples{
ci_means(mtcars, mpg, wt)
cii_proportions(20, 2, wilson = TRUE)
}
