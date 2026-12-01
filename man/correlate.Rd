\name{correlate}
\alias{correlate}
\alias{pwcorr}
\title{Correlations}
\description{Modelled on Stata's \code{correlate} and \code{pwcorr}.}
\usage{
correlate(data, ..., covariance = FALSE)
pwcorr(data, ..., obs = FALSE, sig = FALSE, bonferroni = FALSE,
       sidak = FALSE, star = NULL, print = NULL)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Variables; non-numeric ones are left out.}
  \item{covariance}{Show covariances.}
  \item{obs, sig}{Show observation counts and p-values.}
  \item{bonferroni, sidak}{Adjust p-values for multiple comparisons.}
  \item{star, print}{Significance level for starring or for showing.}
}
\details{
\code{correlate} drops rows with any missing value; \code{pwcorr} uses each
pair's complete rows. Weights are not supported.
}
\value{A report with the lower triangle in \code{table}.}
\examples{
correlate(mtcars, mpg, wt, hp)
pwcorr(airquality, Ozone, Temp, Wind, sig = TRUE, obs = TRUE)
}
