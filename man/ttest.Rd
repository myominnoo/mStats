\name{ttest}
\alias{ttest}
\alias{ttesti}
\alias{prtest}
\alias{prtesti}
\title{Tests of means and proportions}
\description{Modelled on Stata's \code{ttest} and \code{prtest}.}
\usage{
ttest(data, x, y = NULL, by = NULL, mu = NULL, unpaired = FALSE,
      unequal = FALSE, welch = FALSE, level = 95)
ttesti(..., unequal = FALSE, welch = FALSE, level = 95)
prtest(data, x, y = NULL, by = NULL, p = NULL, level = 95)
prtesti(..., count = FALSE, level = 95)
}
\arguments{
  \item{data}{A data frame; may be grouped.}
  \item{x, y}{Variables. With \code{y}, \code{ttest} is paired unless
    \code{unpaired = TRUE}.}
  \item{by}{A variable with two groups.}
  \item{mu, p}{The mean or proportion under the null hypothesis.}
  \item{unpaired, unequal, welch}{Treat \code{y} as independent; allow
    unequal variances (Satterthwaite or Welch degrees of freedom).}
  \item{...}{Summary numbers. \code{ttesti}: n, mean, sd, mu; or n1, mean1,
    sd1, n2, mean2, sd2. \code{prtesti}: n, p, p0; or n1, p1, n2, p2.}
  \item{count}{Read the proportions as counts.}
  \item{level}{Confidence level in percent.}
}
\details{Clustered data are not supported.}
\value{A report with \code{table} and \code{stats}.}
\examples{
ttest(mtcars, mpg, by = am)
ttesti(24, 62.6, 15.8, 75)
prtesti(30, 0.4, 45, 0.67)
}
