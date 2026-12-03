\name{stci}
\alias{stci}
\alias{print.mstats_stci}
\title{Percentiles and means of survival time}
\description{Modelled on Stata's \code{stci}.}
\usage{
stci(data, by = NULL, p = 50, rmean = FALSE, emean = FALSE, level = 95)

\method{print}{mstats_stci}(x, ...)
}
\arguments{
  \item{data}{Data declared with \code{stset()}.}
  \item{by}{A variable defining groups.}
  \item{p}{Percentile: the time by which \code{p} percent have failed.}
  \item{rmean}{Restricted mean: the area under the Kaplan--Meier curve up to
    the largest observed time.}
  \item{emean}{Mean with the curve extended to zero by an exponential.}
  \item{level}{Confidence level in percent.}
  \item{x}{A report.}
  \item{...}{Ignored.}
}
\details{Percentile confidence intervals come from the log-log limits of the
survivor function (Brookmeyer and Crowley 1982); standard errors follow
Collett. A restricted mean is flagged when the largest time is censored.}
\value{A report whose \code{table} has a row per group and a total.}
\examples{
lung <- transform(survival::lung, dead = status - 1)
s <- stset(lung, time, failure = dead)
stci(s, by = sex)
stci(s, rmean = TRUE)
}
