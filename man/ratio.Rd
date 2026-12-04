\name{ratio}
\alias{ratio}
\alias{print.mstats_ratio}
\title{Estimate a Ratio of Sample Totals}
\description{
Estimate the ratio of two variable totals with a linearized standard error,
optionally within subgroups.
}
\usage{
ratio(data, numerator, denominator, by = NULL, level = 95)
}
\arguments{
  \item{data}{A data frame.}
  \item{numerator}{Numeric column in the numerator total.}
  \item{denominator}{Numeric column in the denominator total.}
  \item{by}{Optional column or columns defining subgroups.}
  \item{level}{Confidence level as a percentage.}
}
\value{
An \code{mstats_ratio} report. Its table contains the numerator and denominator
names, subgroup, number of complete observations, ratio, standard error and
confidence limits. Use \code{report_table()} to obtain the table.
}
\details{
The estimate is the ratio of the sample totals. Its standard error uses the
delta-method linearization of the ratio; confidence intervals use a t critical
value with \eqn{n-1} degrees of freedom. Rows missing either variable are
excluded. Survey weights, standardization, multiple ratio expressions and
postestimation tests are not implemented.
}
\examples{
d <- data.frame(events = c(1, 2, 4), population = c(10, 20, 40))
ratio(d, events, population)
}
