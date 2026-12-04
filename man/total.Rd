\name{total}
\alias{total}
\alias{print.mstats_total}
\title{Estimate Unweighted Totals}
\description{
Estimate sums and analytic standard errors for one or more numeric variables,
optionally within subgroups.
}
\usage{
total(data, ..., by = NULL, level = 95)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Numeric columns selected with tidyselect syntax.}
  \item{by}{Optional column or columns defining subgroups.}
  \item{level}{Confidence level as a percentage.}
}
\value{
An \code{mstats_total} report. Its table contains the variable, subgroup,
number of nonmissing observations, estimated total, standard error and
confidence limits. Use \code{report_table()} to obtain the table.
}
\details{
For an unweighted sample, the estimated total is the sample sum and the
estimated standard error is \eqn{\sqrt{n}s}, where \eqn{s} is the sample
standard deviation. Confidence intervals use a t critical value with
\eqn{n-1} degrees of freedom. Missing values are excluded separately for each
variable. Survey weights, cluster-robust standard errors, and survey-design
adjustments are not implemented.
}
\examples{
d <- data.frame(events = c(1, 2, 0, 4), group = c("a", "a", "b", "b"))
total(d, events, by = group)
}
