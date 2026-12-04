\name{symmetry}
\alias{symmetry}
\alias{print.mstats_symmetry}
\title{Symmetry and Marginal Homogeneity Tests for Paired Categories}
\description{
Test whether matched categorical responses have a symmetric cross-tabulation
and whether their marginal distributions are homogeneous.
}
\usage{
symmetry(data, before, after)
}
\arguments{
  \item{data}{A data frame with one row per matched pair.}
  \item{before}{Column containing the first categorical response; selected by name.}
  \item{after}{Column containing the second categorical response; selected by name.}
}
\value{
An \code{mstats_symmetry} report. Its \code{table} contains the test name,
chi-squared statistic, degrees of freedom, and p-value; \code{contingency}
contains the paired-category table. Use \code{as.data.frame()} or
\code{report_table()} to obtain the test results.
}
\details{
The report includes Bowker's asymptotic test of complete table symmetry and
the Stuart-Maxwell asymptotic test of marginal homogeneity. Incomplete pairs
are excluded and counted. Factor levels determine table order; otherwise,
numeric categories are sorted numerically and other categories alphabetically.

The exact symmetry test, Bickenboller and no-diagonal marginal-homogeneity
tests, linear-trend test, and frequency weights are not implemented.
}
\examples{
d <- data.frame(
  before = c("agree", "agree", "disagree", "disagree", "unsure"),
  after = c("agree", "disagree", "agree", "unsure", "agree")
)
symmetry(d, before, after)
}
