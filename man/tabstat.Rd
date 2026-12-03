\name{tabstat}
\alias{tabstat}
\alias{print.mstats_tabstat}
\title{Table of chosen statistics}
\description{Modelled on Stata's \code{tabstat}.}
\usage{
tabstat(data, ..., statistics = "mean",
        columns = c("variables", "statistics"), total = TRUE,
        missing = FALSE, casewise = FALSE)

\method{print}{mstats_tabstat}(x, ...)
}
\arguments{
  \item{data}{A data frame. Group it by one variable, as with Stata's \code{by()} option, for a section per group and a total.}
  \item{...}{Numeric variables. All numeric ones when empty.}
  \item{statistics}{Any of mean, n, count, sum, max, min, range, sd, variance,
    cv, semean, skewness, kurtosis, p1, p5, p10, p25, p50, median, p75, p90,
    p95, p99, iqr and q.}
  \item{columns}{What goes across the top.}
  \item{total}{For grouped data, add overall statistics.}
  \item{missing}{For grouped data, keep the missing group.}
  \item{casewise}{Use only rows complete on all the variables.}
  \item{x}{A result object.}
}
\value{An object with a long-format \code{table} data frame.}
\examples{
tabstat(mtcars, mpg, wt, statistics = c("n", "mean", "sd"))
if (requireNamespace("dplyr", quietly = TRUE)) {
  mtcars |>
    dplyr::group_by(am) |>
    tabstat(mpg, wt, statistics = c("n", "mean", "sd"))
}
}
