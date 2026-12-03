\name{ranksum}
\alias{ranksum}
\alias{signrank}
\alias{nptrend}
\title{Rank tests}
\description{Modelled on Stata's \code{ranksum} and \code{signrank}.}
\usage{
ranksum(data, x, by, exact = NULL)
signrank(data, x, y = NULL, mu = 0, exact = NULL)
nptrend(data, x, by)
}
\arguments{
  \item{data}{A data frame.}
  \item{x}{A numeric variable.}
  \item{by}{A variable with two groups.}
  \item{y, mu}{A matched variable, or a constant to compare with.}
  \item{exact}{Compute the exact permutation p-value; by default done for 200
    observations or fewer.}
}
\value{A report with rank sums in \code{table} and tests in \code{stats}.}
\examples{
ranksum(mtcars, mpg, by = am)
signrank(sleep, extra)
nptrend(PlantGrowth, weight, by = group)
}
