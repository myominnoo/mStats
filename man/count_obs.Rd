\name{count_obs}
\alias{count_obs}
\alias{print.mstats_count}
\title{Count observations}
\description{Modelled on Stata's \code{count}.}
\usage{
count_obs(data, ...)

\method{print}{mstats_count}(x, ...)
}
\arguments{
  \item{data}{A data frame; may be grouped.}
  \item{...}{Conditions on the variables, like Stata's \code{if}. All must hold.}
  \item{x}{A result object.}
}
\details{A condition that is \code{NA} does not count. This differs from Stata,
where a numeric missing value compares as larger than any number.}
\value{An object whose \code{table} element holds the count \code{n}.}
\examples{
count_obs(airquality)
count_obs(airquality, Ozone > 50, Month == 8)
}
