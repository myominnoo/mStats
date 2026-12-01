\name{inspect}
\alias{inspect}
\alias{print.mstats_inspect}
\title{Quick look at numeric variables}
\description{Modelled on Stata's \code{inspect}: counts of negative, zero,
positive, integer, non-integer, unique and missing values, with a small
histogram.}
\usage{
inspect(data, ...)

\method{print}{mstats_inspect}(x, ...)
}
\arguments{
  \item{data}{A data frame; may be grouped.}
  \item{...}{Variables, using \pkg{tidyselect} syntax. All when empty.}
  \item{x}{A result object.}
}
\details{Non-numeric variables are counted as missing. \code{unique} is
\code{NA} when there are more than 99 unique values. The histogram has five
equal-width bins.}
\value{An object whose \code{table} element is a data frame of counts.}
\examples{
inspect(airquality, Ozone, Wind)
}
