\name{summ}
\alias{summ}
\alias{print.mstats_summ}
\alias{as.data.frame.mstats_report}
\title{Summary statistics}
\description{Modelled on Stata's \code{summarize}.}
\usage{
summ(data, ..., detail = FALSE, separator = 5)

\method{print}{mstats_summ}(x, ...)

\method{as.data.frame}{mstats_report}(x, row.names = NULL, optional = FALSE, ...)
}
\arguments{
  \item{data}{A data frame; \code{dplyr} groups act like Stata's \code{bysort}.}
  \item{...}{Variables, using \pkg{tidyselect} syntax. All when empty.}
  \item{detail}{Add percentiles, the four smallest and largest values,
    variance, skewness and kurtosis.}
  \item{separator}{Draw a line after this many variables; 0 for none.}
  \item{x}{A result object.}
  \item{row.names, optional}{Ignored.}
}
\details{
Only numeric and logical variables are summarised; others show 0 observations,
as strings do in Stata. Percentiles are \code{quantile} type 2. Skewness and
kurtosis use central moments divided by the number of observations; kurtosis is
not excess kurtosis. Weights are not supported.
}
\value{An object whose \code{table} element is a data frame of statistics.
\code{as.data.frame} returns that table for any mStats report.}
\examples{
summ(mtcars, mpg, wt)
summ(mtcars, mpg, detail = TRUE)
}
