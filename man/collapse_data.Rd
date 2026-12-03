\name{collapse_data}
\alias{collapse_data}
\title{Make a dataset of summary statistics}
\description{Modelled on Stata's \code{collapse}.}
\usage{
collapse_data(data, ..., cw = FALSE)
}
\arguments{
  \item{data}{A data frame; group it with \code{dplyr::group_by()} to work within groups.}
  \item{...}{Named statistics such as \code{m = mean(x)}. A bare variable
    means its mean.}
  \item{cw}{Drop rows with a missing value in any variable used.}
}
\details{Statistics: \code{mean}, \code{median}, \code{p1} to \code{p99},
\code{sd}, \code{semean}, \code{sebinomial}, \code{sepoisson}, \code{sum},
\code{rawsum}, \code{count}, \code{percent}, \code{max}, \code{min},
\code{iqr}, \code{first}, \code{last}, \code{firstnm} and \code{lastnm}.
\code{sum} of all-missing values is 0. Weights are not supported, so
\code{rawsum} equals \code{sum}.}
\value{One row per group, sorted by the grouping variables.}
\examples{
collapse_data(mtcars, mpg = mean(mpg), n = count(mpg))
if (requireNamespace("dplyr", quietly = TRUE)) {
  mtcars |>
    dplyr::group_by(am) |>
    collapse_data(mpg = mean(mpg), n = count(mpg), p75 = p75(wt))
}
}
