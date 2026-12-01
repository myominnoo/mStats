\name{duplicates}
\alias{duplicates}
\alias{print.mstats_duplicates}
\title{Report, tag or drop duplicate observations}
\description{Modelled on Stata's \code{duplicates}.}
\usage{
duplicates(data, ...,
           action = c("report", "examples", "list", "tag", "drop"),
           generate = NULL, force = FALSE)

\method{print}{mstats_duplicates}(x, ...)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Variables to compare; all when empty.}
  \item{action}{What to do.}
  \item{generate}{With \code{"tag"}, the new variable, holding the number of
    other copies.}
  \item{force}{Needed to drop duplicates judged on some variables only.}
  \item{x}{A result object.}
}
\details{Missing values count as equal. Groups in grouped data are ignored.}
\value{A report object, or for \code{"tag"} and \code{"drop"} a data frame.}
\examples{
duplicates(mtcars, cyl, gear)
head(duplicates(mtcars, cyl, action = "tag", generate = "copies"))
}
