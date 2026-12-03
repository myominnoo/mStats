\name{epi_curve}
\alias{epi_curve}
\alias{print.mstats_epi_curve}
\title{Onsets by time interval for an epidemic curve}
\description{Counts cases by day, week, month, year or hour of onset and lists
  every interval from the first to the last, including those with no cases.
  The result plots directly as a column chart, for example with
  \code{ggplot2::geom_col()}.}
\usage{
epi_curve(data, onset, interval = "day")

\method{print}{mstats_epi_curve}(x, ...)
}
\arguments{
  \item{data}{A data frame. Group it with \code{dplyr::group_by()} to count
    separately for each group; all groups share the same intervals.}
  \item{onset}{A date or date-time variable.}
  \item{interval}{One of \code{"hour"}, \code{"day"}, \code{"week"},
    \code{"month"} or \code{"year"}. Weeks start on Monday.}
  \item{x}{A result object.}
  \item{...}{Not used.}
}
\value{An object with a \code{table} data frame holding \code{period},
  \code{cases} and \code{cumulative}, with the grouping columns first when the
  data are grouped. Observations with a missing onset are not counted; their
  number is in \code{n_missing}.}
\examples{
d <- data.frame(onset = as.Date("2024-03-01") + c(0, 0, 1, 3, 3, 3, 6))
epi_curve(d, onset)
epi_curve(d, onset, "week")
}
