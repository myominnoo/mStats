\name{brier}
\alias{brier}
\alias{print.mstats_brier}
\title{Brier Score Decomposition}
\description{
Compute the Brier score and its Yates, Sanders, and Murphy decompositions for
binary outcomes and forecast probabilities.
}
\usage{
brier(data, outcome, forecast, group = 10)
}
\arguments{
  \item{data}{A data frame, optionally grouped with dplyr.}
  \item{outcome}{A numeric or logical 0/1 outcome column.}
  \item{forecast}{A numeric column of probabilities from 0 to 1.}
  \item{group}{Requested number of forecast groups for grouped decomposition
  measures. Tied forecast values stay in the same group, so the result can
  contain fewer groups.}
}
\value{
An \code{mstats_brier} report. Its table contains the Brier score, calibration
and resolution components, ROC area, Spiegelhalter test, and sample summaries.
Use \code{report_table()} to obtain the values.
}
\details{
Rows missing either the outcome or forecast are omitted. Each subgroup needs
both outcome values. Forecast quantile groups are approximately equal in size
and never divide tied forecasts. The ROC p-value tests whether forecasts for
positive outcomes tend to be higher than those for negative outcomes. No
weights are supported.
}
\examples{
d <- data.frame(y = c(0, 0, 1, 1), p = c(.1, .3, .6, .8))
brier(d, y, p, group = 2)
}
