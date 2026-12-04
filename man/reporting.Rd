\name{reporting}
\alias{report_table}
\alias{report_stats}
\alias{tidy.mstats_fit}
\alias{glance.mstats_fit}
\title{Extract model and report data for downstream tools}
\description{
Access the tabular components of an mStats report and, when the optional
\pkg{broom} package is installed, convert fitted models to tidy coefficient
and model-summary data frames.
}
\usage{
report_table(x)
report_stats(x)

\method{tidy}{mstats_fit}(x, conf.int = FALSE, conf.level = 0.95,
  exponentiate = FALSE, ...)
\method{glance}{mstats_fit}(x, ...)
}
\arguments{
  \item{x}{An mStats report or fitted model.}
  \item{conf.int}{Include a confidence interval for each coefficient.}
  \item{conf.level}{Confidence level for the intervals, between 0 and 1.}
  \item{exponentiate}{Exponentiate coefficient estimates and confidence limits.}
  \item{...}{Further arguments; currently ignored.}
}
\details{
\code{report_table()} returns a report's \code{table} data frame, and
\code{report_stats()} returns its \code{stats} component. They do not format or
modify the data. \code{as.data.frame()} remains an alias for the report table.

The broom methods return one row per coefficient or one row per fitted model,
using the conventional \code{term}, \code{estimate}, \code{std.error},
\code{statistic}, \code{p.value}, \code{conf.low} and \code{conf.high}
columns where applicable. The \pkg{broom} package is suggested, not required by
\pkg{mStats}.
}
\value{
For \code{report_table()} and \code{report_stats()}, the corresponding data
frame. \code{tidy()} returns a coefficient data frame; \code{glance()} returns
a one-row model-summary data frame.
}
\examples{
fit <- logistic(mtcars, am, wt)
report_table(fit)
report_stats(fit)
if (requireNamespace("broom", quietly = TRUE)) {
  broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE)
  broom::glance(fit)
}
}
