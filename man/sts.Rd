\name{sts}
\alias{sts_list}
\alias{sts_test}
\alias{sts_graph}
\alias{sts_generate}
\alias{strate}
\title{Survivor functions, tests and rates}
\description{Modelled on Stata's \code{sts} and \code{strate}.}
\usage{
sts_list(data, by = NULL, cumhaz = FALSE, failure = FALSE, at = NULL,
         level = 95, max_rows = 100)
sts_test(data, groups, test = "logrank", strata = NULL)
sts_graph(data, by = NULL, cumhaz = FALSE, failure = FALSE, ci = FALSE,
          level = 95, ...)
sts_generate(data, type = c("survival", "cumhaz"), name = NULL)
strate(data, ..., per = 1, smr = NULL, level = 95)
}
\arguments{
  \item{data}{Data declared with \code{\link{stset}}.}
  \item{by, groups}{Grouping variables.}
  \item{cumhaz, failure}{Nelson-Aalen cumulative hazard, or the failure
    function.}
  \item{at}{Times at which to report.}
  \item{test}{\code{"logrank"}, \code{"wilcoxon"}, \code{"tware"} or
    \code{"peto"}.}
  \item{strata}{Stratifying variables.}
  \item{ci}{Draw confidence limits.}
  \item{...}{For \code{sts_graph}, plot settings; for \code{strate},
    grouping variables.}
  \item{per}{Report rates per this many units of time.}
  \item{smr}{Variable holding standard rates, for standardized mortality
    ratios.}
  \item{level}{Confidence level in percent.}
  \item{max_rows}{Rows to print.}
  \item{type}{For \code{sts_generate()}, whether to generate Kaplan--Meier
    \code{"survival"} estimates or Nelson--Aalen \code{"cumhaz"} estimates.}
  \item{name}{For \code{sts_generate()}, the name of the generated numeric
    column.}
}
\details{Smoothed hazard curves and adjusted survivor functions are not
supported.}
\value{A report with a \code{table}; \code{sts_graph} returns the plotted
values invisibly.}
\examples{
lung <- survival::lung
lung$dead <- lung$status - 1
s <- stset(lung, time, failure = dead)
sts_list(s, by = sex, at = c(100, 500))
sts_test(s, sex)
strate(s, sex, per = 1000)
}
