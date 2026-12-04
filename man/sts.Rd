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
sts_generate(data, type = c("survival", "se_survival", "hazard",
  "se_loglog_survival", "lower_survival", "upper_survival", "failure",
  "se_failure", "lower_failure", "upper_failure", "cumhaz", "se_cumhaz",
  "lower_cumhaz", "upper_cumhaz", "risk", "failures", "s", "se(s)",
  "h", "se(lls)", "lb(s)", "ub(s)", "f", "se(f)", "lb(f)", "ub(f)",
  "na", "se(na)", "lb(na)", "ub(na)", "n", "d"), name = NULL,
  by = NULL, level = 95, fit = NULL, at = NULL)
strate(data, ..., per = 1, smr = NULL, level = 95)
}
\arguments{
  \item{data}{Data declared with \code{\link{stset}}.}
  \item{by, groups}{Grouping variables for separate summaries, tests, or
  generated functions.}
  \item{cumhaz, failure}{Nelson-Aalen cumulative hazard, or the failure
    function.}
  \item{at}{For \code{sts_list()}, times at which to report; for
  Cox-adjusted \code{sts_generate()}, one named covariate profile as a list or
  one-row data frame.}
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
    survival and failure estimates, related standard errors and confidence
    limits, hazard increments, Nelson--Aalen cumulative hazard, risk counts,
    or event counts. Stata function names such as \code{"s"}, \code{"lb(s)"},
    and \code{"na"} are accepted as aliases.}
  \item{name}{For \code{sts_generate()}, the name of the generated numeric
    column.}
  \item{fit}{An \code{stcox()} result for generating adjusted survival,
    failure, or hazard values.}
}
\details{Without \code{fit}, \code{sts_generate()} calculates the
Kaplan--Meier or Nelson--Aalen functions from the declared sample. With an
\code{stcox()} result, it generates adjusted survival, failure, or hazard
values from that model's baseline hazard. By default, numeric covariates are
set to zero and categorical covariates to their reference level (or level
\code{"0"} when present); supply \code{at} to choose one profile. A stratified
Cox fit uses a separate baseline for each stratum. Generated values are
\code{NA} outside the fit's estimation sample. Adjusted standard errors,
confidence limits, counts, and combinations with \code{by} are not supported.
For smoothed Cox hazard curves, see \code{stcurve(type = "hazard")}.}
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
