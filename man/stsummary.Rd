\name{stsummary}
\alias{stdescribe}
\alias{stsum}
\alias{stir}
\alias{ltable}
\alias{stptime}
\title{Describe, summarize and compare survival-time data}
\description{Survival-time summaries modelled on Stata's \code{stdescribe},
\code{stsum}, \code{stir} and \code{stptime}.}
\usage{
stdescribe(data)
stsum(data, by = NULL)
stir(data, exposure, level = 95)
ltable(data, interval = 1)
stptime(data, by = NULL, at = NULL, trim = FALSE, per = 1, level = 95)
}
\arguments{
  \item{data}{Data declared with \code{\link{stset}}.}
  \item{by}{A grouping variable for separate summaries or person-time rates.}
  \item{exposure}{A binary variable; its higher level is the exposed group.}
  \item{at}{Upper endpoints of analysis-time intervals.}
  \item{trim}{Exclude time outside the intervals named by \code{at}.}
  \item{per}{Units of analysis time per reported rate.}
  \item{level}{Confidence level in percent.}
  \item{interval}{Width of the life-table intervals used by \code{ltable()}.}
}
\details{
\code{stdescribe()} reports how the declared records are arranged, including
gaps between records for an id. \code{stsum()} reports time at risk, incidence
rate, subjects and Kaplan--Meier survival quartiles. \code{stir()} compares
unadjusted incidence rates in two exposure groups. \code{stptime()} partitions
each record's person-time across the requested intervals; an event belongs to
the interval containing its exit time.
}
\value{A report with a \code{table}; \code{stir()} also has \code{stats}.}
\examples{
lung <- transform(survival::lung, dead = status - 1)
s <- stset(lung, time, failure = dead)
stdescribe(s)
stsum(s, by = sex)
stir(s, sex)
stptime(s, at = c(100, 300, 600), per = 1000)
}
