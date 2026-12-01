\name{stset}
\alias{stset}
\alias{stsplit}
\title{Declare and split survival-time data}
\description{Modelled on Stata's \code{stset} and \code{stsplit}.}
\usage{
stset(data, time, failure = NULL, failure_values = NULL, id = NULL,
      enter = NULL, origin = NULL, scale = 1, exit = NULL, time0 = NULL)
stsplit(data, newvar, at = NULL, every = NULL, after = NULL, trim = FALSE)
}
\arguments{
  \item{data}{A data frame; for \code{stsplit}, one declared with
    \code{stset} and an \code{id}.}
  \item{time}{Time at the end of each record.}
  \item{failure, failure_values}{Event variable, and the codes that mean
    failure (any nonzero value by default).}
  \item{id}{Subject identifier.}
  \item{enter, origin, exit, time0}{Entry time, time zero, last time, and
    start of each record; a variable, number or expression. Giving
    \code{exit} keeps records after a subject's first failure.}
  \item{scale}{Divides time, for example 365.25 for years.}
  \item{newvar}{Name of the variable recording each interval.}
  \item{at, every}{Split points.}
  \item{after}{Measure the split points from this time rather than from the
    origin.}
  \item{trim}{Exclude time before the first and after the last point.}
}
\details{
The result carries \code{_t0}, \code{_t}, \code{_d} and \code{_st}, which the
other survival commands use. Subsetting rows keeps these columns, but
\code{stsplit} needs the settings stored by \code{stset}.
}
\value{The data frame with survival columns.}
\examples{
d <- data.frame(id = 1:3, t = c(5, 8, 3), dead = c(1, 0, 1))
s <- stset(d, t, failure = dead, id = id)
stsplit(s, band, at = c(2, 4))
}
