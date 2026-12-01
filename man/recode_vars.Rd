\name{recode_vars}
\alias{recode_vars}
\title{Recode numeric variables}
\description{Modelled on Stata's \code{recode}.}
\usage{
recode_vars(data, ..., rules, generate = NULL, prefix = NULL)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Numeric variables.}
  \item{rules}{Text rules \code{"old = new 'label'"}. Old values may be
    numbers, ranges such as \code{1/5} or \code{min/17}, \code{.} or
    \code{missing}, \code{nonmissing}, or \code{else}. The first matching rule
    wins; unmatched values are unchanged.}
  \item{generate}{New variable names.}
  \item{prefix}{Prefix for new variable names.}
}
\details{Without \code{generate} or \code{prefix}, the returned copy has the
variables overwritten. Old value labels are dropped.}
\value{The modified data frame.}
\examples{
r <- recode_vars(airquality, Month, rules = c("5/6 = 1 'early'",
                 "else = 2 'late'"), generate = "period")
tab(r, period)
}
