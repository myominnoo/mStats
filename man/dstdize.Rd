\name{dstdize}
\alias{dstdize}
\alias{istdize}
\title{Direct and indirect standardization}
\description{Modelled on Stata's \code{dstdize} and \code{istdize}.}
\usage{
dstdize(data, charvar, popvar, strata, by, using = NULL, base = NULL,
        level = 95)
istdize(data, cases, pop, strata, using, popvars = NULL, rate = NULL,
        crude = NULL, by = NULL, level = 95)
}
\arguments{
  \item{data}{The study data.}
  \item{charvar, popvar}{Events and population size in each row.}
  \item{strata}{Variables defining strata.}
  \item{by}{Variables identifying study populations.}
  \item{using}{A data frame describing the standard population.}
  \item{base}{The \code{by} value to use as the standard population.}
  \item{cases, pop}{Total events of the study population (one value per
    population) and the stratum sizes.}
  \item{popvars}{Names of the cases and population variables in
    \code{using}.}
  \item{rate, crude}{Instead of \code{popvars}: the stratum-rate variable in
    \code{using} and the crude rate (a number or variable name).}
  \item{level}{Confidence level in percent.}
}
\value{A report whose \code{table} has one row per study population.}
\examples{
d <- data.frame(pop = c(100, 300, 200, 200), cases = c(1, 30, 4, 18),
                age = c(1, 2, 1, 2), town = c("a", "a", "b", "b"))
dstdize(d, cases, pop, age, by = town)
}
