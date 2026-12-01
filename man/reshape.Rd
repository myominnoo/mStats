\name{reshape}
\alias{reshape_long}
\alias{reshape_wide}
\title{Reshape between wide and long}
\description{Modelled on Stata's \code{reshape}.}
\usage{
reshape_long(data, stubs, i, j = "j", string = FALSE)
reshape_wide(data, stubs, i, j)
}
\arguments{
  \item{data}{A data frame.}
  \item{stubs}{Variable name stems as text. \code{@} marks where the
    \code{j} value goes.}
  \item{i}{Identifier variables.}
  \item{j}{For \code{reshape_long}, the name of the new variable; for
    \code{reshape_wide}, the existing variable.}
  \item{string}{Allow non-numeric \code{j} values.}
}
\details{Reshaping back is not automatic: call the other function.}
\value{The reshaped data frame.}
\examples{
wide <- data.frame(id = 1:2, inc80 = c(5, 6), inc81 = c(7, 8))
long <- reshape_long(wide, "inc", i = id, j = "year")
long
reshape_wide(long, "inc", i = id, j = year)
}
