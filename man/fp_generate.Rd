\name{fp_generate}
\alias{fp_generate}
\title{Generate Fractional-Polynomial Terms}
\description{
Create specified fractional-polynomial transformations of a positive numeric
variable, including repeated powers.
}
\usage{
fp_generate(data, x, powers, scale = NULL, center = NULL, zero = FALSE,
  catzero = FALSE, prefix = NULL, center_weights = NULL)
}
\arguments{
  \item{data}{A data frame.}
  \item{x}{One numeric variable selected with tidyselect syntax.}
  \item{powers}{Finite numeric powers. A zero power means the natural log.}
  \item{scale}{Optional \code{c(a, b)} transformation \code{(x + a) / b}.}
\item{center}{Optional \code{TRUE} (center at the scaled mean) or one
  positive value at which the transformed terms are centered. When
  \code{center_weights} is supplied, the mean is weighted.}
  \item{zero}{Set transformed terms to zero for nonpositive scaled inputs.}
  \item{catzero}{Also generate an indicator for nonpositive scaled inputs.}
  \item{prefix}{Optional prefix for generated columns.}
  \item{center_weights}{Optional nonnegative row weights used to calculate
  the center when \code{center = TRUE}.}
}
\value{
The original data frame with one column per power, named \code{<x>_1},
\code{<x>_2}, and so on. Repeated powers multiply the preceding term by
\eqn{\log(x)}. Attributes record the powers and explicit scaling/centering.
}
\details{
This implements the variable-generation portion of Stata's \code{fp generate}.
Automatic scaling is not implemented. Use \code{center_weights} to reproduce
a weighted center; weights are not inferred from other columns in the data.
Without \code{zero = TRUE}, nonpositive scaled values are rejected.
}
\examples{
d <- data.frame(age = c(20, 30, 40, 50))
fp_generate(d, age, powers = c(-.5, 0, 0), scale = c(-19, 5))
}
