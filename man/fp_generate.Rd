\name{fp_generate}
\alias{fp_generate}
\title{Generate Fractional-Polynomial Terms}
\description{
Create specified fractional-polynomial transformations of a positive numeric
variable, including repeated powers.
}
\usage{
fp_generate(data, x, powers, scale = NULL, center = NULL, zero = FALSE,
  catzero = FALSE, prefix = NULL)
}
\arguments{
  \item{data}{A data frame.}
  \item{x}{One numeric variable selected with tidyselect syntax.}
  \item{powers}{Finite numeric powers. A zero power means the natural log.}
  \item{scale}{Optional \code{c(a, b)} transformation \code{(x + a) / b}.}
  \item{center}{Optional \code{TRUE} (center at the scaled mean) or one
  positive value at which the transformed terms are centered.}
  \item{zero}{Set transformed terms to zero for nonpositive scaled inputs.}
  \item{catzero}{Also generate an indicator for nonpositive scaled inputs.}
  \item{prefix}{Optional prefix for generated columns.}
}
\value{
The original data frame with one column per power, named \code{<x>_1},
\code{<x>_2}, and so on. Repeated powers multiply the preceding term by
\eqn{\log(x)}. Attributes record the powers and explicit scaling/centering.
}
\details{
This implements the variable-generation portion of Stata's \code{fp generate}.
Automatic scaling is not implemented. \code{fp_search()} searches the
standard univariate FP1/FP2 forms for unweighted Gaussian regression; the
multivariable closed-test selection in \code{mfp()} remains unsupported.
Without \code{zero = TRUE}, nonpositive scaled values are rejected.
}
\examples{
d <- data.frame(age = c(20, 30, 40, 50))
fp_generate(d, age, powers = c(-.5, 0, 0), scale = c(-19, 5))
}
