\name{makespline}
\alias{makespline}
\title{Generate Linear Spline Basis Columns}
\description{
Add hinge basis columns for a continuous piecewise-linear relationship.
}
\usage{
makespline(data, ..., knots = NULL, nknots = 3, basis = NULL)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Numeric columns selected with tidyselect syntax.}
  \item{knots}{Optional finite knot locations shared by the selected columns.}
  \item{nknots}{Number of internal knots. When \code{knots} is omitted,
  knots are placed at equally spaced empirical quantiles.}
  \item{basis}{Optional character prefix for the generated columns. For more
  than one input column, the input name is also added to the prefix.}
}
\value{
The input data frame with one hinge term \code{pmax(x - knot, 0)} per knot
and selected variable. The \code{spline_knots} attribute records the knots by
variable.
}
\details{
This implements Stata's unscaled linear spline basis. The original columns
remain unchanged, and new columns are named \code{<variable>_1_<knot>}. Missing
values propagate to generated columns. B-spline, quadratic/cubic piecewise,
and restricted cubic-spline bases are not yet implemented.
}
\examples{
d <- data.frame(age = c(20, 30, 40, 50, 60), outcome = 1:5)
makespline(d, age, knots = c(30, 50))
}
