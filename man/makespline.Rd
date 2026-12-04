\name{makespline}
\alias{makespline}
\title{Generate Linear Spline Basis Columns}
\description{
Add hinge basis columns for a continuous piecewise-linear relationship.
}
\usage{
makespline(data, ..., knots = NULL, nknots = 3, basis = NULL,
           type = c("linear", "bspline", "piecewise", "rcs"), order = NULL,
           local = FALSE, harrell = FALSE, replace = FALSE)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Numeric columns selected with tidyselect syntax.}
  \item{knots}{Optional finite knot locations shared by the selected columns.}
  \item{nknots}{Number of internal knots. When \code{knots} is omitted,
  knots are placed at equally spaced empirical quantiles.}
  \item{basis}{Optional prefix for generated columns, or an exact character
  vector of names for all generated terms in selected-variable order.}
  \item{type}{Spline basis: linear hinge, B-spline, piecewise polynomial, or
  restricted cubic spline.}
  \item{order}{Polynomial order 1--3 for B-spline and piecewise bases. Linear
  and restricted cubic bases use order 1 and 3, respectively.}
  \item{local}{For linear or first-order piecewise bases, use locally scaled
  interval terms centered at adjacent knots.}
  \item{harrell}{For restricted cubic splines, place 3--7 knots at Harrell's
  recommended empirical percentiles.}
  \item{replace}{Replace existing columns whose names match generated terms.}
}
\value{
The input data frame with generated basis columns. The
\code{spline_knots} attribute records the knots by variable.
}
\details{
The default implements Stata's unscaled linear hinge basis. B-splines use
\code{splines::bs()}, restricted cubic splines use \code{splines::ns()}, and
piecewise polynomial columns use truncated-power terms. Knots are shared by
the selected variables. Missing values propagate to generated columns.
Additional Stata rescaling options are not implemented.
}
\examples{
d <- data.frame(age = c(20, 30, 40, 50, 60), outcome = 1:5)
makespline(d, age, knots = c(30, 50))
}
