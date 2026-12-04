\name{makespline}
\alias{makespline}
\title{Generate Linear Spline Basis Columns}
\description{
Add hinge basis columns for a continuous piecewise-linear relationship.
}
\usage{
makespline(data, ..., knots = NULL, nknots = 3, basis = NULL,
           type = c("linear", "bspline", "piecewise", "rcs"), order = NULL,
           local = FALSE, harrell = FALSE, replace = FALSE, rescale = NULL,
           rescaled = NULL, uniform = FALSE, distinct = 10,
           bsepsilon = 0.01)
}
\arguments{
  \item{data}{A data frame.}
  \item{...}{Numeric columns selected with tidyselect syntax.}
  \item{knots}{Optional finite knot locations shared by the selected columns,
  or a named list giving a separate finite vector of knot locations for each
  selected column. Named lists may be supplied in any order.}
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
  \item{uniform}{Place generated knots evenly across the observed variable
    range instead of at empirical quantiles.}
  \item{distinct}{Minimum number of distinct observed values required for
    each selected variable; defaults to 10.}
  \item{bsepsilon}{For B-splines, fraction of the observed range to move each
    boundary inward; defaults to 0.01. Use zero to place boundaries at the
    observed minimum and maximum.}
  \item{replace}{Replace existing columns whose names match generated terms.}
  \item{rescale}{Whether to map the input range to \code{[0, 1]} before
  generating piecewise-polynomial terms. The default is \code{TRUE} for
  piecewise, B-spline, and restricted-cubic bases, and \code{FALSE} for the
  linear hinge basis. Local bases always rescale.}
  \item{rescaled}{Optional prefix or exact names for storing the rescaled
    input columns. Applies to rescaled piecewise and restricted-cubic bases.}
}
\value{
The input data frame with generated basis columns. The
\code{spline_knots} attribute records the knots by variable.
}
\details{
The default linear basis implements Stata's unscaled hinge terms. Piecewise
polynomial bases are rescaled to \code{[0, 1]} by default; set
\code{rescale = FALSE} to use original units. B-splines use
\code{splines::bs()}, restricted cubic splines use \code{splines::ns()}, and
piecewise polynomial columns use truncated-power terms. Numeric \code{knots}
are shared by the selected variables; a named list can provide different
knot locations for each variable. Missing values propagate to generated
columns.
Use \code{rescaled} to retain the transformed input variables, as Stata's
\code{rescale(stub | newvarlist)} option does. Other Stata options remain
unsupported.
}
\examples{
d <- data.frame(age = c(20, 30, 40, 50, 60), outcome = 1:5)
makespline(d, age, knots = c(30, 50), distinct = 2)
}
