# Generate Linear Spline Basis Columns

Add hinge basis columns for a continuous piecewise-linear relationship.

## Usage

``` r
makespline(data, ..., knots = NULL, nknots = 3, basis = NULL,
           type = c("linear", "bspline", "piecewise", "rcs"), order = NULL,
           local = FALSE, harrell = FALSE, replace = FALSE, rescale = NULL,
           rescaled = NULL, uniform = FALSE, distinct = 10,
           bsepsilon = 0.01)
```

## Arguments

- data:

  A data frame.

- ...:

  Numeric columns selected with tidyselect syntax.

- knots:

  Optional finite knot locations shared by the selected columns, or a
  named list giving a separate finite vector of knot locations for each
  selected column. Named lists may be supplied in any order.

- nknots:

  Number of internal knots. When `knots` is omitted, knots are placed at
  equally spaced empirical quantiles.

- basis:

  Optional prefix for generated columns, or an exact character vector of
  names for all generated terms in selected-variable order.

- type:

  Spline basis: linear hinge, B-spline, piecewise polynomial, or
  restricted cubic spline.

- order:

  Polynomial order 1–3 for B-spline and piecewise bases. Linear and
  restricted cubic bases use order 1 and 3, respectively.

- local:

  For linear or first-order piecewise bases, use locally scaled interval
  terms centered at adjacent knots.

- harrell:

  For restricted cubic splines, place 3–7 knots at Harrell's recommended
  empirical percentiles.

- uniform:

  Place generated knots evenly across the observed variable range
  instead of at empirical quantiles.

- distinct:

  Minimum number of distinct observed values required for each selected
  variable; defaults to 10.

- bsepsilon:

  For B-splines, fraction of the observed range to move each boundary
  inward; defaults to 0.01. Use zero to place boundaries at the observed
  minimum and maximum.

- replace:

  Replace existing columns whose names match generated terms.

- rescale:

  Whether to map the input range to `[0, 1]` before generating
  piecewise-polynomial terms. The default is `TRUE` for piecewise,
  B-spline, and restricted-cubic bases, and `FALSE` for the linear hinge
  basis. Local bases always rescale.

- rescaled:

  Optional prefix or exact names for storing the rescaled input columns.
  Applies to rescaled piecewise and restricted-cubic bases.

## Value

The input data frame with generated basis columns. The `spline_knots`
attribute records the knots by variable.

## Details

The default linear basis implements Stata's unscaled hinge terms.
Piecewise polynomial bases are rescaled to `[0, 1]` by default; set
`rescale = FALSE` to use original units. B-splines use
[`splines::bs()`](https://rdrr.io/r/splines/bs.html), restricted cubic
splines use [`splines::ns()`](https://rdrr.io/r/splines/ns.html), and
piecewise polynomial columns use truncated-power terms. Numeric `knots`
are shared by the selected variables; a named list can provide different
knot locations for each variable. Missing values propagate to generated
columns. Use `rescaled` to retain the transformed input variables, as
Stata's `rescale(stub | newvarlist)` option does. Other Stata options
remain unsupported.

## Examples

``` r
d <- data.frame(age = c(20, 30, 40, 50, 60), outcome = 1:5)
makespline(d, age, knots = c(30, 50), distinct = 2)
#>   age outcome age_1_1 age_1_2
#> 1  20       1       0       0
#> 2  30       2       0       0
#> 3  40       3      10       0
#> 4  50       4      20       0
#> 5  60       5      30      10
```
