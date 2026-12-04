# Linear spline basis

Generate hinge terms for a continuous piecewise-linear predictor.

## How to get to it (user POV)

- `makespline(data, x, knots = c(...))` adds one `pmax(x - knot, 0)` column per knot.
- If `knots` is omitted, `nknots` empirical quantiles are used.
- The original data stay in the returned data frame; knots are recorded in an
  attribute. Other spline bases remain future work.

## Driving it with verify.R

The journey checks generated terms against the direct hinge formula.
