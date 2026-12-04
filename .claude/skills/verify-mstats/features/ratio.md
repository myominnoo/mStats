# Ratios of sample totals

Estimate one ratio of sample totals with a linearized standard error and
confidence interval.

## How to get to it (user POV)

- `ratio(data, numerator, denominator, by = NULL)` estimates one ratio.
- Rows missing either measure are excluded.
- Optional `by` columns produce subgroup-specific ratios.

## Scope

- Survey weights, standardization, multiple ratio expressions, and
  postestimation tests are not implemented.

## Driving it with verify.R

The Stata manual fuel example checks the ratio, standard error, and confidence
limits.
