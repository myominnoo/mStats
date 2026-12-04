# Unweighted totals

Estimate sums with analytic standard errors and confidence intervals, with
optional subgroup totals.

## How to get to it (user POV)

- `total(data, ..., by = NULL)` accepts one or more numeric columns.
- Missing observations are excluded separately for each variable.
- Confidence intervals use a t reference distribution.

## Scope

- Sampling weights, survey design, clustered standard errors, bootstrap, and
  jackknife estimation are not implemented.

## Driving it with verify.R

The journey checks the total and its standard error against base R formulas.
