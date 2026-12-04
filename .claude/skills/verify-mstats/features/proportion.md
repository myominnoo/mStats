# Category proportions

Estimate category proportions, their standard errors and confidence intervals,
with optional subgroup summaries.

## How to get to it (user POV)

- `proportion(data, ..., by = NULL)` selects one or more categorical columns.
- `missing = TRUE` includes missing responses as a category.
- `citype` selects logit (default), Agresti-Coull, exact, Jeffreys, normal/Wald,
  or Wilson confidence intervals.

## Scope

- Numeric categories must be nonnegative integers.
- Survey weights, cluster-robust standard errors, and direct standardization
  are not implemented.

## Driving it with verify.R

The journey checks category proportions and denominators against direct
indicator means, including grouped estimates and missing responses.
