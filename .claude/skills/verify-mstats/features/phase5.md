# Regression

Estimation and post-estimation.

## Sub-features

- `regress`, `logistic`, `poisson`, `nbreg`, `ologit`, `mlogit`, `glm`
- `test`, `lincom`, `margins`

## How to get to it (user POV)

- `regress`, `logit`, `logistic`, `poisson_reg`, `nbreg`, `ologit`, `mlogit`, `clogit_reg`, `glm_reg`, `predict`, `test_parm`, `lincom`, `margins`.

## Driving it with verify.R

Preconditions: baseline.

- Each model prints a header and a coefficient table.

## Gotchas

- Only frequency weights.
- `margins` has no contrasts or `over()`.
