# Brier score decomposition

Assess binary event forecasts with the Brier score, calibration and resolution
components, a Spiegelhalter test, and ROC discrimination.

## How to get to it (user POV)

- `brier(data, outcome, forecast, group = 10)` accepts 0/1 outcomes and
  probabilities between zero and one.
- The report table exposes individual measures for downstream tables. Grouped
  data are summarized separately; tied probabilities remain together.
- Missing outcome/forecast rows are excluded. Each group needs both outcomes.

## Driving it with verify.R

The journey checks the score against its direct squared-error formula and checks
the decomposition's overall outcome variance.
