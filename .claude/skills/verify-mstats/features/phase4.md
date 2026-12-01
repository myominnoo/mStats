# Statistical tests

Tests, ANOVA, correlations and intervals.

## Sub-features

- `ttest`, `ranksum`, `oneway`, `anova`, `pwcorr`, `ci`

## How to get to it (user POV)

- `ttest`, `prtest`, `ranksum`, `signrank`, `oneway`, `anova_model`, `correlate`, `pwcorr`, `ci_*`.

## Driving it with verify.R

Preconditions: baseline.

- `ttest` must show both groups, combined and difference rows.

## Gotchas

- No clustered `prtest`; no weights.
- ANOVA with empty cells warns.
