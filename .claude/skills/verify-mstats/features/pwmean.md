# Pairwise mean comparisons

Compare group means using pooled within-group variance and optional
multiple-comparison adjustments.

## How to get to it (user POV)

- `pwmean(data, outcome, group)` computes all pairwise mean differences.
- `mcompare` supports no adjustment, Bonferroni, Sidak, Tukey, and Scheffe.
- Grouped data are evaluated separately; the returned report has contrast and
  group-mean tables.

## Driving it with verify.R

The journey checks the contrasts against direct ANOVA calculations.
