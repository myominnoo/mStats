# Meta-analysis effect preparation

`meta_set()` accepts study-level effects and standard errors. `meta_esize()`
calculates RR, OR, RD, MD, or Hedges' g from study summary data.

## User journey

- Check a supplied generic effect and standard error are retained.
- Check an RR from a 2x2 study against the hand calculation.
- Check a mean difference and standard error against the two group summaries.

## Scope

Pooling, heterogeneity, plots, meta-regression, and small-study diagnostics are
planned, but not yet implemented. Real Stata output has not been compared.
