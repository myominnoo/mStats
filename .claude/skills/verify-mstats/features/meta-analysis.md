# Meta-analysis effect preparation

`meta_set()` accepts study-level effects and standard errors. `meta_esize()`
calculates RR, OR, RD, MD, or Hedges' g from study summary data.
`meta_summarize()` pools with inverse-variance common/fixed or random-effects
models (REML or DerSimonian-Laird) and reports heterogeneity.
`meta_forestplot()` and `meta_funnelplot()` return customizable ggplot2 plots.
`meta_regress()` estimates study-level moderator associations.
`meta_bias()` offers Egger and Begg small-study-effect tests with cautions.
`meta_trimfill()` optionally delegates trim-and-fill to `metafor` and labels
imputed rows explicitly.

## User journey

- Check a supplied generic effect and standard error are retained.
- Check an RR from a 2x2 study against the hand calculation.
- Check a mean difference and standard error against the two group summaries.
- Check common-effect pooled estimates and random-effects heterogeneity.
- Check forest and funnel plots expose the expected study rows and layers.
- Check weighted moderator estimates against base R weighted least squares.
- Check Egger and Begg test outputs and sample-size validation.
- When `metafor` is installed, check the trim-and-fill wrapper and imputed rows.

## Scope

Plots, meta-regression, and small-study diagnostics are planned. Real Stata
output has not been compared.
