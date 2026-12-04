# Prepare effect sizes for meta-analysis

Create a study-level effect-size data set from estimates and standard
errors, or calculate effects from two-group binary or continuous summary
data.

## Usage

``` r
meta_set(data, yi, sei, study = NULL, measure = "GEN", scale = NULL,
  effect_label = NULL, level = 95)

meta_esize(data, measure = c("RR", "OR", "RD", "MD", "SMD"),
  study = NULL, event1 = NULL, n1 = NULL, event0 = NULL, n0 = NULL,
  mean1 = NULL, sd1 = NULL, mean0 = NULL, sd0 = NULL,
  correction = 0.5, level = 95)

meta_summarize(x, model = NULL, method = NULL, level = NULL,
  prediction = FALSE)

meta_forestplot(x, model = NULL, method = NULL, level = NULL,
  prediction = FALSE,
  exponentiate = FALSE, show_overall = TRUE)

meta_funnelplot(x, contours = FALSE)

meta_regress(x, formula, model = NULL, method = NULL, level = NULL)

meta_bias(x, test = c("egger", "begg"),
  model = NULL, tau_method = NULL)

meta_trimfill(x, model = NULL,
  estimator = c("L0", "R0", "Q0"), side = NULL, maxiter = 100L)

meta_update(x, model = NULL, method = NULL, level = NULL,
  effect_label = NULL)

meta_query(x)

meta_subgroup(x, subgroup, model = NULL, method = NULL, level = NULL)
```

## Arguments

- data:

  A data frame with one row per study.

- yi, sei:

  Column names for the study effect and its standard error.

- study:

  Optional column identifying each study. If omitted, rows are named
  Study 1, Study 2, and so on.

- measure:

  Effect measure. `meta_set()` accepts a descriptive label;
  `meta_esize()` supports risk ratio (RR), odds ratio (OR), risk
  difference (RD), mean difference (MD), and standardized mean
  difference (SMD).

- scale:

  Effect scale, either `"identity"` or `"log"`. Ratios default to the
  log scale.

- effect_label:

  Optional display label for the effect measure.

- level:

  Confidence level as a percentage, between 0 and 100.

- event1, n1, event0, n0:

  Events and sample sizes for the two groups. Group 1 is the
  treatment/exposed group.

- mean1, sd1, mean0, sd0:

  Means and standard deviations for the two groups.

- correction:

  Continuity correction applied to all four cells in studies with a zero
  cell when calculating RR or OR. Set to zero to reject studies with
  zero cells.

- x:

  An effect data set returned by `meta_set()` or `meta_esize()`.

- model:

  Pooling model: random effects, common effect, or fixed effects. Common
  and fixed use inverse-variance weighting.

- method:

  Between-study variance estimator for the random-effects model:
  restricted maximum likelihood (REML) or DerSimonian-Laird (DL).

- prediction:

  Include a prediction interval when a random-effects model has at least
  three studies.

- exponentiate:

  Exponentiate estimates and intervals for log-scale measures in the
  forest plot.

- show_overall:

  Add the pooled estimate and confidence interval to the forest plot.

- contours:

  Add 90%, 95%, and 99% significance contours to the funnel plot.

- formula:

  A one-sided formula specifying study-level moderators, such as
  `~ age + region`.

- subgroup:

  Column defining the study subgroups.

- test:

  Small-study-effect test: Egger weighted regression or Begg rank
  correlation.

- tau_method:

  Estimator of between-study variance in the random-effects Egger
  meta-regression.

- estimator:

  Trim-and-fill estimator of the number of missing studies, passed to
  metafor.

- side:

  Optional funnel-plot side on which studies are imputed: `"left"` or
  `"right"`.

- maxiter:

  Maximum iterations for the trim-and-fill algorithm.

## Details

Missing study identifiers or incomplete effect estimates are excluded.
The returned object inherits from `mstats_report`; use
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
and
[`report_stats()`](https://myominnoo.github.io/mStats/reference/reporting.md)
to access its components. RR and OR estimates are stored on the log
scale. Risk differences and continuous effects use the identity scale.
Double-zero or double-all-event studies are omitted for RR and OR. The
SMD estimator is Hedges' g.

These functions do not account for clustering, multi-arm dependence, or
continuity-correction sensitivity. `meta_summarize()` uses
inverse-variance pooling and the normal approximation for pooled-effect
confidence intervals. The Q statistic and I-squared are based on
common-effect weights. Prediction intervals use a Student t critical
value with \\k-2\\ degrees of freedom and are unavailable for fewer than
three studies. Results remain on the declared effect scale; for RR and
OR this is the log scale. `meta_forestplot()` and `meta_funnelplot()`
return ggplot objects that can be extended with additional layers. Their
plotted data are available in the returned object's `data` component.
The optional ggplot2 package is required only when creating plots.
Funnel contours are centered on the null effect and describe two-sided
significance regions; they are not a test for publication bias.
`meta_regress()` fits inverse-variance weighted meta-regression. Random
effects use REML or a generalized DerSimonian-Laird moment estimator.
Inference uses normal critical values. Moderators must be complete and
finite for all included studies, and the model must have more studies
than coefficients. `meta_bias()` implements Egger's inverse-variance
weighted regression of study effects on their standard errors and Begg's
rank correlation test of standardized effects against sampling
variances. In the random-effects Egger test, between-study variance is
re-estimated in the meta-regression that includes standard error as a
moderator. These tests can be misleading when study effects are
heterogeneous and have low power when few studies are available. A
significant result does not establish publication bias.
`meta_trimfill()` requires the optional metafor package and delegates
the rank-based trim-and-fill algorithm to it. This is a sensitivity
analysis under one selection mechanism; imputed studies are hypothetical
and should not be interpreted as recovered observations. `meta_update()`
returns a copy of the effect data with updated default model, estimator,
confidence level, or display label. These settings are used when later
commands omit their corresponding arguments. It does not recalculate
effects or change their scale. `meta_query()` returns a printable data
frame of the current settings. `meta_subgroup()` pools each subgroup
separately and tests the between-subgroup difference using a
common-effect Q statistic. Subgroup analyses are observational
comparisons across studies and can be confounded by other study-level
differences.

## Value

An `mstats_meta_data` report with a `table` containing study, effect
size (`yi`) and standard error (`sei`) columns, and a `stats` summary
with included and excluded study counts. For `meta_summarize()`, an
`mstats_meta_summary` report with pooled estimates in `table`, model and
heterogeneity statistics in `stats`, and per-study estimates, intervals
and relative weights in `studies`. The plot functions return ggplot
objects. `meta_regress()` returns an `mstats_meta_regression` report
with coefficient estimates in `table` and residual heterogeneity
statistics in `stats`. `meta_bias()` returns an `mstats_meta_bias`
report with the test result in `table` and `stats`. `meta_trimfill()`
returns an `mstats_meta_trimfill` report with an adjusted estimate and
observed/imputed study rows. `meta_query()` returns a settings data
frame. `meta_subgroup()` returns an `mstats_meta_subgroup` report with
group-specific estimates in `table` and the between-group test in
`stats`.

## Examples

``` r
studies <- data.frame(study = c("A", "B", "C"),
  event_t = c(12, 8, 15), n_t = c(100, 90, 110),
  event_c = c(20, 14, 18), n_c = c(100, 95, 105))
effects <- meta_esize(studies, "RR", study, event_t, n_t, event_c, n_c)
report_table(effects)
#>   study         yi       sei
#> 1     A -0.5108256 0.3366502
#> 2     B -0.5055486 0.4180803
#> 3     C -0.2288416 0.3218812

published <- data.frame(study = c("A", "B"), yi = c(-0.2, 0.1),
  se = c(0.08, 0.12))
meta_set(published, yi, se, study, measure = "GEN")
#> Meta-analysis settings
#> Number of studies = 2
#> Effect size: GEN (identity scale)
#> Default model: random (REML)
#> ------------------------------
#> Study | Effect size  Std. err.
#> ------------------------------
#> A     |        -0.2       0.08
#> B     |         0.1       0.12
#> ------------------------------
```
