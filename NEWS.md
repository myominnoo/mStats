# mStats (development version)

- `tnbreg()`: fixed the score when the truncation point is above zero. Robust
  and clustered standard errors were wrong in that case (by about 14% in a
  test). The fit now also converges to the optimum with Newton steps after
  BFGS, so estimates agree across platforms; this fixes the macOS check
  failure.
- `stintreg()`: interval-censored exponential, Weibull, lognormal and
  loglogistic regression, with robust or clustered errors and PH/AFT output.
- `stintcox()`: single-record semiparametric interval-censored Cox regression
  through optional `icenReg`, with bootstrap standard errors.
- `stcurve()`: survival, failure, cumulative-hazard, and smoothed hazard curves
  after Cox regression, with separate curves for strata and covariate profiles.
- `symmetry()`: Bowker's test of paired-table symmetry and Stuart-Maxwell's
  test of marginal homogeneity for matched categorical responses.
- `proportion()`: category proportions, standard errors, confidence intervals,
  and grouped estimates with Stata's logit interval as the default.
- `total()`: unweighted totals with analytic standard errors and grouped
  estimates; survey weights and design-based standard errors are not included.
- `ratio()`: ratios of unweighted sample totals with linearized standard errors
  and optional subgroup estimates.
- `regress()`: analytic weights normalized to the estimation sample size,
  with conventional, robust, and clustered variance estimates.
- `expandcl()`: expand whole clusters by a count and assign a unique identifier
  to every resulting cluster copy.
- `brier()`: score binary forecasts and report the Yates, Sanders, and Murphy
  decompositions, ROC area, and Spiegelhalter test.
- `makespline()`: add linear hinge, locally scaled linear, B-spline,
  piecewise-polynomial, and restricted-cubic basis terms at specified or
  empirical-quantile knots, including Harrell's restricted-cubic knot
  placement, range rescaling, saved rescaled inputs, explicit output names,
  optional replacement, uniform knot placement, Stata's default minimum of 10
  distinct input values (customizable with `distinct`), per-variable knot
  locations, and B-spline boundary adjustment through `bsepsilon`.
- `fp_generate()`: create specified fractional-polynomial power terms with
  optional explicit scaling, centering, and nonpositive-value handling.
- `fp_search()`: search standard univariate FP1/FP2 forms for Gaussian,
  logistic, probit, complementary log-log, Poisson, negative-binomial, and
  generalized linear models, with automatic Stata-style scaling and frequency
  weights; Gaussian searches also support analytic weights. `glm_reg` families
  can be selected with an explicit link.
- `mfp()`: select multivariable fractional-polynomial forms by closed tests
  for supported likelihood models, with iterative backfitting, automatic
  scaling/centering, generalized linear model families, and frequency weights;
  Gaussian regression also supports analytic weights.
- `pwmean()`: compare raw group means with pooled-variance standard errors and
  no-adjustment, Bonferroni, Sidak, Tukey, Scheffe, Student–Newman–Keuls,
  Duncan, or Dunnett inference. Dunnett uses the optional `mvtnorm` package;
  confidence limits can differ slightly from Stata because of multivariate-t
  integration.
- `pwcompare()`: compare factor-level margins after a fitted model, with
  multiple-comparison adjustments, compact-letter groups, and `at`/`over`
  simple effects. Use `a:b` to compare all cells in a factor interaction;
  factor covariates use a balanced reference grid by default.
- `stepwise()`: select terms with explicit entry and removal criteria for
  linear, logistic, Poisson, and negative-binomial models; retain the final
  fit, selected terms, and a reproducible selection history.
- `tpoisson()`: fit left-, right-, or interval-truncated Poisson models with
  scalar or row-specific limits, offsets/exposure, frequency weights, and
  robust or clustered standard errors.
- `tnbreg()`: fit mean- or constant-dispersion negative-binomial models with scalar or
  row-specific lower limits, offsets/exposure, frequency weights, and robust
  or clustered standard errors. Stata's `tnbreg` supports lower truncation;
  right truncation is not a supported Stata option.
- `meta_set()` accepts study-level effects and standard errors; `meta_esize()`
  calculates risk ratios, odds ratios, risk differences, mean differences and
  Hedges' g from study counts or summary statistics. `meta_summarize()` pools
  effects with inverse-variance common/fixed or REML/DerSimonian-Laird random
  effects and reports heterogeneity and optional prediction intervals.
  `meta_forestplot()` and `meta_funnelplot()` create customizable ggplot2 plots;
  ggplot2 remains optional. `meta_regress()` fits study-level moderator models
  using common/fixed or random effects. `meta_bias()` provides Egger and Begg
  small-study-effect tests with interpretation cautions. `meta_trimfill()` wraps
  the optional `metafor` implementation and reports observed and imputed studies
  as a sensitivity analysis. `meta_update()` changes model defaults and
  `meta_query()` displays the current study and analysis settings.
  `meta_subgroup()` pools effects within groups and tests between-group
  heterogeneity.
- `report_table()` and `report_stats()` expose the data components of an mStats
  report. Optional broom methods tidy model coefficients and model-level
  statistics for downstream reporting packages.
- The manuscript-tables vignette now shows `gt` and `gtsummary` tables,
  editable Word output with `flextable` and `officer`, and an ROC figure built
  from model predictions. These packages remain optional.

# mStats 4.3.0

- `stintreg()` fits interval-censored parametric survival models for
  exponential, Weibull, lognormal and loglogistic distributions, with robust
  or clustered standard errors and PH/AFT reporting.

- All 31 older vignettes now have a data box, a one-line method summary, a
  "How to read these results, and caveats" section with limits and fixes, and
  a link to a new "Before you trust this result" checklist in the getting-help
  vignette. Interpretations were checked against the printed output; this
  corrected one wrong reading in the adjusted group comparisons lesson.
- Every vignette opens with two small badges for its review status (AI check
  and human review), repeated in a Review column on the Learn page. `guides/update-learn-status.py`
  regenerates the column.

- Thirteen new lessons in "Epidemiology, the R way", based on the topics of
  Chongsuvivatwong's Epicalc book with original text and code and the epiDisplay
  datasets: outbreak investigation (three lessons), matched and unmatched
  case-control studies, counts and rates, categorical and ordinal outcomes,
  survival, linear models, generalized linear models, attitude scales and
  manuscript tables and sample size. Each has a data box, annotated output and caveats.
- `lrtest()`: likelihood-ratio test of nested models, with Stata's layout.
- `estat_brant()`: Brant's test of the proportional-odds assumption for
  `ologit()`; per-variable statistics match the brant package.
- `epi_curve()`: onsets counted by hour, day, week, month or year, with empty
  intervals listed, for epidemic curves.
- `power_twomeans()`, `power_twoproportions()` and `power_cox()`: power and
  sample size, solving for either.
- The website has a Learn page that groups every lesson by topic, a shorter
  Articles menu that links to its sections, and "Next" links at the end of
  each lesson. The home page links to Learn and to a first lesson.
- All vignettes now use small public epidemiology datasets from R packages
  (Epi, MASS, outbreaks, mice, irr, pROC, ISwR) instead of Stata Press and UCLA
  data files, so they build offline and without downloads. The lessons keep
  their Stata-tutorial structure. The packages are in `Suggests`, and each
  vignette skips its code when one is missing.
- Five new Acock, the R way vignettes: adjusted group comparisons,
  regression diagnostics and interactions, introductory logistic regression,
  paired and repeated measurements, and tables for categorical outcomes.
- `stcrreg()` robust standard errors now include the correction for the
  estimated censoring distribution and match Stata's printed example.
- `zip()` and `zinb()` take `inflate = ~ vars` for covariates in the
  inflation equation; results agree with `pscl::zeroinfl()`.
- `table_stat()`: statistics for each category of a row variable, with an
  optional column variable from `group_by()`. It covers frequencies,
  percentages and every `tabstat` statistic, and is the R twin of Stata's
  `table`. It is named apart from `base::table`.

# mStats 4.2.0

## Development

- `alpha()`, `icc()` and `esize()`: Cronbach's alpha with item diagnostics,
  intraclass correlation for continuous ratings, and Hedges' g or Cohen's d
  for two independent groups.
- New Acock, the R way vignette: questionnaire coding, reverse scoring,
  internal consistency and reproducible scale construction.
- `stdescribe()`, `stsum()`, `stir()` and `stptime()`: describe declared
  survival data, summarize follow-up and Kaplan--Meier quartiles, compare two
  unadjusted incidence rates, and tabulate person-time and incidence rates.
- New vignettes cover agreement and diagnostic accuracy, and competing-risks
  survival analysis.
- `probit()`, `cloglog()` and `oprobit()`: binary probit and complementary
  log-log regression, and ordered probit regression.
- `binreg()`: binomial regression with risk-ratio or risk-difference output.
- `nptrend()`: Cuzick-style nonparametric trend test across ordered groups.
- `sts_generate()`: record-aligned Kaplan--Meier survival or Nelson--Aalen
  cumulative-hazard estimates after `stset()`, with optional Cox-adjusted
  survival, failure, or hazard values from an `stcox()` fit, including
  stratified baselines.
- `ltable()`: interval-based actuarial life tables after `stset()`.
- `zip()` and `zinb()`: zero-inflated Poisson and negative-binomial count
  models with an intercept-only structural-zero equation.
- `tobit()` and `intreg()`: normal regression for one- or two-sided censored
  outcomes and directly observed outcome intervals.
- `stmh()`: Mantel--Haenszel summary incidence-rate ratios across strata after
  `stset()`.

Each addition is benchmarked against examples printed in Stata's [R] and [ST]
manuals.

## New commands

- `linktest()`, `estat_ovtest()` and `estat_hettest()`: link test, Ramsey's
  RESET test and the Breusch--Pagan/Cook--Weisberg test, with `rhs` and
  multiple-testing adjustments.
- `kap()`: Cohen's kappa for two raters, with Stata's `w` and `w2` weights
  or your own matrix.
- `roctab()` and `roccomp()`: nonparametric ROC area with DeLong standard
  errors, and the test comparing correlated areas.
- `stci()`: percentiles, restricted and extended means of survival time.
- `stcrreg()`: Fine and Gray's competing-risks regression.
- `marginsplot()`: plot margins and contrasts.

## Changes

- `margins()` gains `contrast = TRUE` (each level against the first, with a
  joint Wald test, as `margins r.x, contrast` does) and `over =`.

## Documentation

- The README is rewritten for version 4, and the website at
  <https://myominnoo.github.io/mStats/> groups help pages by Stata manual.
- `guides/command-inventory.md` lists every entry in Stata's [D], [R] and
  [ST] manuals and whether mStats, base R or the tidyverse covers it.

# mStats 4.1.0

Model checking and a descriptive Table 1. Values are checked against
the examples printed in Stata's manuals (see `benchmarks/RESULTS.md`).

## New commands

- `estat_gof()`: Pearson goodness of fit over covariate patterns, and the
  Hosmer--Lemeshow test with `group =`, after `logit()`, `logistic()` and
  `poisson_reg()`.
- `estat_classification()`, `lroc()` and `lsens()`: classification table,
  ROC curve and area, sensitivity and specificity by cutoff.
- `estat_ic()`: AIC and BIC for one or several models.
- `estat_vif()`: variance inflation factors after `regress()`.
- `estat_phtest()`: test of proportional hazards after `stcox()`, with
  Stata's approximate-variance chi-squared (which differs from
  `survival::cox.zph()`).
- `dtable()`: Table 1, with mean (SD) or n (%) and optional tests; columns
  come from `group_by()`.

All take the fitted model (or data) first, so they work at the end of a pipe.

## `predict()`

- After `logit()` and `logistic()`: `"pearson"`, `"deviance"`,
  `"rstandard"`, `"hat"`, `"dx2"`, `"ddeviance"`, `"dbeta"` and `"number"`,
  computed per covariate pattern as Stata does.
- After `poisson_reg()` and `glm_reg()`: `"pearson"` and `"deviance"`.
- After `stcox()`: `"csnell"`, `"mgale"` and `"schoenfeld"`.

## Documentation

- New vignette, "Checking a logistic model".

# mStats 4.0.0

mStats 4.0.0 is a rebuild. Each command now follows its Stata counterpart's
help page, and its numbers are checked against values printed in Stata's
manuals (see `benchmarks/RESULTS.md`). Code written for 3.x will need changes.

## Breaking changes

### Removed or renamed functions

| 3.x | 4.0.0 |
|---|---|
| `append()` | `append_data()` |
| `coder()`, `cut()` | `recode_vars()`, or `egen()` with `cut()` |
| `label()` | `label_data()`, `label_variable()`, `label_define()`, `label_values()` |
| `tag_duplicates()` | `duplicates(action = "tag")` |
| `N_()`, `n_()` | `dplyr::n()` and `dplyr::row_number()`, or `seq_len(nrow(data))` |

### Grouping uses `dplyr::group_by()`

Work that Stata repeats with `by varlist:` is done on grouped data:

```r
auto |>
  dplyr::group_by(foreign) |>
  summ(mpg)
```

- `egen()`, `collapse_data()` and `tabstat()` no longer have a `by` argument.
  Group the data first. For `tabstat()`, one grouping variable gives a single
  table with a section per group and a total, as Stata's `by()` option does.
- `by =` stays where it defines the comparison or the strata of a single
  estimate: `ttest()`, `prtest()`, `ranksum()`, `cc()`, `cs()`, `ir()`,
  `dstdize()` and `istdize()`.

### `tab()`

- Each variable gets its own one-way table, as with Stata's `tab1`:
  `tab(auto, rep78, foreign)`.
- For a two-way table, group by the column variable:
  `auto |> dplyr::group_by(foreign) |> tab(rep78)` is Stata's
  `tabulate rep78 foreign`. Earlier grouping variables split the output into
  separate tables, as `by a: tabulate b c` does.
- `row`, `col`, `cell`, `expected`, `chi2`, `lrchi2`, `V` and `exact` need
  grouped data.
- The result's `table` has a new `variable` column.

## New commands

- Data: `describe()`, `codebook()`, `inspect()`, `count_obs()`, `list_obs()`,
  `duplicates()`, `encode()`, `decode()`, `merge_data()`, `append_data()`,
  `reshape_long()`, `reshape_wide()`, `collapse_data()`, `egen()`,
  `recode_vars()`, and the `label_*()` family.
- Summaries and tests: `summ()`, `tab()`, `tabstat()`, `correlate()`,
  `pwcorr()`, `ttest()`, `ttesti()`, `prtest()`, `prtesti()`, `ranksum()`,
  `signrank()`, `oneway()`, `anova_model()`, and the `ci_*()` and `cii_*()`
  confidence intervals.
- Epidemiology: `cs()`, `csi()`, `cc()`, `cci()`, `ir()`, `iri()`, `mcc()`,
  `mcci()`, `tabodds()`, `mhodds()`, `dstdize()`, `istdize()`.
- Models: `regress()`, `logit()`, `logistic()`, `poisson_reg()`, `nbreg()`,
  `glm_reg()`, `ologit()`, `mlogit()`, `clogit_reg()`, with `margins()`,
  `lincom()` and `test_parm()` afterwards.
- Survival: `stset()`, `stsplit()`, `sts_list()`, `sts_graph()`,
  `sts_test()`, `strate()`, `stcox()`, `streg()`.

## Speed

- `logit()`, `poisson_reg()` and `mlogit()` compute the information matrix
  exactly instead of by numerical differences; `nbreg()` does so for its
  coefficients. `logit()` is about 2.5 times and `mlogit()` about 4.5 times faster than before,
  `nbreg()` twice as fast.
- `streg()` reuses the log times between iterations and skips the delayed-entry
  terms when nothing enters late, which makes it over 3 times faster.

## Documentation

- 22 vignettes follow UCLA OARC's Stata Learning Modules the R way, with
  tidyverse code: describing data, subsets, missing values, syntax, statistical
  tests, help, reading and saving files, text data, dates, labels, creating
  variables, keeping and dropping, collapsing, working across variables,
  combining data, reshaping both ways, and five on graphics with ggplot2.
