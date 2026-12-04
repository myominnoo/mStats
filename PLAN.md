# mStats plan: Stata-style commands in R

Status: proposed, 30 November 2026.

## Goal

mStats provides opinionated R functions that mimic commonly used Stata
commands for epidemiological and statistical analysis. Someone who knows
a Stata command should be able to type its R twin, use familiar options
and read familiar output.

## Basis and limits

The command groupings come from Stata’s online help, the \[D\], \[R\]
and \[ST\] reference manuals (see the inventory) and general knowledge
of Stata.

## Where `main` stands

Read old code without switching branches, for example
`git show main:R/codebook.R`.

| mStats (`main`) | Stata | Gap |
|----|----|----|
| [`codebook()`](https://myominnoo.github.io/mStats/reference/codebook.md) | `codebook` | Takes only `data`. Stata also has a variable list, `if`/`in`, [`tabulate()`](https://rdrr.io/r/base/tabulate.html), `mv`, `notes`, `problems` and `compact` |
| `tag_duplicates()` | `duplicates` | Covers a report and tags; `list` and `drop` are missing |
| [`encode()`](https://myominnoo.github.io/mStats/reference/encode.md), [`decode()`](https://myominnoo.github.io/mStats/reference/encode.md) | `encode`, `decode` | Stata maps text to labelled numbers and back; [`encode()`](https://myominnoo.github.io/mStats/reference/encode.md) uses `as.numeric`, which turns ordinary text into `NA` |
| [`cut()`](https://rdrr.io/r/base/cut.html), `n_()`, `N_()`, `label()`, [`append()`](https://rdrr.io/r/base/append.html) | `egen cut()`, `_n`, `_N`, `label`, `append` | Need an option-by-option review |

## Design rules (to confirm)

- **Names:** use Stata’s, except where they clash with base R or dplyr
  (`summarize`, `table`, `merge`). Suggested:
  [`summ()`](https://myominnoo.github.io/mStats/reference/summ.md) and
  [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md).
- **Arguments:** data first, bare variable names, Stata options as
  arguments, and `by` for stratifying.
- **Output:** return a result object that prints a Stata-like report and
  holds the numbers as data frames.
- **Tidyverse-compatible (decided):** work in pipes with tibbles, choose
  variables with `tidyselect`, and honour
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html),
  without depending on the whole tidyverse. No C++ until a measured
  need.
- **Correctness:** test against base R, established packages and
  published values, plus Stata reference output where available.
- **Originality:** write our own code and help text; copy no Stata code,
  manual text or datasets; state that mStats is not affiliated with
  StataCorp.

## Progress (1 December 2026)

Phases 1 to 6 are implemented, tested and benchmarked: see
[benchmarks/RESULTS.md](https://myominnoo.github.io/mStats/benchmarks/RESULTS.md).
Values were compared with those printed in Stata’s manuals; Stata itself
has not been run. Phase 0’s command inventory is in
[guides/command-inventory.md](https://myominnoo.github.io/mStats/guides/command-inventory.md),
built from the \[D\], \[R\] and \[ST\] manuals’ entries.

Names that differ from Stata, to avoid clashes with R or dplyr: `summ`,
`tab`, `count_obs`, `list_obs`, `recode_vars`, `label_data`,
`label_variable`, `label_define`, `label_values`, `merge_data`,
`append_data`, `collapse_data`, `reshape_long`, `reshape_wide`,
`anova_model`, `ci_means`, `ci_proportions`, `ci_variances`,
`poisson_reg`, `glm_reg`, `clogit_reg`, `test_parm`, `sts_list`,
`sts_test`, `sts_graph`.

Not covered yet:

- Weights outside the epidemiology and regression commands, and any
  weights other than frequency weights.
- `tab` with `gamma`, `taub`, `tab1`, `tab2`, `tabi`; some `egen`
  functions; `m:m` merges; several `codebook` and `describe` options.
- Clustered `prtest`; nested and repeated-measures ANOVA.
- `margins` elasticities; contrasts other than against the first level.
- Smoothed hazards, frailty, ancillary-parameter and generalized gamma
  models.

## Next release: 4.1.0, model checking and Table 1

Status: released 2 December 2026 (tag `v4.1.0`). Every command is
benchmarked against values printed in the manuals.

4.0.0 can fit models but not check them. 4.1.0 adds the checks every
applied analysis runs after `logistic` and `stcox`, plus the descriptive
“Table 1”. Each command follows its Stata help page and is benchmarked
against values printed in the manual, as in phases 1 to 6.

### Shared rules

- **Post-estimation** commands take the fitted object as the first
  argument, as
  [`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  and
  [`test_parm()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
  already do: `estat_gof(fit)`, not a global “last estimates”. They work
  in a pipe: `logistic(d, low ~ age) |> lroc()`.
- **Names:** Stata’s `estat` subcommands become `estat_<name>()`,
  because R has no subcommands. Standalone commands keep their name
  (`lroc`, `lsens`).
- **Results:** each returns an `mstats_report` that prints like Stata
  and holds its numbers in data frames, so they can be tested and
  reused.
- **Graphs:**
  [`lroc()`](https://myominnoo.github.io/mStats/reference/estat.md) and
  [`lsens()`](https://myominnoo.github.io/mStats/reference/estat.md)
  draw with base graphics, like
  [`sts_graph()`](https://myominnoo.github.io/mStats/reference/sts.md),
  so no new import. `nograph = TRUE` returns only the numbers.
- **Supported models:** stop with a clear message for a model a command
  does not apply to, naming the ones it does.

### Commands

| mStats | Stata | Models | Output |
|----|----|----|----|
| `estat_gof(fit, group = NULL, table = FALSE)` | `estat gof` | `logit`, `logistic`, `poisson_reg` | Pearson chi2 by covariate pattern; with `group`, Hosmer–Lemeshow chi2 over quantile groups; `table` lists observed and expected per group |
| `estat_classification(fit, cutoff = 0.5)` | `estat classification` | `logit`, `logistic` | 2 x 2 table of classified against true, sensitivity, specificity, predictive values, correctly classified |
| `lroc(fit, nograph = FALSE)` | `lroc` | `logit`, `logistic` | Area under the ROC curve; the curve’s points in `table` |
| `lsens(fit, nograph = FALSE)` | `lsens` | `logit`, `logistic` | Sensitivity and specificity at each cutoff |
| `estat_ic(fit, ...)` | `estat ic` | every likelihood model, several at once | N, ll(null), ll(model), df, AIC, BIC |
| `estat_vif(fit)` | `estat vif` | `regress` | VIF and 1/VIF per term, mean VIF |
| `estat_phtest(fit, detail = FALSE)` | `estat phtest` | `stcox` | Global test on scaled Schoenfeld residuals; `detail` adds one row per covariate |
| `dtable(data, ..., test = FALSE, nformat = NULL)` | `dtable` (Stata 18) | data | Table 1: mean (SD) for continuous, n (%) for categorical; columns from `group_by()`, plus Total; `test` adds the p-value column (t/ANOVA, chi-squared) |

[`predict()`](https://rdrr.io/r/stats/predict.html) already covers
fitted values, linear predictors, standard errors, residuals and
leverage. 4.1.0 adds the types the new commands need and users ask for:

| `type` | Stata `predict` option | Models |
|----|----|----|
| `"pearson"`, `"deviance"` | `residuals` (Pearson) and `deviance` | `logit`, `logistic`, `poisson_reg`, `glm_reg` |
| `"dbeta"`, `"dx2"` | Pregibon’s influence, change in chi2 | `logit`, `logistic` |
| `"rstandard"`, `"rstudent"`, `"cooksd"` | standardized and studentized residuals, Cook’s D | `regress` |
| `"csnell"`, `"mgale"`, `"schoenfeld"` | Cox–Snell, martingale, Schoenfeld | `stcox` |

### Grouping

[`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md)
follows the rule in NEWS: the last grouping variable gives the columns,
as `dtable ..., by(group)` does. Earlier grouping variables are not
supported in 4.1.0 and stop with a message.

### Correctness

| Command | Check against | Data (in `benchmarks/sources.csv` unless marked) |
|----|----|----|
| `estat_gof`, `estat_classification`, `lroc`, `lsens` | Examples in \[R\] logistic postestimation | `lbw.dta` |
| `estat_ic` | Values in \[R\] estat ic | `auto.dta`, `lbw.dta` |
| `estat_vif` | Example in \[R\] regress postestimation | `auto.dta` |
| `estat_phtest` | Example in \[ST\] stcox PH-assumption tests | `cancer.dta` |
| `dtable` | Examples in \[R\] dtable | `nhanes2l.dta` (new: add with `make-sources.R`) |
| new `predict` types | base R (`residuals.glm`, `rstandard`, `cooks.distance`) and survival (`residuals.coxph`) | as above |

Which examples and printed values to use is still to confirm against the
current manuals; record each in a `benchmarks/cases/phase7.R` block
before writing the command, as earlier phases did. Known differences go
in `benchmarks/known-differences.csv` with the reason.

Base R and survival give independent checks: Hosmer–Lemeshow is computed
by hand in the test, ROC area equals the Mann–Whitney statistic, VIF
equals 1 / (1 - R²) of each predictor on the others, and the PH test
should match `survival::cox.zph(terms = FALSE)` with
`transform = "identity"` for Stata’s default time scale (to confirm).

### Order of work

1.  [`predict()`](https://rdrr.io/r/stats/predict.html) types, since the
    other commands build on residuals and probabilities.
2.  `estat_classification`, `lroc`, `lsens`: one shared table of
    cutoffs.
3.  `estat_gof`, `estat_ic`, `estat_vif`.
4.  `estat_phtest`.
5.  `dtable`: the largest piece, built on
    [`summ()`](https://myominnoo.github.io/mStats/reference/summ.md),
    [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) and
    [`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md).
6.  A vignette, “Checking a logistic model”, following the low birth
    weight example from start to finish, and NEWS.

### Done when

- Each command has a help page with examples, tests in `tests/`, a
  journey in the verify skill’s `drive.R`, and benchmark blocks with 0
  unexplained differences.
- `R CMD check --as-cran` is clean and CI passes on all five platforms.
- NEWS lists the additions under 4.1.0.

### Out of scope for 4.1.0

`margins` contrasts and `over()`, `estat` commands for multilevel or
survey models, `linktest`, `estat ovtest`, `estat hettest`, `kdensity`
and the graphs of residuals (users can draw these with ggplot2 from
[`predict()`](https://rdrr.io/r/stats/predict.html)).

## Next release: 4.2.0

Status: released 2 December 2026 (tag `v4.2.0`), from the “next” list in
the command inventory. Added `linktest`, `estat_ovtest`,
`estat_hettest`, `kap`, `roctab`, `roccomp`, `stci`, `stcrreg`,
`marginsplot`, and contrasts and `over` in `margins`. All are
benchmarked against the manuals (`benchmarks/cases/phase8.R`). `stcrreg`
standard errors agree with Stata to 3-4 significant digits (see
`benchmarks/known-differences.csv`).

The original candidate set was reduced during 4.3.0 development. Use the
[command
inventory](https://myominnoo.github.io/mStats/guides/command-inventory.md)
as the current status source; `stcurve`, `stmc`, `stvary`, and
`sts generate` have since been implemented as described in the
remaining-command queue below.
[`symmetry()`](https://myominnoo.github.io/mStats/reference/symmetry.md)
now covers Bowker’s table-symmetry and Stuart-Maxwell
marginal-homogeneity tests; Stata’s exact, alternative
marginal-homogeneity and trend options remain unsupported.
[`proportion()`](https://myominnoo.github.io/mStats/reference/proportion.md)
now reports category estimates, standard errors, and supported
confidence intervals, including grouped results. Survey weights and
standardization remain unsupported.
[`total()`](https://myominnoo.github.io/mStats/reference/total.md) now
returns unweighted totals with analytic uncertainty; survey design and
weights remain unsupported.
[`ratio()`](https://myominnoo.github.io/mStats/reference/ratio.md) now
estimates a single ratio of unweighted totals using delta-method
uncertainty.
[`expandcl()`](https://myominnoo.github.io/mStats/reference/expandcl.md)
now duplicates whole clusters by requested counts and assigns each copy
a distinct identifier.
[`brier()`](https://myominnoo.github.io/mStats/reference/brier.md)
scores binary forecasts and reports calibration and resolution
components, ROC discrimination, and Spiegelhalter’s test.
[`makespline()`](https://myominnoo.github.io/mStats/reference/makespline.md)
generates linear hinge and local bases, B-splines, quadratic/cubic
piecewise bases, restricted cubic bases, and Harrell knot placement.
Prefixes, exact generated names, and replacement of generated columns
are implemented, as are Stata-style range rescaling and the
`rescale(stub | newvarlist)` equivalent for retaining rescaled input
columns. Uniform knot placement, the `distinct(#)` threshold, and
B-spline boundary adjustment through `bsepsilon()` are also implemented.
[`fp_generate()`](https://myominnoo.github.io/mStats/reference/fp_generate.md),
[`fp_search()`](https://myominnoo.github.io/mStats/reference/fp_search.md),
and [`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md)
handle zero/catzero values.
[`fp_generate()`](https://myominnoo.github.io/mStats/reference/fp_generate.md)
also handles specified power-term generation and explicit
scaling/centering.
[`fp_search()`](https://myominnoo.github.io/mStats/reference/fp_search.md)
searches standard univariate FP1/FP2 forms for Gaussian, logistic,
probit, complementary log-log, Poisson, negative-binomial, and
non-Gaussian
[`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
families. [`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md)
applies iterative closed-test selection to multiple numeric predictors
for those model families. Both accept frequency weights; Gaussian
regression also supports analytic weights, normalized as in Stata, with
weighted centering in
[`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md). Sampling
weights and analytic weights for other model classes remain open;
`fp_search(scale = "auto")` and the default
[`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md) apply
Stata-style scaling, and zero/catzero is implemented. Several models in
the original candidate list are now implemented.

### Remaining command queue

The next command work follows this order, splitting each method into its
own tested and benchmarked task:

1.  Extend analytic/sampling weights to the remaining FP-supported Stata
    model classes where manual examples allow independent checks.
    [`probit()`](https://myominnoo.github.io/mStats/reference/regress.md),
    [`cloglog()`](https://myominnoo.github.io/mStats/reference/regress.md),
    and non-Gaussian
    [`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
    families are now supported by
    [`fp_search()`](https://myominnoo.github.io/mStats/reference/fp_search.md)
    and [`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md)
    and checked against base R GLMs. Zero/catzero is implemented for
    [`fp_generate()`](https://myominnoo.github.io/mStats/reference/fp_generate.md),
    [`fp_search()`](https://myominnoo.github.io/mStats/reference/fp_search.md),
    and [`mfp()`](https://myominnoo.github.io/mStats/reference/mfp.md);
    analytic weights for
    [`regress()`](https://myominnoo.github.io/mStats/reference/regress.md)
    and these two FP workflows are implemented. Sampling weights and
    analytic weights for the other model classes remain open.
2.  `stepwise` with explicit selection criteria and reproducible
    retained terms. **Implemented:** forward, backward, and
    bidirectional selection for linear, logistic, Poisson, and
    negative-binomial models; tests, documentation, journey, and
    independent benchmark are included.
3.  `tnbreg` and `tpoisson`, after checking zero-truncation likelihoods
    and standard errors against Stata and an independent implementation.
    **Implemented:** both support scalar and row-specific lower
    truncation, offsets/exposure, frequency weights, and
    robust/clustered variance; `tnbreg` supports Stata’s mean- and
    constant-dispersion models. `tpoisson` also supports scalar or
    row-specific upper limits, including interval truncation. Stata’s
    `tnbreg` has no right-truncation option.
4.  Survival workflow additions: `sts generate`, `stcurve`, and
    `stvary`. **Implemented with documented limits:**
    [`sts_generate()`](https://myominnoo.github.io/mStats/reference/sts.md)
    supports the unadjusted survival-related functions, uncertainty
    bounds, risk/event counts, and `by` groups, plus Cox-adjusted
    survival, failure, and hazard values from a supplied
    [`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md)
    fit, including stratified baselines. Adjusted uncertainty bounds and
    `by` groups remain unsupported;
    [`stvary()`](https://myominnoo.github.io/mStats/reference/stsummary.md)
    reports within-subject constancy and missingness;
    [`stcurve()`](https://myominnoo.github.io/mStats/reference/stcurve.md)
    draws survival, failure, cumulative-hazard, and smoothed hazard
    curves after
    [`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md)
    and
    [`streg()`](https://myominnoo.github.io/mStats/reference/stcox.md),
    including separate baselines for stratified Cox models.
5.  Interval-censored survival models: `stintreg` and `stintcox`.
    **Partly implemented:**
    [`stintreg()`](https://myominnoo.github.io/mStats/reference/stintreg.md)
    fits exponential, Weibull, lognormal, and loglogistic models,
    supports PH/AFT reporting for exponential and Weibull, and matches
    Stata’s `cosmesis` example. Remaining `stintreg` options include
    Gompertz/generalized gamma, strata, offsets, ancillary covariates,
    and survey weights.
    [`stintcox()`](https://myominnoo.github.io/mStats/reference/stintcox.md)
    now wraps
    [`icenReg::ic_sp()`](https://rdrr.io/pkg/icenReg/man/ic_sp.html) for
    single-record semiparametric Cox models with bootstrap covariance;
    its estimates are close to, but not identical to, Stata’s HIV
    example. The method, likelihood, and standard errors differ from
    Stata. Multiple-record data, time-varying covariates, strata, and
    Stata’s OPG/OIM errors remain open.
6.  Specialized methods.
    [`stmc()`](https://myominnoo.github.io/mStats/reference/stmc.md) now
    supports Mantel-Cox binary rate ratios, numeric trends, categorical
    control strata, and `by` groups, checked against direct score
    calculations. `exlogistic` remains gated on independent exact
    conditional-likelihood checks.

[`pwcompare()`](https://myominnoo.github.io/mStats/reference/pwcompare.md)
now supports factor main effects, joint cells with `a:b`, simple effects
via `at`/`over`, balanced reference grids, all core comparison methods,
robust covariance where Stata permits it, exponentiated contrasts, and
Bonferroni/Sidak `adjustall` corrections across requested terms. The
remaining \[R\] pwcompare gaps are multiequation/survey fits and posting
the margins as estimation results.

The Stata 19 `[R] makespline` option review is complete. mStats covers
basis families, order, local and Harrell placement, knot counts and
shared explicit knots, uniform placement, the distinct-value threshold,
replacement, optional rescaled columns, basis naming, and B-spline
boundary epsilon. Remaining gaps are Stata weights (frequency, analytic,
and importance), and float storage. Named `knots` lists now provide
separate explicit knot vectors per variable, with output checked against
[`splines::bs()`](https://rdrr.io/r/splines/bs.html); Stata’s
`knotslist()`/`knotsmat()` syntax still needs separate compatibility
review.

For this work queue, each independently verifiable feature is a separate
task with its tests, help page, benchmark or explicit documented
limitation, NEWS entry, and clean full verification before commit. Do
not push intermediate commits; push the accumulated branch only after
all actionable implementation and documentation tasks are complete.
Items explicitly awaiting maintainer review are human gates and should
be listed as such rather than treated as implementation work.

## Future vignette series: Acock, the R way

Alan C. Acock’s *A Gentle Introduction to Stata* (fourth edition) is a
planned second source collection, distinct from the UCLA OARC
command-learning series. Teach its analysis workflows in idiomatic R; do
not translate chapters, copy its prose or code, or redistribute its
Stata Press datasets.

Build the series in this order:

1.  **From questionnaire to analysis-ready data**: coding plans,
    labelled factors, reverse scoring, explicit missing-data rules and
    scale construction.
2.  **ANOVA, ANCOVA and adjusted comparisons**:
    [`oneway()`](https://myominnoo.github.io/mStats/reference/oneway.md),
    [`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md),
    regression,
    [`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
    and
    [`marginsplot()`](https://myominnoo.github.io/mStats/reference/postestimation.md).
3.  **Multiple regression: diagnostics, interactions and nonlinear
    effects**: fit a model, check it, then communicate adjusted effects.
4.  **Logistic regression: odds ratios to predicted probabilities**: a
    beginner-oriented companion to the existing model-checking vignette.
5.  **Paired data and repeated measurements**: choose wide or long data,
    reshape when needed and use paired inference; add a full
    repeated-measures example only after that support exists.
6.  **Tables for categorical outcomes**: percentages, chi-squared tests,
    odds/risk measures and plain-language reporting.

[`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md),
[`icc()`](https://myominnoo.github.io/mStats/reference/measurement.md)
and
[`esize()`](https://myominnoo.github.io/mStats/reference/measurement.md)
now support the opening lesson. Assess repeated-measures ANOVA before
lessons that need it. Multiple imputation and SEM are useful but are
separate, substantial projects rather than prerequisites for the initial
series.

## Meta-analysis vignette series

Use Chen and Peace’s *Applied Meta-Analysis with R and Stata* as a topic
map, not as code to copy: write current, original R examples and verify
package APIs and methods before teaching them. Before these lessons,
review Stata 19’s dedicated \[META\] reference manual and define the
mStats command scope; that review and scope definition are now recorded
in the command inventory.

The first four workflows are implemented in `mStats`; their vignettes
are written and rendered, with owner review pending. Specialist methods
below remain deferred.

Build the series in this order, after the matching analysis
functionality is available and tested:

1.  **Pairwise meta-analysis of binary outcomes**: risk ratios, odds
    ratios and risk differences; fixed-effect and random-effects models;
    forest plots.
2.  **Meta-analysis of continuous outcomes**: mean differences and
    standardized mean differences, with interpretation of pooled
    effects.
3.  **Heterogeneity and meta-regression**: Q, I-squared and tau-squared,
    then study-level moderators and their limits.
4.  **Publication bias and sensitivity analysis**: funnel plots,
    asymmetry tests and sensitivity checks, with careful interpretation.
5.  **Specialist methods**: separate later lessons for
    diagnostic-accuracy meta-analysis, rare events, network
    meta-analysis and individual-participant data, each only after its
    method and supported command interface are set.

Keep protocol and extraction advice brief and link to the
data-preparation lessons. The first four workflows are now represented
by runnable vignettes: binary outcomes, continuous outcomes,
heterogeneity/meta-regression, and publication-bias sensitivity.
Specialist lessons on diagnostic-accuracy, rare-event, network, and
individual-participant-data methods remain deferred. An interoperability
lesson using specialist R packages can supplement the series, but must
clearly distinguish those packages’ results from mStats commands.

### Implemented command interface and remaining methods

Use explicit, pipe-friendly objects instead of Stata’s hidden
current-analysis state. The implemented interface includes
[`meta_set()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
and
[`meta_esize()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
for study effects;
[`meta_update()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
and
[`meta_query()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
for settings; and
[`meta_summarize()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md),
[`meta_subgroup()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md),
and
[`meta_regress()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
for pooling and moderator workflows.
[`meta_forestplot()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
and
[`meta_funnelplot()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
return customizable ggplot objects.
[`meta_bias()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
offers Egger and Begg tests, and
[`meta_trimfill()`](https://myominnoo.github.io/mStats/reference/meta-analysis.md)
wraps the optional `metafor` sensitivity method. Reports retain
study-level data, pooled effects, uncertainty, and heterogeneity.

Before release, benchmark against printed Stata results where available
and an established R package. The current implementation supports
inverse-variance common/fixed models and random-effects REML or
DerSimonian-Laird pooling; it does not claim full Stata \[META\] parity.
Add specialist methods only as separate, validated work.

## Reporting interoperability

Keep mStats focused on analysis results.
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
and
[`report_stats()`](https://myominnoo.github.io/mStats/reference/reporting.md)
provide stable accessors;
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns
report tables, and optional broom methods let model terms and statistics
feed `gtsummary` and other table packages. `augment.mstats_fit()`
remains deferred until observation-level outputs are defined. Broom and
rendering packages stay optional.

The runnable `epi-manuscript-tables.Rmd` workflow starts with
[`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md) and
model results, reshapes report data with tidyverse tools, and
demonstrates `gtsummary`/`gt` and `flextable`/`officer`. It labels and
references two tables and a reusable ROC figure with a caption. Do not
add mStats-specific wrappers for `gt`, `flextable` or `officer`;
plotting commands should expose reusable plot data where possible.
Rendering packages belong in `Suggests` only when vignettes need them.

## Vignette revision: datasets, methods, annotated output, caveats

Every vignette gets one standard structure, applied in batches (agreed 3
December 2026). Cap the added text at about 25% per vignette.

1.  **Data box** (3 to 5 lines): source package and dataset, rows, the
    variables the lesson uses, the study design, and why it suits the
    lesson.
2.  **Method** in a sentence or two: what the command does, when to use
    it, and its Stata twin.
3.  **Annotated output**: after key outputs, a short “How to read this”
    with two to four bullets naming the columns to look at.
4.  **Interpretation** in plain words: effect size with its uncertainty,
    no causal wording for observational data.
5.  **Caveats and fixes**: 2 to 4 items, each “limit, then what to do”,
    specific to the dataset and method (small samples, missing data,
    multiple tests, non-independent rows, and so on). If mStats lacks
    the fix, name the R package.
6.  Keep the quick reference table and the “Next” link.

Quote numbers in the text from the objects with inline `r` code so the
prose cannot drift from the output. Use original wording; copy nothing
from Stata manuals or the UCLA modules. Add a short “Before you trust
this result” checklist to `getting-help` or `syntax`, and link to it
from the others.

| Batch | Vignettes |
|----|----|
| 1 | descriptive-statistics, getting-help, syntax, subsetting, missing-values |
| 2 | reading-and-saving, importing-text-data, dates, labelling, creating-variables, keeping-and-dropping |
| 3 | across-variables, collapsing, combining-data, both reshaping vignettes |
| 4 | statistical-tests, categorical-outcome-tables, adjusted-group-comparisons, paired-and-repeated-measurements |
| 5 | regression-diagnostics-and-interactions, introductory-logistic-regression, checking-a-logistic-model, agreement-and-roc, competing-risks |
| 6 | the five graphics vignettes and questionnaire-to-analysis-ready-data |

**Status (3 December 2026):** all six batches done and verified
(`verify.R full` all passed, `check_pkgdown()` clean); every vignette is
🤖✔ and awaits 👤 review. Numbers in the new sections are typed from the
rendered output, not inline `r` (only descriptive-statistics uses inline
code); convert if drift becomes a problem.

Per batch: edit, render, check each interpretation against the printed
numbers, run `verify.R full` and `check_pkgdown()`, then commit and push
once. Start with a sample (data box and caveats for batch 1) for tone
review.

## Epidemiology, the R way: detailed plan (Epicalc-based series)

Proposed 3 December 2026. **L1 to L12 and the sample-size lesson (gap 1)
were written on 3 December 2026** as `vignettes/epi-*.Rmd`. Still to do:
the owner’s review of every interpretation. The topic map, dataset
source and gaps are in
[guides/epicalc-vignettes.md](https://myominnoo.github.io/mStats/guides/epicalc-vignettes.md);
this section is the work plan. Source: Chongsuvivatwong’s Epicalc book,
used for lesson topics and teaching order only. Original wording and
code.

### Rules for every lesson

- Data come from **epiDisplay** (the Epicalc successor on CRAN, GPL \>=
  2). Add it to `Suggests`; guard chunks with
  [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html). Read each
  dataset’s help page and cite it. Describe the study in our own words.
- Use the standard structure from “Vignette revision” above: data box,
  method, annotated output, interpretation, caveats and fixes, quick
  reference, “Next” link. Quote numbers from objects with inline `r`
  code.
- Teach a question, not a command list: state the question, show the
  analysis that answers it, then say what the result does not show.
- Compare with a base R or established package result where mStats
  claims to match one (`epitools` is gone from CRAN, so use `survival`,
  `MASS`, `Epi` or hand calculation). Put one such check in the lesson
  text or the tests.
- Register each lesson in `_pkgdown.yml` (new section “Epidemiology, the
  R way”), `vignettes/articles/learn.Rmd`, the “Next” path, `NEWS.md`
  and `STATUS.md`.

### Lessons

Variables below were checked on 3 December 2026 against the installed
epiDisplay 3.7.0.0.

**L1. Outbreak: describing time and person.** `Outbreak` (1094 x 13:
`sex`, `age`, `exptime`, `onset`, symptoms, exposures `beefcurry`,
`saltegg`, `eclair`, `water`). Steps: define a case from symptoms;
recode missing codes; epidemic curve from `onset` with ggplot2; attack
rate by sex and age group with
[`tab()`](https://myominnoo.github.io/mStats/reference/tab.md)/[`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md);
incubation period from `exptime` to `onset`. Caveats: case definition
changes the counts (sensitivity vs specificity of the definition);
unknown onset times; recall of exposure. Fix: report counts under two
definitions.

**L2. Outbreak: comparing risk.** Same data.
[`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md) for
risk ratio, risk difference, attributable fraction among the exposed and
population;
[`nptrend()`](https://myominnoo.github.io/mStats/reference/ranksum.md)
for dose-response across exposure categories. Caveats: many exposures
tested at once (multiplicity), correlated food items, food eaten
together. Fix: stratify or adjust in L3; state the number of exposures
tried.

**L3. Odds ratios, confounding and effect modification.** `Oswego` (75 x
20: `ill`, `age`, `sex`, `timesupper`, food items such as `vanilla`,
`chocolate`, `bakedham`, `cakes`).
[`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md) and
[`tabodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md)
crude odds ratios; stratified Mantel-Haenszel with
[`mhodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md);
homogeneity test; show a confounded and an unconfounded exposure.
Caveats: sparse cells, small sample (75), exact methods; MH assumes a
common odds ratio. Fix: exact estimates where mStats has them, otherwise
say so and name base R’s
[`fisher.test()`](https://rdrr.io/r/stats/fisher.test.html).

**L4. Matched case-control studies.** `VC1to1` (52 x 5) and `VC1to6`
(119 x 5): `matset`, `case`, `smoking`, `rubber`, `alcohol`.
[`mcc()`](https://myominnoo.github.io/mStats/reference/epitab.md) for
1:1 pairs,
[`clogit_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
for 1:n, and why an unmatched logistic model is biased. Compare
[`clogit_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
with
[`survival::clogit()`](https://rdrr.io/pkg/survival/man/clogit.html).
Caveats: matching variables cannot be estimated; discordant pairs only;
overmatching. Fix: condition on the matched set, and adjust for the
other confounders inside the model.

**L5. Case-control study with a risk factor.** `Ectopic` (723 x 4:
`outc`, `hia`, `gravi`).
[`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md),
[`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md),
[`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md)
for a combined effect, interaction between history of abortion and
gravidity. Caveats: recall and selection bias in case-control designs;
odds ratio is not a risk ratio when the outcome is common. Fix:
[`binreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
for risk ratios where the design allows.

**L6. Counts and rates.** `Montana` (114 x 6: `respdeath`, `personyrs`,
`agegr`, `period`, `starting`, `arsenic`). Poisson with an exposure
offset, overdispersion check with
[`estat_gof()`](https://myominnoo.github.io/mStats/reference/estat.md),
negative binomial
[`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md),
incidence rate ratio with
[`ir()`](https://myominnoo.github.io/mStats/reference/epitab.md),
standardisation with
[`dstdize()`](https://myominnoo.github.io/mStats/reference/dstdize.md)
where useful. Caveats: overdispersion, person-years quality, ecological
confounding. Fix: negative binomial or robust errors; say which one
mStats supports.

**L7. Categorical and ordinal outcomes.** `Bang` (1934 x 7:
`living.children`, `age_mean`, `urban`, `user`, `district`).
[`ologit()`](https://myominnoo.github.io/mStats/reference/regress.md) on
number of living children (grouped 1 to 4),
[`mlogit()`](https://myominnoo.github.io/mStats/reference/regress.md) as
a comparison, and a check of the proportional-odds assumption. Caveats:
the ordinal assumption is rarely tested by default; clustering by
`district` ignored. Fix: compare with
[`mlogit()`](https://myominnoo.github.io/mStats/reference/regress.md);
note that multilevel models are outside mStats (point to lme4).

**L8. Survival: Kaplan-Meier to Cox.** `Compaq` (1064 x 7: `status`,
`year` as follow-up in years, `stage`, `hospital`, `ses`, `agegr`).
[`stset()`](https://myominnoo.github.io/mStats/reference/stset.md),
[`sts_list()`](https://myominnoo.github.io/mStats/reference/sts.md),
[`sts_graph()`](https://myominnoo.github.io/mStats/reference/sts.md),
[`sts_test()`](https://myominnoo.github.io/mStats/reference/sts.md),
[`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md),
[`estat_phtest()`](https://myominnoo.github.io/mStats/reference/estat.md),
stratified Cox. Check the meaning of `status` (1 = event?) in the help
page before writing. Caveats: proportional hazards, informative
censoring, stage at diagnosis and lead-time bias. Fix: stratify on the
variable that breaks proportionality.

**L9. Stratified and curvilinear linear regression.** `BP` (100 x 6:
`sbp`, `dbp`, `sex`, `saltadd`, `birthdate`) and `SO2` (15 x 4:
`deaths`, `smoke`, `SO2`).
[`regress()`](https://myominnoo.github.io/mStats/reference/regress.md)
with interaction, polynomial terms,
[`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md),
[`linktest()`](https://myominnoo.github.io/mStats/reference/specification.md).
Caveats: n = 15 for `SO2` (leverage), extrapolation, time-series
dependence in daily data. Fix: use `SO2` only to illustrate a curve; use
`BP` for the main lesson.

**L10. Generalized linear models.** `Decay` (436 x 2: `decay`, `strep`)
or `Suwit` (15 x 3: `worm`, `bloss`).
[`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
with family and link,
[`binreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
for risk ratios,
[`estat_ic()`](https://myominnoo.github.io/mStats/reference/estat.md) to
compare. Caveats: wrong link, overdispersion, small n. Fix: compare
links, check residuals.

**L11. Attitudes and scales.** `Attitudes` (136 x 21: `qa1` to `qa18`,
`sex`, `dep`) and `VCT` (200 x 12).
[`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md)
with item diagnostics,
[`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md) by
group, recoding reversed items. Caveats: alpha is not validity, assumes
one dimension, depends on item count. Fix: inspect item-rest
correlations; note that factor analysis is outside mStats.

**L12. Tables for a manuscript.** `Oswego` or `Compaq`.
[`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md),
[`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md),
saving as a data frame for export. Keep it short; it overlaps the Acock
categorical-tables lesson.

### Command work for the Epicalc series (revised priority, 3 December 2026)

**Status: items 1 to 5 were implemented on 3 December 2026** (tests in
`tests/test-epi-tools.R`). Stata \[PSS\] reference checks for the power
commands and a Stata \[R\] reference check for
[`lrtest()`](https://myominnoo.github.io/mStats/reference/lrtest.md) are
in `benchmarks/cases/phase9.R`. `nlcom` remains deferred unless a lesson
needs it.

Checked against the lessons:
[`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md) (with
`exact`, `woolf`, `cornfield`, `bd`, `tarone`),
[`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md),
[`ir()`](https://myominnoo.github.io/mStats/reference/epitab.md),
[`mcc()`](https://myominnoo.github.io/mStats/reference/epitab.md),
[`mhodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md),
[`tabodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md),
[`nptrend()`](https://myominnoo.github.io/mStats/reference/ranksum.md),
[`poisson_reg()`](https://myominnoo.github.io/mStats/reference/regress.md)
and [`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
with `exposure`,
[`ologit()`](https://myominnoo.github.io/mStats/reference/regress.md),
[`mlogit()`](https://myominnoo.github.io/mStats/reference/regress.md),
[`clogit_reg()`](https://myominnoo.github.io/mStats/reference/regress.md),
[`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md),
[`binreg()`](https://myominnoo.github.io/mStats/reference/regress.md),
[`estat_gof()`](https://myominnoo.github.io/mStats/reference/estat.md),
[`estat_phtest()`](https://myominnoo.github.io/mStats/reference/estat.md)
and
[`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md)
already exist and accept logical or factor 0/1 data.
[`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md)
already prints the likelihood-ratio test of `alpha = 0`. The gaps, in
the order they block lessons:

| Order | Work | Blocks | Done when |
|----|----|----|----|
| 1 | `lrtest(fit1, fit2)`: likelihood-ratio test of nested models, with the Stata layout and checks (same sample, restricted model nested, no robust variance) | L5, L7, L9, L10 | Matches [`anova()`](https://rdrr.io/r/stats/anova.html) or `lmtest::lrtest` on `lm`, `glm` and `ologit`/`mlogit` fits; tests, Rd page, pkgdown entry |
| 2 | `epi_curve(data, onset, by = NULL, interval = "day")`: counts of onsets by interval, a tidy data frame with a print method, ready for `geom_col()` | L1, L2 | Counts equal [`table()`](https://rdrr.io/r/base/table.html) on dates; handles missing onsets and groups |
| 3 | Proportional-odds check for [`ologit()`](https://myominnoo.github.io/mStats/reference/regress.md): `estat_brant(fit)` (Brant-style Wald test per predictor from the binary logits) | L7 | Matches a hand-built set of binary logits; documented as an approximation if it differs from the user-written Stata `brant` |
| 4 | Power and sample size: [`power_twomeans()`](https://myominnoo.github.io/mStats/reference/power.md), [`power_twoproportions()`](https://myominnoo.github.io/mStats/reference/power.md), and [`power_cox()`](https://myominnoo.github.io/mStats/reference/power.md) | sample-size lesson | Each solves for n, power or effect size; matches [`power.t.test()`](https://rdrr.io/r/stats/power.t.test.html) and [`power.prop.test()`](https://rdrr.io/r/stats/power.prop.test.html); a Stata \[PSS\] benchmark is still to add |
| 5 | Process rule: lessons use `data(x, package = "epiDisplay")` and never attach epiDisplay (it masks `cc`, `cs`, `tab`, `summ`, `alpha`) | all | A test fails if a vignette calls [`library(epiDisplay)`](https://rdrr.io/r/base/library.html) |
| later | `nlcom` (delta-method functions of coefficients); [`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md) covers the linear cases | none | Only if a lesson needs it |

Do not build: multilevel models, Epicalc’s automatic plot-on-summary
behaviour, or `tableStack`
([`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md)
and
[`table_stat()`](https://myominnoo.github.io/mStats/reference/table_stat.md)
cover it). Each new command follows the usual cycle: find a printed or
reference result, add a test and benchmark where a Stata value exists,
write the command, Rd page, journey step and `_pkgdown.yml` entry, and
list it in NEWS.

### Gaps to close or document

1.  **Sample size and power (Epicalc ch. 24).** Decide between a command
    project (`power_*()` helpers, benchmarked) and a lesson using base
    R’s
    [`power.t.test()`](https://rdrr.io/r/stats/power.t.test.html)/[`power.prop.test()`](https://rdrr.io/r/stats/power.prop.test.html).
    Default: lesson now, commands later.
2.  **Multilevel models (ch. 20).** Out of scope; list as a gap in the
    command inventory and point to lme4 in the paired-and-repeated
    lesson.
3.  **Exact tests and exact odds ratios** for the small `Oswego` table:
    check what
    [`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md) and
    [`tabodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md)
    provide before L3.

### Schedule and gates

| Step | Content | Gate |
|----|----|----|
| A | Add epiDisplay to `Suggests`; confirm every dataset loads; draft the lesson template | `R CMD check` clean |
| B | L1 to L3 (outbreak, confounding) | render, numbers checked against printed output, comparison with a second method |
| C | L4 and L5 (case-control) | [`clogit_reg()`](https://myominnoo.github.io/mStats/reference/regress.md) agrees with [`survival::clogit()`](https://rdrr.io/pkg/survival/man/clogit.html) |
| D | L6 to L8 (counts, categories, survival) | each lesson’s check against a package result |
| E | L9 to L12 | render; Learn page and “Next” path updated |
| F | Gaps 1 and 3 resolved or documented | decision recorded in STATUS.md |

Each step ends with `verify.R full`, `check_pkgdown()`, STATUS.md and
NEWS.md updated, then one commit and push of the files changed, as
AGENTS.md requires.

## Phases

| Phase | Scope | Commands |
|----|----|----|
| 0 | Foundation | Package skeleton, printing engine, tests, command inventory from the guide |
| 1 | Explore data | `describe`, `codebook`, `summarize`, `inspect`, `count`, `list`, `tabulate`, `tabstat` |
| 2 | Manage data | `egen`, `recode`, `label`, `encode`/`decode`, `duplicates`, `merge`, `append`, `collapse`, `reshape` |
| 3 | Epidemiology | `ir`, `cs`, `cc`, `mcc`, `tabodds`, `mhodds`, immediate forms, standardization |
| 4 | Statistical tests | `ttest`, `prtest`, `ranksum`, `signrank`, `oneway`, `anova`, `correlate`, `ci` |
| 5 | Regression | `regress`, `logistic`, `poisson`, `nbreg`, `ologit`, `mlogit`, `clogit`, `glm`, post-estimation |
| 6 | Survival | `stset`, `sts`, `stcox`, `streg`, `strate`, `stsplit` |
| Later | Advanced | Mixed models, survey, causal inference, meta-analysis, multiple imputation |

Each command follows the same cycle: write a short spec from its help
page, build, test, document and add an example.

## Version target

Stata 19 with the StataNow updates. The latest update found is dated 4
November 2026; no Stata 20 announcement was found. Core commands come
first, and newer additions go under “Later”.

## Branch and release

- Built on `dev-3.6.0`, merged into `main` with 4.1.0 and 4.2.0; work
  now happens on `main`, and the `dev*` branches were removed.
- Release the rebuild as **4.0.0**, since renaming or removing functions
  breaks existing users.
- First milestone: phases 0 and 1, with `codebook` as the model for the
  rest.

## Prerequisites

R 4.6.2 is installed. A check did not find `testthat`, `devtools`,
`dplyr` or `pdftools`; phase 0 needs them from CRAN. `pdftools` would
allow reading the guide.

## Sources

- [codebook help](https://www.stata.com/help.cgi?codebook)
- [Epidemiology tables help](https://www.stata.com/help.cgi?epitab)
- [Stata 19 features](https://www.stata.com/new-in-stata/features/)
- [StataNow updates](https://www.stata.com/news/statanow-updates/)
- [Stata 19 release
  post](https://blog.stata.com/2025/04/08/stata-19-is-released/)
