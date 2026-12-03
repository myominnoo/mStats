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

Still on the “next” list: `probit`, `oprobit`, `cloglog`, `binreg`,
`zip`, `zinb`, `tobit`, `intreg`, `table`, `nptrend`, `symmetry`,
`reri`, `stdescribe`, `stsum`, `stir`, `stptime`, `stmh`, `stmc`,
`ltable`, `sts generate`, `stcurve` and `stvary`.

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
