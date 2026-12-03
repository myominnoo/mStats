# mStats <img src="man/figures/logo.png" align="right" height="139" alt="mStats logo: a statistical hierarchy in a shield" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/myominnoo/mStats/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/myominnoo/mStats/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/myominnoo/mStats/actions/workflows/pkgdown.yaml/badge.svg)](https://myominnoo.github.io/mStats/)
[![GitHub release](https://img.shields.io/github/v/release/myominnoo/mStats)](https://github.com/myominnoo/mStats/releases/latest)
[![CRAN status](https://www.r-pkg.org/badges/version/mStats)](https://CRAN.R-project.org/package=mStats)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue.svg)](https://myominnoo.github.io/mStats/LICENSE.html)
[![Last commit](https://img.shields.io/github/last-commit/myominnoo/mStats)](https://github.com/myominnoo/mStats/commits/main)
[![Issues](https://img.shields.io/github/issues/myominnoo/mStats)](https://github.com/myominnoo/mStats/issues)
[![Lifecycle: maturing](https://img.shields.io/badge/lifecycle-maturing-blue.svg)](https://lifecycle.r-lib.org/articles/stages.html#maturing)
<!-- badges: end -->

Stata-style commands for exploring data and for epidemiological and statistical
analysis in R.

If you know a Stata command, you should be able to type its R twin, use familiar
options and read familiar output. mStats is not affiliated with or endorsed by
StataCorp.

> **Version 4.** 4.0.0 rebuilt the package; code written for 3.x needs
> changes (see [NEWS](https://myominnoo.github.io/mStats/news/index.html)). Install from GitHub for the documented
> version: CRAN still carries an older, incompatible 3.x release.

**[Learn: every lesson](https://myominnoo.github.io/mStats/articles/learn.html)** · [Start here: describing data](https://myominnoo.github.io/mStats/articles/descriptive-statistics.html) · [Command reference](https://myominnoo.github.io/mStats/reference/index.html) · [Changelog](https://myominnoo.github.io/mStats/news/index.html)

Documentation, help pages and worked examples: <https://myominnoo.github.io/mStats/>

## Project status and limitations

mStats is a hobby project built entirely with AI. Its calculations are
benchmarked for accuracy against published reference results, but those checks
cannot cover every dataset, option, or analytical situation. There is no
warranty or guarantee of correctness: use it at your own risk, and independently
verify results that inform research, clinical, policy, or other important decisions.

Bug reports, corrections, tests, documentation improvements, and contributions
are welcome through [GitHub Issues](https://github.com/myominnoo/mStats/issues)
and pull requests. Maintenance is volunteer and best-effort; issues will be
addressed when time permits.

## Installation

Install from GitHub (needs R 4.1 or later):

```r
install.packages("remotes")
remotes::install_github("myominnoo/mStats")
```

Reading Stata files uses `haven`, and grouped summaries use `dplyr`:

```r
install.packages(c("haven", "dplyr"))
```

## Quick start

Every command takes the data first. Variables are written without quotes, and
`tidyselect` helpers such as `starts_with()` work where variables are chosen.

Explore data:

```r
library(mStats)

describe(mtcars)
codebook(airquality, Ozone, Month)
summ(mtcars, mpg, wt, detail = TRUE)
tab(mtcars, cyl, gear)                     # one-way table for each

# two-way: group by the column variable
mtcars |>
  dplyr::group_by(gear) |>
  tab(am, row = TRUE, chi2 = TRUE)

# Stata's by: prefix is dplyr::group_by()
mtcars |>
  dplyr::group_by(am) |>
  summ(mpg)
```

Manage data:

```r
cars <- egen(dplyr::group_by(mtcars, cyl), mean_mpg = mean(mpg))
cars <- recode_vars(cars, mpg,
                    rules = c("min/20 = 1 'low'", "20/max = 2 'high'"),
                    generate = "economy")
tab(cars, economy)
```

Epidemiology and tests:

```r
cci(4, 386, 4, 1250)
ttest(mtcars, mpg, by = am)
oneway(PlantGrowth, weight, group, bonferroni = TRUE)
```

Regression and post-estimation. Give a formula, or the outcome followed by the
predictors:

```r
fit <- logistic(mtcars, am ~ wt + hp)
fit
margins(fit, dydx = "wt")

linear <- regress(mtcars, mpg, wt, factor(cyl))
test_parm(linear, "factor(cyl)")
head(predict(linear))
```

Checking a model, and a descriptive "Table 1":

```r
estat_gof(fit, group = 4)       # Hosmer-Lemeshow
estat_classification(fit)
lroc(fit)
linktest(linear)
estat_hettest(linear)

cars <- transform(mtcars, cyl = factor(cyl))
cars |>
  dplyr::group_by(am) |>
  dtable(mpg, wt, cyl, test = TRUE)

margins(logit(cars, am ~ wt + cyl), cyl, contrast = TRUE)
```

Survival analysis:

```r
lung <- survival::lung
lung$dead <- lung$status - 1

s <- stset(lung, time, failure = dead)
sts_test(s, sex)
stci(s, by = sex)
cox <- stcox(s, age, sex)
estat_phtest(cox, detail = TRUE)
```

## Commands

| Area | Stata | mStats |
|---|---|---|
| Explore | `describe`, `codebook`, `inspect` | `describe()`, `codebook()`, `inspect()` |
| | `summarize`, `tabstat`, `tabulate` | `summ()`, `tabstat()`, `tab()` |
| | `count`, `list` | `count_obs()`, `list_obs()` |
| Manage | `egen`, `recode` | `egen()`, `recode_vars()` |
| | `label` | `label_data()`, `label_variable()`, `label_define()`, `label_values()` |
| | `encode`, `decode`, `duplicates` | `encode()`, `decode()`, `duplicates()` |
| | `merge`, `append`, `collapse` | `merge_data()`, `append_data()`, `collapse_data()` |
| | `reshape` | `reshape_long()`, `reshape_wide()` |
| Epidemiology | `ir`, `cs`, `cc`, `mcc` | `ir()`, `cs()`, `cc()`, `mcc()` |
| | `iri`, `csi`, `cci`, `mcci` | `iri()`, `csi()`, `cci()`, `mcci()` |
| | `tabodds`, `mhodds` | `tabodds()`, `mhodds()` |
| | `dstdize`, `istdize` | `dstdize()`, `istdize()` |
| Tests | `ttest`, `prtest` | `ttest()`, `ttesti()`, `prtest()`, `prtesti()` |
| | `ranksum`, `signrank` | `ranksum()`, `signrank()` |
| | `oneway`, `anova` | `oneway()`, `anova_model()` |
| | `correlate`, `pwcorr` | `correlate()`, `pwcorr()` |
| | `ci`, `cii` | `ci_means()`, `ci_proportions()`, `ci_variances()`, `cii_means()`, `cii_proportions()`, `cii_variances()` |
| Regression | `regress`, `logit`, `logistic` | `regress()`, `logit()`, `logistic()` |
| | `poisson`, `nbreg`, `glm` | `poisson_reg()`, `nbreg()`, `glm_reg()` |
| | `ologit`, `mlogit`, `clogit` | `ologit()`, `mlogit()`, `clogit_reg()` |
| | `predict`, `test`, `lincom` | `predict()`, `test_parm()`, `lincom()` |
| | `margins`, `marginsplot` | `margins()`, `marginsplot()` |
| Model checks | `estat gof`, `estat classification` | `estat_gof()`, `estat_classification()` |
| | `lroc`, `lsens`, `linktest` | `lroc()`, `lsens()`, `linktest()` |
| | `estat ic`, `estat vif` | `estat_ic()`, `estat_vif()` |
| | `estat ovtest`, `estat hettest` | `estat_ovtest()`, `estat_hettest()` |
| Diagnostic tests | `kap`, `roctab`, `roccomp` | `kap()`, `roctab()`, `roccomp()` |
| Measurement | `alpha`, `icc`, `esize` | `alpha()`, `icc()`, `esize()` |
| Tables | `dtable` | `dtable()` |
| Survival | `stset`, `stsplit` | `stset()`, `stsplit()` |
| | `sts list`, `sts test`, `sts graph` | `sts_list()`, `sts_test()`, `sts_graph()` |
| | `stci`, `strate` | `stci()`, `strate()` |
| | `stcox`, `estat phtest`, `streg`, `stcrreg` | `stcox()`, `estat_phtest()`, `streg()`, `stcrreg()` |

Each command has a help page, for example `?tab`. The
[command inventory](https://github.com/myominnoo/mStats/blob/main/guides/command-inventory.md) lists every entry in Stata's
[D], [R] and [ST] manuals and where mStats stands on it.

## Vignettes

- *Checking a logistic model*: Table 1, goodness of fit, classification, ROC
  and influence, on the low birth weight data.
- 22 vignettes following UCLA OARC's Stata Learning Modules the R way, with
  tidyverse code: describing data, subsets, missing values, labels, dates,
  combining and reshaping data, statistical tests, and graphics with ggplot2.
- *Epidemiology, the R way*: 13 investigations (outbreaks, case-control studies,
  counts, ordinal outcomes, survival, linear models, scales, tables and sample
  size) on small public datasets, each with annotated output and caveats.
- *Acock, the R way*: questionnaire coding, reverse scoring, scale reliability
  and reproducible scale construction.

Browse them on the [Learn page](https://myominnoo.github.io/mStats/articles/learn.html)
or with `browseVignettes("mStats")`.

## How it differs from Stata

- **Names.** Some commands are renamed so they do not clash with R or `dplyr`,
  as the table shows.
- **Results.** Commands that report return an object that prints a table and
  keeps the numbers in `$table`. Data commands return a new data frame; nothing
  is changed in place.
- **Value labels.** In models a labelled number is continuous. Wrap it in
  `factor()` where Stata would use `i.`.
- **Missing text** is `NA`, not an empty string, in new variables.
- **`merge_data()`** keeps the row order and has no many-to-many merge.

## Accuracy

Results are compared with values printed in Stata's manuals, with NIST certified
datasets and with other R packages. See the
[benchmark results](benchmarks/RESULTS.md) and
[how they were made](https://github.com/myominnoo/mStats/blob/main/benchmarks/README.md).

Stata itself has not been run, so agreement is shown only for the examples and
options checked. Known mismatches are listed with their reasons in
[known-differences.csv](benchmarks/known-differences.csv). Two to note: with an
empty cell, `anova_model()` partial sums of squares for main effects can differ
greatly from Stata's, and it warns; `stcrreg()` standard errors agree with
Stata's to three or four significant digits. Check important results
independently.

There is also a pilot [side-by-side walk-through](guides/html/descriptive.html)
(download the file and open it in a browser).

## Not yet supported

- Weights other than frequency weights; most test and survival commands take
  none.
- `if` and `in`: filter the data first.
- `tab1`, `tab2`, `tabi`, and the `gamma` and `taub` options of `tabulate`.
- Clustered `prtest`; nested and repeated-measures ANOVA.
- `margins` elasticities and contrasts other than against the first level.
- `probit`, `binreg`, zero-inflated and censored models, and Stata's `table`.
- Frailty, ancillary-parameter and generalized gamma survival models;
  `stcrreg()` with delayed entry.

[PLAN.md](PLAN.md) has the roadmap, and the inventory's "next" list the
commands planned after 4.2.0.

## Development

From the repository root:

```sh
Rscript .claude/skills/verify-mstats/scripts/verify.R full
```

That builds the package, runs the tests and example commands, and runs
`R CMD check`. After changing a calculation, also run the benchmarks:

```sh
Rscript benchmarks/run.R
```

Work happens on `main`; CI runs `R CMD check` on five platforms for every
push, and the website rebuilds from `main`.

## Licence

MIT. See [LICENSE](LICENSE).
