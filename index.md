# mStats

Stata-style commands for exploring data and for epidemiological and
statistical analysis in R.

If you know a Stata command, you should be able to type its R twin, use
familiar options and read familiar output. mStats is not affiliated with
or endorsed by StataCorp.

> **Version 4.** 4.0.0 rebuilt the package; code written for 3.x needs
> changes (see
> [NEWS](https://myominnoo.github.io/mStats/news/index.html)). Install
> from GitHub for the documented version: CRAN still carries an older,
> incompatible 3.x release.

**[Learn: every
lesson](https://myominnoo.github.io/mStats/articles/learn.html)** ·
[Start here: describing
data](https://myominnoo.github.io/mStats/articles/descriptive-statistics.html)
· [Command
reference](https://myominnoo.github.io/mStats/reference/index.html) ·
[Changelog](https://myominnoo.github.io/mStats/news/index.html)

Documentation, help pages and worked examples:
<https://myominnoo.github.io/mStats/>

## Project status and limitations

mStats is a hobby project built entirely with AI. Its calculations are
benchmarked for accuracy against published reference results, but those
checks cannot cover every dataset, option, or analytical situation.
There is no warranty or guarantee of correctness: use it at your own
risk, and independently verify results that inform research, clinical,
policy, or other important decisions.

Bug reports, corrections, tests, documentation improvements, and
contributions are welcome through [GitHub
Issues](https://github.com/myominnoo/mStats/issues) and pull requests.
Maintenance is volunteer and best-effort; issues will be addressed when
time permits.

## Installation

Install from GitHub (needs R 4.1 or later):

``` r

install.packages("remotes")
remotes::install_github("myominnoo/mStats")
```

Reading Stata files uses `haven`, and grouped summaries use `dplyr`:

``` r

install.packages(c("haven", "dplyr"))
```

## Quick start

Every command takes the data first. Variables are written without
quotes, and `tidyselect` helpers such as
[`starts_with()`](https://tidyselect.r-lib.org/reference/starts_with.html)
work where variables are chosen.

Explore data:

``` r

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

``` r

cars <- egen(dplyr::group_by(mtcars, cyl), mean_mpg = mean(mpg))
cars <- recode_vars(cars, mpg,
                    rules = c("min/20 = 1 'low'", "20/max = 2 'high'"),
                    generate = "economy")
tab(cars, economy)
```

Epidemiology and tests:

``` r

cci(4, 386, 4, 1250)
ttest(mtcars, mpg, by = am)
oneway(PlantGrowth, weight, group, bonferroni = TRUE)
```

Regression and post-estimation. Give a formula, or the outcome followed
by the predictors:

``` r

fit <- logistic(mtcars, am ~ wt + hp)
fit
margins(fit, dydx = "wt")

linear <- regress(mtcars, mpg, wt, factor(cyl))
test_parm(linear, "factor(cyl)")
head(predict(linear))
```

Checking a model, and a descriptive “Table 1”:

``` r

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

``` r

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
|----|----|----|
| Explore | `describe`, `codebook`, `inspect` | [`describe()`](https://myominnoo.github.io/mStats/reference/describe.md), [`codebook()`](https://myominnoo.github.io/mStats/reference/codebook.md), [`inspect()`](https://myominnoo.github.io/mStats/reference/inspect.md) |
|  | `summarize`, `tabstat`, `tabulate` | [`summ()`](https://myominnoo.github.io/mStats/reference/summ.md), [`tabstat()`](https://myominnoo.github.io/mStats/reference/tabstat.md), [`tab()`](https://myominnoo.github.io/mStats/reference/tab.md) |
|  | `count`, `list` | [`count_obs()`](https://myominnoo.github.io/mStats/reference/count_obs.md), [`list_obs()`](https://myominnoo.github.io/mStats/reference/list_obs.md) |
| Manage | `egen`, `recode` | [`egen()`](https://myominnoo.github.io/mStats/reference/egen.md), [`recode_vars()`](https://myominnoo.github.io/mStats/reference/recode_vars.md) |
|  | `label` | [`label_data()`](https://myominnoo.github.io/mStats/reference/labels.md), [`label_variable()`](https://myominnoo.github.io/mStats/reference/labels.md), [`label_define()`](https://myominnoo.github.io/mStats/reference/labels.md), [`label_values()`](https://myominnoo.github.io/mStats/reference/labels.md) |
|  | `encode`, `decode`, `duplicates` | [`encode()`](https://myominnoo.github.io/mStats/reference/encode.md), [`decode()`](https://myominnoo.github.io/mStats/reference/encode.md), [`duplicates()`](https://myominnoo.github.io/mStats/reference/duplicates.md) |
|  | `merge`, `append`, `collapse` | [`merge_data()`](https://myominnoo.github.io/mStats/reference/merge_data.md), [`append_data()`](https://myominnoo.github.io/mStats/reference/append_data.md), [`collapse_data()`](https://myominnoo.github.io/mStats/reference/collapse_data.md) |
|  | `reshape` | [`reshape_long()`](https://myominnoo.github.io/mStats/reference/reshape.md), [`reshape_wide()`](https://myominnoo.github.io/mStats/reference/reshape.md) |
| Epidemiology | `ir`, `cs`, `cc`, `mcc` | [`ir()`](https://myominnoo.github.io/mStats/reference/epitab.md), [`cs()`](https://myominnoo.github.io/mStats/reference/epitab.md), [`cc()`](https://myominnoo.github.io/mStats/reference/epitab.md), [`mcc()`](https://myominnoo.github.io/mStats/reference/epitab.md) |
|  | `iri`, `csi`, `cci`, `mcci` | [`iri()`](https://myominnoo.github.io/mStats/reference/epitab.md), [`csi()`](https://myominnoo.github.io/mStats/reference/epitab.md), [`cci()`](https://myominnoo.github.io/mStats/reference/epitab.md), [`mcci()`](https://myominnoo.github.io/mStats/reference/epitab.md) |
|  | `tabodds`, `mhodds` | [`tabodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md), [`mhodds()`](https://myominnoo.github.io/mStats/reference/tabodds.md) |
|  | `dstdize`, `istdize` | [`dstdize()`](https://myominnoo.github.io/mStats/reference/dstdize.md), [`istdize()`](https://myominnoo.github.io/mStats/reference/dstdize.md) |
| Tests | `ttest`, `prtest` | [`ttest()`](https://myominnoo.github.io/mStats/reference/ttest.md), [`ttesti()`](https://myominnoo.github.io/mStats/reference/ttest.md), [`prtest()`](https://myominnoo.github.io/mStats/reference/ttest.md), [`prtesti()`](https://myominnoo.github.io/mStats/reference/ttest.md) |
|  | `ranksum`, `signrank` | [`ranksum()`](https://myominnoo.github.io/mStats/reference/ranksum.md), [`signrank()`](https://myominnoo.github.io/mStats/reference/ranksum.md) |
|  | `oneway`, `anova` | [`oneway()`](https://myominnoo.github.io/mStats/reference/oneway.md), [`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md) |
|  | `correlate`, `pwcorr` | [`correlate()`](https://myominnoo.github.io/mStats/reference/correlate.md), [`pwcorr()`](https://myominnoo.github.io/mStats/reference/correlate.md) |
|  | `ci`, `cii` | [`ci_means()`](https://myominnoo.github.io/mStats/reference/ci.md), [`ci_proportions()`](https://myominnoo.github.io/mStats/reference/ci.md), [`ci_variances()`](https://myominnoo.github.io/mStats/reference/ci.md), [`cii_means()`](https://myominnoo.github.io/mStats/reference/ci.md), [`cii_proportions()`](https://myominnoo.github.io/mStats/reference/ci.md), [`cii_variances()`](https://myominnoo.github.io/mStats/reference/ci.md) |
| Regression | `regress`, `logit`, `logistic` | [`regress()`](https://myominnoo.github.io/mStats/reference/regress.md), [`logit()`](https://myominnoo.github.io/mStats/reference/regress.md), [`logistic()`](https://myominnoo.github.io/mStats/reference/regress.md) |
|  | `poisson`, `nbreg`, `glm` | [`poisson_reg()`](https://myominnoo.github.io/mStats/reference/regress.md), [`nbreg()`](https://myominnoo.github.io/mStats/reference/regress.md), [`glm_reg()`](https://myominnoo.github.io/mStats/reference/regress.md) |
|  | `ologit`, `mlogit`, `clogit` | [`ologit()`](https://myominnoo.github.io/mStats/reference/regress.md), [`mlogit()`](https://myominnoo.github.io/mStats/reference/regress.md), [`clogit_reg()`](https://myominnoo.github.io/mStats/reference/regress.md) |
|  | `predict`, `test`, `lincom` | [`predict()`](https://rdrr.io/r/stats/predict.html), [`test_parm()`](https://myominnoo.github.io/mStats/reference/postestimation.md), [`lincom()`](https://myominnoo.github.io/mStats/reference/postestimation.md) |
|  | `margins`, `marginsplot` | [`margins()`](https://myominnoo.github.io/mStats/reference/postestimation.md), [`marginsplot()`](https://myominnoo.github.io/mStats/reference/postestimation.md) |
| Model checks | `estat gof`, `estat classification` | [`estat_gof()`](https://myominnoo.github.io/mStats/reference/estat.md), [`estat_classification()`](https://myominnoo.github.io/mStats/reference/estat.md) |
|  | `lroc`, `lsens`, `linktest` | [`lroc()`](https://myominnoo.github.io/mStats/reference/estat.md), [`lsens()`](https://myominnoo.github.io/mStats/reference/estat.md), [`linktest()`](https://myominnoo.github.io/mStats/reference/specification.md) |
|  | `estat ic`, `estat vif` | [`estat_ic()`](https://myominnoo.github.io/mStats/reference/estat.md), [`estat_vif()`](https://myominnoo.github.io/mStats/reference/estat.md) |
|  | `estat ovtest`, `estat hettest` | [`estat_ovtest()`](https://myominnoo.github.io/mStats/reference/specification.md), [`estat_hettest()`](https://myominnoo.github.io/mStats/reference/specification.md) |
| Diagnostic tests | `kap`, `roctab`, `roccomp` | [`kap()`](https://myominnoo.github.io/mStats/reference/kap.md), [`roctab()`](https://myominnoo.github.io/mStats/reference/roc.md), [`roccomp()`](https://myominnoo.github.io/mStats/reference/roc.md) |
| Measurement | `alpha`, `icc`, `esize` | [`alpha()`](https://myominnoo.github.io/mStats/reference/measurement.md), [`icc()`](https://myominnoo.github.io/mStats/reference/measurement.md), [`esize()`](https://myominnoo.github.io/mStats/reference/measurement.md) |
| Tables | `dtable` | [`dtable()`](https://myominnoo.github.io/mStats/reference/dtable.md) |
| Survival | `stset`, `stsplit` | [`stset()`](https://myominnoo.github.io/mStats/reference/stset.md), [`stsplit()`](https://myominnoo.github.io/mStats/reference/stset.md) |
|  | `sts list`, `sts test`, `sts graph` | [`sts_list()`](https://myominnoo.github.io/mStats/reference/sts.md), [`sts_test()`](https://myominnoo.github.io/mStats/reference/sts.md), [`sts_graph()`](https://myominnoo.github.io/mStats/reference/sts.md) |
|  | `stci`, `strate` | [`stci()`](https://myominnoo.github.io/mStats/reference/stci.md), [`strate()`](https://myominnoo.github.io/mStats/reference/sts.md) |
|  | `stcox`, `estat phtest`, `streg`, `stcrreg` | [`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md), [`estat_phtest()`](https://myominnoo.github.io/mStats/reference/estat.md), [`streg()`](https://myominnoo.github.io/mStats/reference/stcox.md), [`stcrreg()`](https://myominnoo.github.io/mStats/reference/stcox.md) |

Each command has a help page, for example
[`?tab`](https://myominnoo.github.io/mStats/reference/tab.md). The
[command
inventory](https://github.com/myominnoo/mStats/blob/main/guides/command-inventory.md)
lists every entry in Stata’s \[D\], \[R\] and \[ST\] manuals and where
mStats stands on it.

## Vignettes

- *Checking a logistic model*: Table 1, goodness of fit, classification,
  ROC and influence, on the low birth weight data.
- 22 vignettes following UCLA OARC’s Stata Learning Modules the R way,
  with tidyverse code: describing data, subsets, missing values, labels,
  dates, combining and reshaping data, statistical tests, and graphics
  with ggplot2.
- *Epidemiology, the R way*: 13 investigations (outbreaks, case-control
  studies, counts, ordinal outcomes, survival, linear models, scales,
  tables and sample size) on small public datasets, each with annotated
  output and caveats.
- *Acock, the R way*: questionnaire coding, reverse scoring, scale
  reliability and reproducible scale construction.

Browse them on the [Learn
page](https://myominnoo.github.io/mStats/articles/learn.html) or with
`browseVignettes("mStats")`.

## How it differs from Stata

- **Names.** Some commands are renamed so they do not clash with R or
  `dplyr`, as the table shows.
- **Results.** Commands that report return an object that prints a table
  and keeps the numbers in `$table`. Data commands return a new data
  frame; nothing is changed in place.
- **Value labels.** In models a labelled number is continuous. Wrap it
  in [`factor()`](https://rdrr.io/r/base/factor.html) where Stata would
  use `i.`.
- **Missing text** is `NA`, not an empty string, in new variables.
- **[`merge_data()`](https://myominnoo.github.io/mStats/reference/merge_data.md)**
  keeps the row order and has no many-to-many merge.

## Accuracy

Results are compared with values printed in Stata’s manuals, with NIST
certified datasets and with other R packages. See the [benchmark
results](https://myominnoo.github.io/mStats/benchmarks/RESULTS.md) and
[how they were
made](https://github.com/myominnoo/mStats/blob/main/benchmarks/README.md).

Stata itself has not been run, so agreement is shown only for the
examples and options checked. Known mismatches are listed with their
reasons in
[known-differences.csv](https://myominnoo.github.io/mStats/benchmarks/known-differences.csv).
Two to note: with an empty cell,
[`anova_model()`](https://myominnoo.github.io/mStats/reference/oneway.md)
partial sums of squares for main effects can differ greatly from
Stata’s, and it warns;
[`stcrreg()`](https://myominnoo.github.io/mStats/reference/stcox.md)
standard errors agree with Stata’s to three or four significant digits.
Check important results independently.

There is also a pilot [side-by-side
walk-through](https://myominnoo.github.io/mStats/guides/html/descriptive.md)
(download the file and open it in a browser).

## Not yet supported

- Weights other than frequency weights; most test and survival commands
  take none.
- `if` and `in`: filter the data first.
- `tab1`, `tab2`, `tabi`, and the `gamma` and `taub` options of
  `tabulate`.
- Clustered `prtest`; nested and repeated-measures ANOVA.
- `margins` elasticities and contrasts other than against the first
  level.
- `probit`, `binreg`, zero-inflated and censored models, and Stata’s
  `table`.
- Frailty, ancillary-parameter and generalized gamma survival models;
  [`stcrreg()`](https://myominnoo.github.io/mStats/reference/stcox.md)
  with delayed entry.

[PLAN.md](https://myominnoo.github.io/mStats/PLAN.md) has the roadmap,
and the inventory’s “next” list the commands planned after 4.2.0.

## Development

From the repository root:

``` sh
Rscript .claude/skills/verify-mstats/scripts/verify.R full
```

That builds the package, runs the tests and example commands, and runs
`R CMD check`. After changing a calculation, also run the benchmarks:

``` sh
Rscript benchmarks/run.R
```

Work happens on `main`; CI runs `R CMD check` on five platforms for
every push, and the website rebuilds from `main`.

## Licence

MIT. See [LICENSE](https://myominnoo.github.io/mStats/LICENSE).
