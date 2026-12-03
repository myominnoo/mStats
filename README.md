# mStats

Stata-style commands for exploring data and for epidemiological and statistical
analysis in R.

If you know a Stata command, you should be able to type its R twin, use familiar
options and read familiar output. mStats is not affiliated with or endorsed by
StataCorp.

> **In development.** This branch is a rebuild that will be released as 4.0.0.
> It is not compatible with earlier versions. The version on CRAN is an older
> release with a different set of functions.

## Installation

Install this branch from GitHub (needs R 4.1 or later):

```r
install.packages("remotes")
remotes::install_github("myominnoo/mStats@dev-3.6.0")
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

Survival analysis:

```r
lung <- survival::lung
lung$dead <- lung$status - 1

s <- stset(lung, time, failure = dead)
sts_test(s, sex)
stcox(s, age, sex)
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
| | `predict`, `test`, `lincom`, `margins` | `predict()`, `test_parm()`, `lincom()`, `margins()` |
| Survival | `stset`, `stsplit` | `stset()`, `stsplit()` |
| | `sts list`, `sts test`, `sts graph` | `sts_list()`, `sts_test()`, `sts_graph()` |
| | `strate`, `stcox`, `streg` | `strate()`, `stcox()`, `streg()` |

Each command has a help page, for example `?tab`.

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
[how they were made](benchmarks/README.md).

Stata itself has not been run, so agreement is shown only for the examples and
options checked. One known mismatch: with an empty cell, `anova_model()` partial
sums of squares for main effects can differ greatly from Stata's, and it warns.
Check important results independently.

There is also a pilot [side-by-side walk-through](guides/html/descriptive.html)
(download the file and open it in a browser).

## Not yet supported

- Weights other than frequency weights; most test and survival commands take
  none.
- `if` and `in`: filter the data first.
- `tab1`, `tab2`, `tabi`, and the `gamma` and `taub` options of `tabulate`.
- Clustered `prtest`; nested and repeated-measures ANOVA.
- `margins` contrasts and `over()`; most `estat` commands.
- Frailty, ancillary-parameter and generalized gamma survival models.

[PLAN.md](PLAN.md) has the roadmap.

## Development

From the repository root, on Windows with R 4.6.2 (change the path to suit):

```powershell
& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" .claude/skills/verify-mstats/scripts/verify.R full
```

That builds the package, runs the tests and example commands, and runs
`R CMD check`. After changing a calculation, also run the benchmarks:

```powershell
& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" benchmarks/run.R
```

## Licence

MIT. See [LICENSE](LICENSE).
