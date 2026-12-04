# Survivor functions, tests and rates

Modelled on Stata's `sts` and `strate`.

## Usage

``` r
sts_list(data, by = NULL, cumhaz = FALSE, failure = FALSE, at = NULL,
         level = 95, max_rows = 100)
sts_test(data, groups, test = "logrank", strata = NULL)
sts_graph(data, by = NULL, cumhaz = FALSE, failure = FALSE, ci = FALSE,
          level = 95, ...)
sts_generate(data, type = c("survival", "se_survival", "hazard",
  "se_loglog_survival", "lower_survival", "upper_survival", "failure",
  "se_failure", "lower_failure", "upper_failure", "cumhaz", "se_cumhaz",
  "lower_cumhaz", "upper_cumhaz", "risk", "failures", "s", "se(s)",
  "h", "se(lls)", "lb(s)", "ub(s)", "f", "se(f)", "lb(f)", "ub(f)",
  "na", "se(na)", "lb(na)", "ub(na)", "n", "d"), name = NULL,
  by = NULL, level = 95, fit = NULL, at = NULL)
strate(data, ..., per = 1, smr = NULL, level = 95)
```

## Arguments

- data:

  Data declared with
  [`stset`](https://myominnoo.github.io/mStats/reference/stset.md).

- by, groups:

  Grouping variables for separate summaries, tests, or generated
  functions.

- cumhaz, failure:

  Nelson-Aalen cumulative hazard, or the failure function.

- at:

  For `sts_list()`, times at which to report; for Cox-adjusted
  `sts_generate()`, one named covariate profile as a list or one-row
  data frame.

- test:

  `"logrank"`, `"wilcoxon"`, `"tware"` or `"peto"`.

- strata:

  Stratifying variables.

- ci:

  Draw confidence limits.

- ...:

  For `sts_graph`, plot settings; for `strate`, grouping variables.

- per:

  Report rates per this many units of time.

- smr:

  Variable holding standard rates, for standardized mortality ratios.

- level:

  Confidence level in percent.

- max_rows:

  Rows to print.

- type:

  For `sts_generate()`, whether to generate Kaplan–Meier survival and
  failure estimates, related standard errors and confidence limits,
  hazard increments, Nelson–Aalen cumulative hazard, risk counts, or
  event counts. Stata function names such as `"s"`, `"lb(s)"`, and
  `"na"` are accepted as aliases.

- name:

  For `sts_generate()`, the name of the generated numeric column.

- fit:

  An [`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md)
  result for generating adjusted survival, failure, or hazard values.

## Details

Without `fit`, `sts_generate()` calculates the Kaplan–Meier or
Nelson–Aalen functions from the declared sample. With an
[`stcox()`](https://myominnoo.github.io/mStats/reference/stcox.md)
result, it generates adjusted survival, failure, or hazard values from
that model's baseline hazard. By default, numeric covariates are set to
zero and categorical covariates to their reference level (or level `"0"`
when present); supply `at` to choose one profile. A stratified Cox fit
uses a separate baseline for each stratum. Generated values are `NA`
outside the fit's estimation sample. Adjusted standard errors,
confidence limits, counts, and combinations with `by` are not supported.
For smoothed Cox hazard curves, see `stcurve(type = "hazard")`.

## Value

A report with a `table`; `sts_graph` returns the plotted values
invisibly.

## Examples

``` r
lung <- survival::lung
lung$dead <- lung$status - 1
s <- stset(lung, time, failure = dead)
sts_list(s, by = sex, at = c(100, 500))
#> Kaplan-Meier survivor function
#> ---------------------------------------------------------------------------
#> Group | Time  At risk  Fail  Net lost  Function  Std. err.  [95% CI       ]
#> ---------------------------------------------------------------------------
#> sex=1 |  100      114    24         0    0.8261     0.0323   0.7519  0.8799
#> sex=1 |  500       20    96        22    0.2232     0.0402   0.1500  0.3056
#> sex=2 |  100       82     7         1    0.9221     0.0283   0.8435  0.9621
#> sex=2 |  500       21    42        27    0.4110     0.0626   0.2883  0.5296
#> ---------------------------------------------------------------------------
sts_test(s, sex)
#> Log-rank test
#> --------------------------
#>   sex | Observed  Expected
#> --------------------------
#>     1 |      112     91.58
#>     2 |       53     73.42
#> --------------------------
#> Total |      165    165.00
#> --------------------------
#> chi2(1) = 10.33
#> Pr>chi2 = 0.0013
strate(s, sex, per = 1000)
#> Number of records = 228
#> ---------------------------------------------
#> Group |   D        Y    Rate  [95% CI       ]
#> ---------------------------------------------
#> sex=1 | 112  39.0860  2.8655   2.3810  3.4485
#> sex=2 |  53  30.5070  1.7373   1.3273  2.2740
#> ---------------------------------------------
#> Rate = failures per 1000 units of analysis time.
```
