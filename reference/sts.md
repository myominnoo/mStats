# Survivor functions, tests and rates

Modelled on Stata's `sts` and `strate`.

## Usage

``` r
sts_list(data, by = NULL, cumhaz = FALSE, failure = FALSE, at = NULL,
         level = 95, max_rows = 100)
sts_test(data, groups, test = "logrank", strata = NULL)
sts_graph(data, by = NULL, cumhaz = FALSE, failure = FALSE, ci = FALSE,
          level = 95, ...)
sts_generate(data, type = c("survival", "cumhaz"), name = NULL)
strate(data, ..., per = 1, smr = NULL, level = 95)
```

## Arguments

- data:

  Data declared with
  [`stset`](https://myominnoo.github.io/mStats/reference/stset.md).

- by, groups:

  Grouping variables.

- cumhaz, failure:

  Nelson-Aalen cumulative hazard, or the failure function.

- at:

  Times at which to report.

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

  For `sts_generate()`, whether to generate Kaplan–Meier `"survival"`
  estimates or Nelson–Aalen `"cumhaz"` estimates.

- name:

  For `sts_generate()`, the name of the generated numeric column.

## Details

Smoothed hazard curves and adjusted survivor functions are not
supported.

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
