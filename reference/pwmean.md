# Pairwise Comparisons of Means

Compare means across the levels of one or more grouping variables under
a common-variance assumption.

## Usage

``` r
pwmean(data, outcome, ..., mcompare = "noadjust", level = 95,
  control = NULL, display = "cieffects", sort = FALSE)
```

## Arguments

- data:

  A data frame, optionally grouped with dplyr.

- outcome:

  A numeric outcome column.

- ...:

  One or more comparison columns selected with tidyselect syntax.

- mcompare:

  Adjustment method: `noadjust`, `bonferroni`, `sidak`, `tukey`,
  `scheffe`, `snk`, `duncan`, or `dunnett`.

- level:

  Confidence level as a percentage.

- control:

  Optional displayed group label to use as the Dunnett reference group.
  Defaults to the first group.

- display:

  Result view: `cieffects` (default), `pveffects`, `effects`, `cimeans`,
  or compact-letter `groups`.

- sort:

  If `TRUE`, sort means or contrasts by their displayed estimate.

## Value

An `mstats_pwmean` report.
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
returns the pairwise contrasts; the `means` component contains group
means and confidence intervals.

## Details

Pairwise standard errors use the pooled within-group variance. Missing
outcome and grouping values are omitted. This function compares raw
means; adjusted estimated marginal means after a regression model are
outside its scope.

## Examples

``` r
pwmean(PlantGrowth, weight, group, mcompare = "tukey")
#> Pairwise means [tukey]
#> ---------------------------------------------------------------------------
#> Contrast                     | Difference  Std. err.       Lower      Upper
#> ---------------------------------------------------------------------------
#> group = trt1 vs group = ctrl |     -0.371  0.2787816   -1.062216  0.3202161
#> group = trt2 vs group = ctrl |      0.494  0.2787816  -0.1972161   1.185216
#> group = trt2 vs group = trt1 |      0.865  0.2787816   0.1737839   1.556216
#> ---------------------------------------------------------------------------
pwmean(PlantGrowth, weight, group, mcompare = "dunnett", control = "ctrl")
#> Pairwise means [dunnett]
#> ---------------------------------------------------------------------------
#> Contrast                     | Difference  Std. err.       Lower      Upper
#> ---------------------------------------------------------------------------
#> group = trt1 vs group = ctrl |     -0.371  0.2787816   -1.021512  0.2795122
#> group = trt2 vs group = ctrl |      0.494  0.2787816  -0.1565122   1.144512
#> ---------------------------------------------------------------------------
pwmean(PlantGrowth, weight, group, display = "groups", sort = TRUE)
#> Pairwise means [noadjust]
#> ---------------------------------------
#> Level        |  Mean  Std. err.  Groups
#> ---------------------------------------
#> group = trt1 | 4.661  0.1971284       A
#> group = ctrl | 5.032  0.1971284      AB
#> group = trt2 | 5.526  0.1971284       B
#> ---------------------------------------
#> Means sharing a letter are not significantly different.
```
