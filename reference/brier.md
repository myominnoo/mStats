# Brier Score Decomposition

Compute the Brier score and its Yates, Sanders, and Murphy
decompositions for binary outcomes and forecast probabilities.

## Usage

``` r
brier(data, outcome, forecast, group = 10)
```

## Arguments

- data:

  A data frame, optionally grouped with dplyr.

- outcome:

  A numeric or logical 0/1 outcome column.

- forecast:

  A numeric column of probabilities from 0 to 1.

- group:

  Requested number of forecast groups for grouped decomposition
  measures. Tied forecast values stay in the same group, so the result
  can contain fewer groups.

## Value

An `mstats_brier` report. Its table contains the Brier score,
calibration and resolution components, ROC area, Spiegelhalter test, and
sample summaries. Use
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
to obtain the values.

## Details

Rows missing either the outcome or forecast are omitted. Each subgroup
needs both outcome values. Forecast quantile groups are approximately
equal in size and never divide tied forecasts. The ROC p-value tests
whether forecasts for positive outcomes tend to be higher than those for
negative outcomes. No weights are supported.

## Examples

``` r
d <- data.frame(y = c(0, 0, 1, 1), p = c(.1, .3, .6, .8))
brier(d, y, p, group = 2)
#> -----------------------------------------
#> Statistic                    |      Value
#> -----------------------------------------
#> Mean outcome                 |        0.5
#> Mean forecast                |       0.45
#> Correlation                  |  0.9284767
#> ROC area                     |          1
#> ROC p-value                  | 0.06066763
#> Brier score                  |      0.075
#> Spiegelhalter z              |  -1.005038
#> Spiegelhalter p-value        |  0.8425607
#> Sanders-modified Brier score |      0.065
#> Sanders resolution           |          0
#> Outcome index variance       |       0.25
#> Murphy resolution            |       0.25
#> Reliability-in-the-small     |      0.065
#> Forecast variance            |     0.0725
#> Excess forecast variance     |       0.01
#> Minimum forecast variance    |     0.0625
#> Reliability-in-the-large     |     0.0025
#> 2*Forecast-Outcome-Covar     |       0.25
#> -----------------------------------------
```
