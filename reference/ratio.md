# Estimate a Ratio of Sample Totals

Estimate the ratio of two variable totals with a linearized standard
error, optionally within subgroups.

## Usage

``` r
ratio(data, numerator, denominator, by = NULL, level = 95)
```

## Arguments

- data:

  A data frame.

- numerator:

  Numeric column in the numerator total.

- denominator:

  Numeric column in the denominator total.

- by:

  Optional column or columns defining subgroups.

- level:

  Confidence level as a percentage.

## Value

An `mstats_ratio` report. Its table contains the numerator and
denominator names, subgroup, number of complete observations, ratio,
standard error and confidence limits. Use
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
to obtain the table.

## Details

The estimate is the ratio of the sample totals. Its standard error uses
the delta-method linearization of the ratio; confidence intervals use a
t critical value with \\n-1\\ degrees of freedom. Rows missing either
variable are excluded. Survey weights, standardization, multiple ratio
expressions and postestimation tests are not implemented.

## Examples

``` r
d <- data.frame(events = c(1, 2, 4), population = c(10, 20, 40))
ratio(d, events, population)
#> --------------------------------------------------------------------------------
#> Ratio               | Obs  Estimate  Linearized SE  [95% CI lower  [95% CI upper
#> --------------------------------------------------------------------------------
#> events / population |   3       0.1              0            0.1            0.1
#> --------------------------------------------------------------------------------
```
