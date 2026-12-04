# Estimate Unweighted Totals

Estimate sums and analytic standard errors for one or more numeric
variables, optionally within subgroups.

## Usage

``` r
total(data, ..., by = NULL, level = 95)
```

## Arguments

- data:

  A data frame.

- ...:

  Numeric columns selected with tidyselect syntax.

- by:

  Optional column or columns defining subgroups.

- level:

  Confidence level as a percentage.

## Value

An `mstats_total` report. Its table contains the variable, subgroup,
number of nonmissing observations, estimated total, standard error and
confidence limits. Use
[`report_table()`](https://myominnoo.github.io/mStats/reference/reporting.md)
to obtain the table.

## Details

For an unweighted sample, the estimated total is the sample sum and the
estimated standard error is \\\sqrt{n}s\\, where \\s\\ is the sample
standard deviation. Confidence intervals use a t critical value with
\\n-1\\ degrees of freedom. Missing values are excluded separately for
each variable. Survey weights, cluster-robust standard errors, and
survey-design adjustments are not implemented.

## Examples

``` r
d <- data.frame(events = c(1, 2, 0, 4), group = c("a", "a", "b", "b"))
total(d, events, by = group)
#> -------------------------------------------------------------------------
#> Variable |      Over  Obs  Total  Std. err.  [95% CI lower  [95% CI upper
#> -------------------------------------------------------------------------
#> events   | group = a    2      3          1      -9.706205        15.7062
#> events   | group = b    2      4          4      -46.82482       54.82482
#> -------------------------------------------------------------------------
```
