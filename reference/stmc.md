# Mantel-Cox Rate Ratios

Estimate a rate ratio stratified finely by analysis time using the
Mantel-Cox score method, modelled on Stata's `stmc`.

## Usage

``` r
stmc(data, exposure, ..., compare = NULL, by = NULL, missing = FALSE,
     level = 95)
```

## Arguments

- data:

  Data declared with
  [`stset()`](https://myominnoo.github.io/mStats/reference/stset.md).

- exposure:

  Binary exposure, or numeric exposure for a trend test.

- ...:

  Optional categorical control variables defining strata.

- compare:

  Optional numerator and denominator exposure levels.

- by:

  Optional grouping variable(s) for separate rate ratios.

- missing:

  Whether missing values form extra categories. Currently only `FALSE`
  is supported.

- level:

  Confidence level as a percentage.

## Value

An `mstats_stmc` report with group-specific rate ratios and score test
results.

## Details

For binary exposures, the reported log rate ratio is the Mantel-Cox
one-step estimate, the score divided by its information. Numeric
exposures with more than two distinct values use the corresponding
one-step linear trend estimate. Missing-value categories and several
Stata display options are not implemented.

## Examples

``` r
d <- data.frame(time = 1:8, event = rep(c(1, 0), 4),
                exposed = rep(c(0, 1), 4))
s <- stset(d, time, failure = event)
stmc(s, exposed)
#> Mantel-Cox estimate of the rate ratio
#> 
#> Comparing exposed==1 vs 0
#> 
#> 
#> ---------------------------------------------------
#> Group   | Rate ratio  chi2  P>chi2  [95% CI       ]
#> ---------------------------------------------------
#> Overall |     0.1353  4.00  0.0455   0.0191  0.9608
#> ---------------------------------------------------
```
