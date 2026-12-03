# Percentiles and means of survival time

Modelled on Stata's `stci`.

## Usage

``` r
stci(data, by = NULL, p = 50, rmean = FALSE, emean = FALSE, level = 95)

# S3 method for class 'mstats_stci'
print(x, ...)
```

## Arguments

- data:

  Data declared with
  [`stset()`](https://myominnoo.github.io/mStats/reference/stset.md).

- by:

  A variable defining groups.

- p:

  Percentile: the time by which `p` percent have failed.

- rmean:

  Restricted mean: the area under the Kaplan–Meier curve up to the
  largest observed time.

- emean:

  Mean with the curve extended to zero by an exponential.

- level:

  Confidence level in percent.

- x:

  A report.

- ...:

  Ignored.

## Details

Percentile confidence intervals come from the log-log limits of the
survivor function (Brookmeyer and Crowley 1982); standard errors follow
Collett. A restricted mean is flagged when the largest time is censored.

## Value

A report whose `table` has a row per group and a total.

## Examples

``` r
lung <- transform(survival::lung, dead = status - 1)
s <- stset(lung, time, failure = dead)
stci(s, by = sex)
#> -----------------------------------------------------------------
#> sex   | Number of subjects  50%  Std. err.  [95% conf.  interval]
#> -----------------------------------------------------------------
#> 1     |                138  270  26.788314         210        306
#> 2     |                 90  426  44.206015         345        524
#> -----------------------------------------------------------------
#> Total |                228  310  21.772508         284        361
#> -----------------------------------------------------------------
stci(s, rmean = TRUE)
#> -----------------------------------------------------------------------------
#>       | Number of subjects  Restricted mean  Std. err.  [95% conf.  interval]
#> -----------------------------------------------------------------------------
#> Total |                228      376.2747(*)  19.707791     337.648    414.901
#> -----------------------------------------------------------------------------
#> (*) largest observed analysis time is censored, mean is underestimated
```
