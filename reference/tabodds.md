# Odds by exposure level

Modelled on Stata's `tabodds` and `mhodds`.

## Usage

``` r
tabodds(data, case, exposure, weight = NULL, or = FALSE, adjust = NULL,
        base = 1, level = 95)
mhodds(data, case, exposure, ..., by = NULL, weight = NULL, compare = NULL,
       level = 95)
```

## Arguments

- data:

  A data frame.

- case:

  Case indicator: 0 or not 0.

- exposure:

  Exposure variable.

- ...:

  Variables to control for.

- weight:

  A frequency-weight variable.

- or:

  Report odds ratios against the `base` level.

- adjust:

  Variables for Mantel-Haenszel adjustment.

- base:

  Number of the reference level.

- by:

  Variables whose strata are reported separately.

- compare:

  Two exposure values to compare, the first against the second.

- level:

  Confidence level in percent.

## Details

With more than two exposure levels and no `compare`, `mhodds` gives the
approximate odds ratio for a one-unit increase.

## Value

A report with `table` and `stats`.

## Examples

``` r
d <- data.frame(case = c(1, 0, 1, 0, 1, 0), dose = c(1, 1, 2, 2, 3, 3),
                n = c(5, 40, 10, 30, 12, 14))
tabodds(d, case, dose, weight = n)
#> --------------------------------------------------------
#> dose | Cases  Controls       Odds     [95% CI          ]
#> --------------------------------------------------------
#>    1 |     5        40      0.125  0.04933438  0.3167163
#>    2 |    10        30  0.3333333   0.1629536  0.6818575
#>    3 |    12        14  0.8571429   0.3964536   1.853165
#> --------------------------------------------------------
#> Test of homogeneity (equal odds): chi2(2) = 10.91  Pr>chi2 = 0.0043
#> Score test for trend of odds: chi2(1) = 10.73  Pr>chi2 = 0.0011
mhodds(d, case, dose, weight = n)
#> ----------------------------------------------------
#> dose | Odds ratio   chi2  P>chi2   [95% CI         ]
#> ----------------------------------------------------
#>      |   2.518129  10.73  0.0011  1.449198  4.375506
#> ----------------------------------------------------
```
