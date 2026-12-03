# Confidence intervals

Modelled on Stata's `ci` and `cii`.

## Usage

``` r
ci_means(data, ..., poisson = FALSE, exposure = NULL, level = 95)
ci_proportions(data, ..., exact = FALSE, wald = FALSE, wilson = FALSE,
               agresti = FALSE, jeffreys = FALSE, level = 95)
ci_variances(data, ..., sd = FALSE, bonett = FALSE, level = 95)
cii_means(n, mean, sd, poisson = FALSE, level = 95)
cii_proportions(n, k, exact = FALSE, wald = FALSE, wilson = FALSE,
                agresti = FALSE, jeffreys = FALSE, level = 95)
cii_variances(n, variance, kurtosis = NULL, sd = FALSE, bonett = FALSE,
              level = 95)
```

## Arguments

- data:

  A data frame; may be grouped.

- ...:

  Variables.

- poisson, exposure:

  Exact Poisson intervals for counts. For `cii_means` with `poisson`,
  give exposure and events.

- exact, wald, wilson, agresti, jeffreys:

  Kind of binomial interval; exact by default.

- sd, bonett:

  Report standard deviations; use Bonett's interval.

- n, mean, k, variance, kurtosis:

  Summary numbers. With `sd`, `variance` is a standard deviation.

- level:

  Confidence level in percent.

## Value

A report with estimates and limits in `table`.

## Examples

``` r
ci_means(mtcars, mpg, wt)
#> -------------------------------------------------------
#> Variable | Obs      Mean  Std. err.   [95% CI         ]
#> -------------------------------------------------------
#>      mpg |  32  20.09062   1.065424  17.91768  22.26357
#>       wt |  32   3.21725  0.1729685  2.864478  3.570022
#> -------------------------------------------------------
cii_proportions(20, 2, wilson = TRUE)
#> wilson
#> -------------------------------------------------------------
#> Variable | Obs  Proportion   Std. err.     [95% CI          ]
#> -------------------------------------------------------------
#>        x |  20         0.1  0.06708204  0.02786648  0.3010336
#> -------------------------------------------------------------
```
