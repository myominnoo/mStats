# Rank tests

Modelled on Stata's `ranksum` and `signrank`.

## Usage

``` r
ranksum(data, x, by, exact = NULL)
signrank(data, x, y = NULL, mu = 0, exact = NULL)
nptrend(data, x, by)
```

## Arguments

- data:

  A data frame.

- x:

  A numeric variable.

- by:

  A variable with two groups.

- y, mu:

  A matched variable, or a constant to compare with.

- exact:

  Compute the exact permutation p-value; by default done for 200
  observations or fewer.

## Value

A report with rank sums in `table` and tests in `stats`.

## Examples

``` r
ranksum(mtcars, mpg, by = am)
#> ----------------------------------
#>    Group | Obs  Rank sum  Expected
#> ----------------------------------
#>        0 |  19       232     313.5
#>        1 |  13       296     214.5
#> Combined |  32       528       528
#> ----------------------------------
#> Unadjusted variance   679.25
#> Adjustment for ties   -0.87
#> Adjusted variance     678.38
#> z = -3.129
#> Prob > |z| = 0.0018
#> Exact prob = 0.0012
signrank(sleep, extra)
#> ----------------------------------
#>     Sign | Obs  Rank sum  Expected
#> ----------------------------------
#> Positive |  14     176.5     104.5
#> Negative |   5      32.5     104.5
#>     Zero |   1         1         1
#>      All |  20       210       210
#> ----------------------------------
#> Unadjusted variance   717.50
#> Adjustment for ties   -0.88
#> Adjustment for zeros  -0.25
#> Adjusted variance     716.38
#> z = 2.690
#> Prob > |z| = 0.0071
#> Exact prob = 0.0054
nptrend(PlantGrowth, weight, by = group)
#> ----------------------------
#> Group | Obs  Rank sum  Score
#> ----------------------------
#>     1 |  10     147.5   5.50
#>     2 |  10     103.5  15.50
#>     3 |  10       214  25.50
#> ----------------------------
#> z = 1.718
#> Prob > z = 0.0429
```
