# Tests of means and proportions

Modelled on Stata's `ttest` and `prtest`.

## Usage

``` r
ttest(data, x, y = NULL, by = NULL, mu = NULL, unpaired = FALSE,
      unequal = FALSE, welch = FALSE, level = 95)
ttesti(..., unequal = FALSE, welch = FALSE, level = 95)
prtest(data, x, y = NULL, by = NULL, p = NULL, level = 95)
prtesti(..., count = FALSE, level = 95)
```

## Arguments

- data:

  A data frame; may be grouped.

- x, y:

  Variables. With `y`, `ttest` is paired unless `unpaired = TRUE`.

- by:

  A variable with two groups.

- mu, p:

  The mean or proportion under the null hypothesis.

- unpaired, unequal, welch:

  Treat `y` as independent; allow unequal variances (Satterthwaite or
  Welch degrees of freedom).

- ...:

  Summary numbers. `ttesti`: n, mean, sd, mu; or n1, mean1, sd1, n2,
  mean2, sd2. `prtesti`: n, p, p0; or n1, p1, n2, p2.

- count:

  Read the proportions as counts.

- level:

  Confidence level in percent.

## Details

Clustered data are not supported.

## Value

A report with `table` and `stats`.

## Examples

``` r
ttest(mtcars, mpg, by = am)
#> -------------------------------------------------------------------
#> Variable | Obs      Mean  Std. err.  Std. dev.    [95% CI         ]
#> -------------------------------------------------------------------
#>        0 |  19  17.14737  0.8795722   3.833966   15.29946  18.99528
#>        1 |  13  24.39231    1.71028   6.166504   20.66593  28.11869
#> Combined |  32  20.09063   1.065424   6.026948   17.91768  22.26357
#>     diff |                                      -10.84837  -3.64151
#> -------------------------------------------------------------------
#> H0: diff = 0
#> t = -4.1061   Degrees of freedom = 30
#> Pr(T < t) = 0.0001
#> Pr(|T| > |t|) = 0.0003
#> Pr(T > t) = 0.9999
ttesti(24, 62.6, 15.8, 75)
#> --------------------------------------------------------------
#> Variable | Obs  Mean  Std. err.  Std. dev.   [95% CI         ]
#> --------------------------------------------------------------
#>        x |  24  62.6   3.225161       15.8  55.92825  69.27175
#> --------------------------------------------------------------
#> H0: mean = 75
#> t = -3.8448   Degrees of freedom = 23
#> Pr(T < t) = 0.0004
#> Pr(|T| > |t|) = 0.0008
#> Pr(T > t) = 0.9996
prtesti(30, 0.4, 45, 0.67)
#> ----------------------------------------------------------
#> Variable | Obs   Mean   Std. err.     [95% CI            ]
#> ----------------------------------------------------------
#>        x |  30    0.4  0.08944272   0.2246955    0.5753045
#>        y |  45   0.67  0.07009517    0.532616     0.807384
#>     diff |   .  -0.27   0.1136368  -0.4927241  -0.04727587
#> ----------------------------------------------------------
#> H0: diff = 0
#> z = -2.3088
#> Pr(Z < z) = 0.0105
#> Pr(|Z| > |z|) = 0.0210
#> Pr(Z > z) = 0.9895
```
