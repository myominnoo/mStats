# Tobit and interval regression

Fits normal regression models with censored or interval-valued outcomes,
modelled on Stata's `tobit` and `intreg`.

## Usage

``` r
tobit(data, ..., ll = -Inf, ul = Inf, vce = "default", cluster = NULL,
      weight = NULL, noconstant = FALSE, level = 95)
intreg(data, lower, upper, ..., vce = "default", cluster = NULL,
       weight = NULL, noconstant = FALSE, level = 95)
```

## Arguments

- data:

  A data frame.

- ...:

  For `tobit()`, an outcome then predictors or an outcome formula. For
  `intreg()`, predictors after the bounds.

- ll, ul:

  Lower and upper censoring limits for `tobit()`.

- lower, upper:

  Numeric columns containing lower and upper interval bounds. Equal
  finite bounds record an exact observation; use `-Inf` or `Inf` for
  one-sided censoring.

- vce:

  `"default"` or `"robust"`.

- cluster:

  A variable defining clusters for robust standard errors.

- weight:

  Frequency weights.

- noconstant:

  Omit the intercept.

- level:

  Confidence level in percent.

## Value

An `mstats_fit` object. The coefficient table includes `/lnsigma`;
`stats$sigma` is the estimated residual standard deviation.

## Examples

``` r
d <- data.frame(y = pmax(rnorm(80), 0), x = rnorm(80))
tobit(d, y, x, ll = 0)
#> Tobit regression
#> Number of obs = 80
#> Wald chi2(1) = 1.22
#> Prob > chi2 = 0.2686
#> Log likelihood = -84.46515
#> --------------------------------------------------------------------------
#>        Term |  Coefficient  Std. err.      z  P>|.|     [95% CI          ]
#> --------------------------------------------------------------------------
#> (Intercept) |   0.00291473  0.1358651   0.02  0.983   -0.263376  0.2692055
#>           x |    -0.143479  0.1296845  -1.11  0.269  -0.3976559  0.1106979
#>    /lnsigma | -0.004652266  0.1213036  -0.04  0.969   -0.242403  0.2330984
#> --------------------------------------------------------------------------
intreg(transform(d, lo = y, hi = y), lo, hi, x)
#> Interval regression
#> Number of obs = 80
#> Wald chi2(1) = 0.85
#> Prob > chi2 = 0.3555
#> Log likelihood = -73.07918
#> ---------------------------------------------------------------------------
#>        Term | Coefficient   Std. err.      z  P>|.|     [95% CI           ]
#> ---------------------------------------------------------------------------
#> (Intercept) |   0.3859883    0.068236   5.66  0.000   0.2522482   0.5197284
#>           x | -0.06536113  0.07074504  -0.92  0.356  -0.2040189  0.07329659
#>    /lnsigma |  -0.5054488  0.07905694  -6.39  0.000  -0.6603976  -0.3505001
#> ---------------------------------------------------------------------------
```
